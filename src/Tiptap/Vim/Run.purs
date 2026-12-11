-- | Commands carried out on the editor: each key vim takes becomes one transaction (or a few),
-- | with vim's new state riding along in it.
module Tiptap.Vim.Run
  ( Hooks
  , spec
  , pressedKey
  , focusOnScreen
  ) where

import Prelude

import Control.Alt ((<|>))
import Data.Array as Array
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Nullable (Nullable, notNull, null)
import Data.Number (abs)
import Data.String.CodeUnits as CodeUnits
import Data.String (Pattern(..), toLower, toUpper)
import Data.Function.Uncurried (mkFn2)
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Uncurried (mkEffectFn1, mkEffectFn2)
import Tiptap.Vim.Command (Case(..), Command(..), Count, Entry(..), Ex(..), Key(..), Motion(..), Operator(..), Prompt(..), Register, Side(..), Target(..), VisualKind(..), keyFromEvent, parseEx, withCount)
import Tiptap.Vim.ProseMirror (CharKind(..), Decoration, Doc, PressedKey, Spec, State, Transaction, View, charKind, closeHistory, coordsAt, delete, deleteBlocks, dispatch, docChanged, docOf, docSize, editorBox, focusView, hasVim, insertParagraph, insertText, keyOf, marksAt, nestListItem, posAt, press, rawLines, redo, replace, scrollIntoView, selection, setNodeSelection, setStoredMarks, setTextSelection, setVim, slice, stateDoc, transaction, undo, viewState, vimOf)
import Tiptap.Vim.ProseMirror as PM
import Tiptap.Vim.State (Decision(..), Mode(..), Status, VimState, decide, initial, mapped, recalled, remembered, statusOf)
import Tiptap.Vim.Text (CharClass(..), Direction(..), Find, LineKind(..), Pos(..), Region(..), Spot, Text, allMatches, charAt, clampToChar, clampToLine, classOf, endOf, findChar, findMatch, firstNonBlank, isBlank, lastOffset, lengthOf, lineAt, lineCount, lineFrom, matchingBracket, nextBlock, nextWordEnd, nextWordStart, objectRegion, ordered, posOf, prevBlock, prevWordStart, spotOf, wordAt)

-- | What vim does outside the editor: `:w`, `gc` (a note on the selection), and telling what
-- | mode it is in.
type Hooks = { write :: Effect Unit, note :: Effect Unit, status :: Status -> Effect Unit }

-- | The vim plugin: keys first to vim, typing only in insert mode, the block cursor and search
-- | matches drawn, selections made with the mouse turned into visual mode.
spec :: Hooks -> Spec VimState
spec hooks =
  { initial
  , mapped: mkFn2 \vim move -> mapped move vim
  , keyDown: mkEffectFn2 \view event -> keyDown hooks view (keyFromEvent (keyOf event))
  , blocksTyping: mkEffectFn1 \state -> pure ((vimState state).mode /= Insert)
  , adjusted: mkEffectFn2 adjusted
  , paint: mkEffectFn1 (pure <<< paint)
  , attributes: mkEffectFn1 (pure <<< attributes)
  , changed: mkEffectFn1 \state -> hooks.status (statusOf (vimState state))
  }

vimState :: State -> VimState
vimState = vimOf

textOf :: Doc -> Text
textOf doc = rawLines doc <#> lineFrom

keyDown :: Hooks -> View -> Maybe Key -> Effect Boolean
keyDown hooks view = case _ of
  Nothing -> pure false
  Just key -> do
    state <- viewState view
    case decide (vimState state) key of
      PassOn -> pure false
      Wait next -> do
        tr <- transaction state
        setVim tr next
        dispatch view tr
        pure true
      Run next command -> run hooks view next command $> true

-- | The key as the keyboard would send it, for `feedKeys`.
pressedKey :: Key -> PressedKey
pressedKey (Key name) = case name of
  "<Esc>" -> plain "Escape"
  "<CR>" -> plain "Enter"
  "<BS>" -> plain "Backspace"
  "<Del>" -> plain "Delete"
  "<Tab>" -> plain "Tab"
  "<Left>" -> plain "ArrowLeft"
  "<Right>" -> plain "ArrowRight"
  "<Up>" -> plain "ArrowUp"
  "<Down>" -> plain "ArrowDown"
  "<Home>" -> plain "Home"
  "<End>" -> plain "End"
  "<C-r>" -> (plain "r") { ctrl = true }
  "<C-[>" -> (plain "[") { ctrl = true }
  "<C-c>" -> (plain "c") { ctrl = true }
  _ -> plain name
  where
  plain key = { key, ctrl: false, meta: false, alt: false }

-- | The editor as a command finds it.
type Here =
  { view :: View
  , hooks :: Hooks
  , vim :: VimState
  , state :: State
  , doc :: Doc
  , text :: Text
  , cursor :: Spot
  }

lookAround :: Hooks -> View -> VimState -> Effect Here
lookAround hooks view vim = do
  state <- viewState view
  let doc = stateDoc state
  let text = textOf doc
  let chosen = selection state
  let cursorPos = case vim.mode of
        Visual _ -> vim.visual.head
        _ -> if chosen.node then chosen.from else chosen.head
  pure { view, hooks, vim, state, doc, text, cursor: spotOf text cursorPos }

run :: Hooks -> View -> VimState -> Command -> Effect Unit
run hooks view vim command = do
  here <- lookAround hooks view vim
  case command of
    Move count motion -> moved here count motion
    Operate register operator count target -> operated here command register operator count target
    InsertAt count entry -> inserting here command count entry
    Replace count c -> replaced here command count c
    ToggleCase count -> toggled here command count
    Paste register count side -> pasted here command register count side
    Undo count -> undone here count undo
    Redo count -> undone here count redo
    Repeat count -> repeated here count
    Visualize kind -> visualized here kind
    SwapEnds -> commit here \tr -> do
      let swapped = { anchor: here.vim.visual.head, head: here.vim.visual.anchor }
      selectVisually tr (visualKind here.vim) swapped
      pure here.vim { visual = swapped }
    SelectObject object -> case objectRegion here.text here.cursor object of
      Nothing -> stay here
      Just region -> commit here \tr -> do
        let chosen = case region of
              Chars a b -> Charwise /\ { anchor: posOf here.text a, head: posOf here.text (beforeEnd b) }
              Lines a b -> Linewise /\ { anchor: (lineAt here.text a).start, head: (lineAt here.text b).start }
        let kind /\ ends = chosen
        selectVisually tr kind ends
        pure here.vim { mode = Visual kind, visual = ends }
    Ask prompt -> commit here \_ -> pure here.vim { commandLine = Just { prompt, typed: "" } }
    Submit prompt typed -> submitted here prompt typed
    SearchWord direction -> case wordAt here.text here.cursor of
      Nothing -> commit here \_ -> pure here.vim { message = Just "No word under the cursor" }
      Just word -> moved here { vim = here.vim { search = Just { search: { pattern: word, wholeWord: true }, direction }, highlight = true } } Nothing (NextMatch false)
    Escape -> escaped here

-- | One transaction: `change` makes it and says what vim is now; it then shows where the cursor
-- | is. A change in normal mode is one undo step of its own.
commit :: Here -> (Transaction -> Effect VimState) -> Effect Unit
commit here change = do
  tr <- transaction here.state
  next <- change tr
  setVim tr next
  scrollIntoView tr
  dispatch here.view tr
  when (docChanged tr && next.mode /= Insert) do
    after <- viewState here.view
    closing <- transaction after
    closeHistory closing
    setVim closing next
    dispatch here.view closing

-- | A change starts a new undo step.
changing :: Here -> (Transaction -> Effect VimState) -> Effect Unit
changing here change = commit here \tr -> closeHistory tr *> change tr

textNow :: Transaction -> Effect Text
textNow tr = docOf tr <#> textOf

-- | The cursor on a character, as in normal mode: an atom between blocks is selected as a node.
placeCursor :: Transaction -> (Text -> Spot) -> Effect Unit
placeCursor tr spotIn = do
  text <- textNow tr
  let at = clampToChar text (spotIn text)
  let line = lineAt text at.line
  case line.kind of
    AtomLine -> setNodeSelection tr line.start
    TextLine -> setTextSelection tr (posOf text at) (posOf text at)

placeCursorAt :: Transaction -> Pos -> Effect Unit
placeCursorAt tr pos = placeCursor tr \text -> spotOf text pos

-- | The caret between characters, as in insert mode.
placeCaret :: Transaction -> Pos -> Effect Unit
placeCaret tr pos = do
  text <- textNow tr
  let at = clampToLine text (spotOf text pos)
  setTextSelection tr (posOf text at) (posOf text at)

-- | From the anchor's character to the head's, both included; or their whole lines.
selectVisually :: Transaction -> VisualKind -> { anchor :: Pos, head :: Pos } -> Effect Unit
selectVisually tr kind { anchor, head } = do
  text <- textNow tr
  let a = spotOf text anchor
  let h = spotOf text head
  let forwards = a.line < h.line || (a.line == h.line && a.offset <= h.offset)
  case kind, forwards of
    Charwise, true -> setTextSelection tr (posOf text a) (afterChar text h)
    Charwise, false -> setTextSelection tr (afterChar text a) (posOf text h)
    Linewise, true -> setTextSelection tr (lineAt text a.line).start (endOf (lineAt text h.line))
    Linewise, false -> setTextSelection tr (endOf (lineAt text a.line)) (lineAt text h.line).start

afterChar :: Text -> Spot -> Pos
afterChar text spot = posOf text spot { offset = min (lengthOf (lineAt text spot.line)) (spot.offset + 1) }

-- | The last character before an end that isn't included.
beforeEnd :: Spot -> Spot
beforeEnd spot = spot { offset = max 0 (spot.offset - 1) }

visualKind :: VimState -> VisualKind
visualKind vim = case vim.mode of
  Visual Linewise -> Linewise
  _ -> Charwise

-- | Where a motion goes, what it found out on the way, and what to say about it.
type Destination = { spot :: Maybe Spot, goal :: Maybe Number, lastFind :: Maybe Find, message :: Maybe String }

moved :: Here -> Count -> Motion -> Effect Unit
moved here count motion = do
  destination <- destinationOf here count motion
  commit here \tr -> do
    let to = destination.spot # fromMaybe here.cursor
    let remembering = here.vim { goal = destination.goal, lastFind = destination.lastFind, message = destination.message }
    case here.vim.mode of
      Visual kind -> do
        let ends = here.vim.visual { head = posOf here.text (clampToChar here.text to) }
        selectVisually tr kind ends
        pure remembering { visual = ends }
      _ -> do
        placeCursor tr (const to)
        pure remembering { mode = Normal }

destinationOf :: Here -> Count -> Motion -> Effect Destination
destinationOf here count motion = case motion of
  Down -> vertically here (fromMaybe 1 count) Forward
  Up -> vertically here (fromMaybe 1 count) Backward
  _ -> pure (towards here.text here.vim Moving count motion here.cursor)

data Purpose = Moving | Operating

derive instance Eq Purpose

-- | Where the motion goes in the text. Moving stays on characters; an operator may go just past
-- | the last one.
towards :: Text -> VimState -> Purpose -> Count -> Motion -> Spot -> Destination
towards text vim purpose count motion from = case motion of
  Left -> found (Just from { offset = max 0 (from.offset - n) })
  Right -> found (Just from { offset = min (if purpose == Moving then lastOffset (lineAt text from.line) else lengthOf (lineAt text from.line)) (from.offset + n) })
  Down -> found (Just (clampToChar text { line: min (lineCount text - 1) (from.line + n), offset: from.offset }))
  Up -> found (Just (clampToChar text { line: max 0 (from.line - n), offset: from.offset }))
  NextWord size
    | purpose == Operating -> found (Just (lastWordInLine (repeatedly (\(_ /\ s) -> s /\ nextWordStart size text s) (from /\ from))))
    | otherwise -> found (Just (clampToChar text (repeatedly (nextWordStart size text) from)))
  PrevWord size -> found (Just (repeatedly (prevWordStart size text) from))
  WordEnd size -> found (Just (repeatedly (nextWordEnd size text) from))
  LineStart -> found (Just from { offset = 0 })
  FirstNonBlankOfLine -> found (Just (firstNonBlank text from.line))
  LineEnd -> found (Just { line: lastLine, offset: lastOffset (lineAt text lastLine) })
  FirstLine -> found (Just (firstNonBlank text (clamp 0 (lineCount text - 1) (fromMaybe 1 count - 1))))
  LastLine -> found (Just (firstNonBlank text (clamp 0 (lineCount text - 1) (maybe (lineCount text - 1) (_ - 1) count))))
  NextBlock -> found (Just (if purpose == Moving then clampToChar text (nextBlock text n from) else nextBlock text n from))
  PrevBlock -> found (Just (prevBlock text n from))
  FindChar find -> (found (findChar text find false n from)) { lastFind = Just find }
  RepeatFind reversed -> case vim.lastFind of
    Nothing -> found Nothing
    Just find -> found (findChar text (if reversed then flipped find else find) true n from)
  MatchingBracket -> found (matchingBracket text from)
  NextMatch reversed -> case vim.search of
    Nothing -> (found Nothing) { message = Just "No previous search" }
    Just { search, direction } -> case repeatedlyMaybe (findMatch text search (if reversed then opposite direction else direction)) from of
      Nothing -> (found Nothing) { message = Just ("Pattern not found: " <> search.pattern) }
      spot -> found spot
  where
  n = fromMaybe 1 count
  -- `$` with a count goes to the end of a line further down.
  lastLine = min (lineCount text - 1) (from.line + n - 1)
  found spot = { spot, goal: Nothing, lastFind: vim.lastFind, message: Nothing }
  repeatedly :: forall a. (a -> a) -> a -> a
  repeatedly step start = Array.foldl (\s _ -> step s) start (Array.range 1 n)
  repeatedlyMaybe step start = Array.foldl (\s _ -> s >>= step) (Just start) (Array.range 1 n)
  flipped find = find { direction = opposite find.direction }
  -- `dw` on the last word of a line stops at the line's end.
  lastWordInLine (before /\ after)
    | after.line > before.line = { line: before.line, offset: lengthOf (lineAt text before.line) }
    | otherwise = after

opposite :: Direction -> Direction
opposite = case _ of
  Forward -> Backward
  Backward -> Forward

-- | `j` and `k` by the lines on screen, keeping to the column they started in.
vertically :: Here -> Int -> Direction -> Effect Destination
vertically here count direction = do
  box <- coordsAt here.view (posOf here.text here.cursor) PM.After
  if box.top == 0.0 && box.bottom == 0.0 then pure (towards here.text here.vim Moving (Just count) (if direction == Forward then Down else Up) here.cursor)
  else do
    let goal = fromMaybe box.left here.vim.goal
    spot <- Array.foldM (\spot _ -> screenLineFrom here goal direction spot) here.cursor (Array.range 1 count)
    pure { spot: Just spot, goal: Just goal, lastFind: here.vim.lastFind, message: Nothing }

-- | One line on the screen up or down: within the block while it goes on, else into the next.
screenLineFrom :: Here -> Number -> Direction -> Spot -> Effect Spot
screenLineFrom here goal direction spot = do
  box <- coordsAt here.view (posOf here.text spot) PM.After
  edge <- case direction of
    Forward -> coordsAt here.view (endOf line) PM.Before
    Backward -> coordsAt here.view line.start PM.After
  let height = box.bottom - box.top
  if line.kind == AtomLine || abs (box.top - edge.top) < height / 2.0 then intoNeighbour
  else landOn spot.line (if direction == Forward then box.bottom + height / 2.0 else box.top - height / 2.0)
  where
  line = lineAt here.text spot.line
  neighbour = if direction == Forward then spot.line + 1 else spot.line - 1
  intoNeighbour
    | neighbour < 0 || neighbour >= lineCount here.text = pure spot
    | otherwise = do
        let next = lineAt here.text neighbour
        if next.kind == AtomLine || lengthOf next == 0 then pure { line: neighbour, offset: 0 }
        else do
          box <- if direction == Forward then coordsAt here.view next.start PM.After else coordsAt here.view (endOf next) PM.Before
          landOn neighbour ((box.top + box.bottom) / 2.0)
  landOn index top = do
    found <- posAt here.view { left: goal, top }
    pure case found <#> spotOf here.text of
      Just at | at.line == index -> clampToChar here.text at
      _ -> clampToChar here.text { line: index, offset: spot.offset }

-- | What a motion, text object, `dd` or the visual selection covers for an operator.
regionFor :: Here -> Operator -> Count -> Target -> Maybe Region
regionFor here operator count target = case target of
  ByMotion motion -> motionRegion (changeWord motion)
  ByObject object -> objectRegion here.text here.cursor object
  WholeLines -> Just (Lines here.cursor.line (min (lineCount here.text - 1) (here.cursor.line + fromMaybe 1 count - 1)))
  Selected -> Just (selectedRegion here)
  where
  -- `cw` changes to the end of the word, not up to the next one.
  changeWord = case operator, _ of
    Change, NextWord size | Just c <- charAt here.text here.cursor, classOf c /= Blank -> WordEnd size
    _, motion -> motion
  motionRegion motion = do
    to <- (towards here.text here.vim Operating count motion here.cursor).spot
    pure case motionKind here.vim motion of
      Linewise' -> Lines (min here.cursor.line to.line) (max here.cursor.line to.line)
      Inclusive -> inclusive to
      Exclusive -> exclusive to
  inclusive to = case ordered here.cursor to of
    a /\ b -> Chars a b { offset = min (lengthOf (lineAt here.text b.line)) (b.offset + 1) }
  -- Ending at the start of a later line, it ends at the end of the line before, and takes whole
  -- lines when it began at the start of one.
  exclusive to = case ordered here.cursor to of
    a /\ b
      | b.offset == 0 && b.line > a.line && a.offset <= (firstNonBlank here.text a.line).offset -> Lines a.line (b.line - 1)
      | b.offset == 0 && b.line > a.line -> Chars a { line: b.line - 1, offset: lengthOf (lineAt here.text (b.line - 1)) }
      | otherwise -> Chars a b

selectedRegion :: Here -> Region
selectedRegion here = case visualKind here.vim, ordered (spotOf here.text here.vim.visual.anchor) (spotOf here.text here.vim.visual.head) of
  Linewise, a /\ b -> Lines a.line b.line
  Charwise, a /\ b -> Chars a b { offset = min (lengthOf (lineAt here.text b.line)) (b.offset + 1) }

data MotionKind = Exclusive | Inclusive | Linewise'

motionKind :: VimState -> Motion -> MotionKind
motionKind vim = case _ of
  Down -> Linewise'
  Up -> Linewise'
  FirstLine -> Linewise'
  LastLine -> Linewise'
  WordEnd _ -> Inclusive
  LineEnd -> Inclusive
  MatchingBracket -> Inclusive
  FindChar find -> findKind find.direction
  RepeatFind reversed -> case vim.lastFind of
    Just find -> findKind (if reversed then opposite find.direction else find.direction)
    Nothing -> Exclusive
  _ -> Exclusive
  where
  findKind = case _ of
    Forward -> Inclusive
    Backward -> Exclusive

-- | The document range of a region: characters, or the blocks of whole lines.
rangeOf :: Text -> Region -> { from :: Pos, to :: Pos }
rangeOf text = case _ of
  Chars a b -> { from: posOf text a, to: posOf text b }
  Lines a b -> { from: (lineAt text a).whole.from, to: (lineAt text b).whole.to }

isLines :: Region -> Boolean
isLines = case _ of
  Lines _ _ -> true
  Chars _ _ -> false

operated :: Here -> Command -> Register -> Operator -> Count -> Target -> Effect Unit
operated here command register operator count target = case regionFor here operator count target of
  Nothing -> commit here \_ -> pure here.vim { mode = Normal }
  Just region -> case operator of
    Delete -> changing here \tr -> do
      cutOut <- cut here register region tr
      case region of
        Chars a _ -> placeCursorAt tr (posOf here.text a)
        Lines a _ -> placeCursor tr \text -> firstNonBlank text (min a (lineCount text - 1))
      pure (repeatable cutOut) { mode = Normal }
    Change -> changing here \tr -> do
      let marks = marksAt here.doc (firstCharOf region)
      cutOut <- cut' region tr
      start <- reopened region tr
      placeCaret tr start
      setStoredMarks tr marks
      pure cutOut { mode = Insert, insertion = Just { start, command: unselected, times: 1, marks: Just marks }, lastChange = if target == Selected then cutOut.lastChange else Just { command, typed: Nothing } }
    Yank -> commit here \tr -> do
      let range = rangeOf here.text region
      case region of
        Chars a _ -> placeCursorAt tr (posOf here.text a)
        Lines a _ -> placeCursor tr \_ -> if a < here.cursor.line || target == Selected then firstNonBlank here.text a else here.cursor
      pure (remembered register true { slice: slice here.doc range.from range.to, linewise: isLines region } here.vim) { mode = Normal }
    Note -> do
      commit here \tr -> do
        let chosen = case region of
              Chars a b -> Charwise /\ { anchor: posOf here.text a, head: posOf here.text (beforeEnd b) }
              Lines a b -> Linewise /\ { anchor: (lineAt here.text a).start, head: (lineAt here.text b).start }
        let kind /\ ends = chosen
        selectVisually tr kind ends
        pure here.vim { mode = Visual kind, visual = ends }
      here.hooks.note
    Indent -> nested true region
    Outdent -> nested false region
    Recase how -> changing here \tr -> do
      eachChar region tr \c -> Just (recased how c)
      placeCursorAt tr (rangeOf here.text region).from
      pure (repeatable here.vim) { mode = Normal }
    ReplaceEach replacement -> changing here \tr -> do
      eachChar region tr \c -> if c == '\xFFFC' then Nothing else Just (CodeUnits.singleton replacement)
      placeCursorAt tr (rangeOf here.text region).from
      pure here.vim { mode = Normal }
    JoinLines -> changing here \tr -> do
      let first /\ last = case region of
            Lines a b -> a /\ b
            Chars a b -> a.line /\ b.line
      joinedAt <- Array.foldM (\_ _ -> joinNext tr first) Nothing (Array.range 1 (max 1 (last - first)))
      for_ joinedAt (placeCursorAt tr)
      pure (repeatable here.vim) { mode = Normal }
  where
  repeatable vim = if target == Selected then vim else vim { lastChange = Just { command, typed: Nothing } }
  unselected = if target == Selected then InsertAt Nothing AtCursor else command
  firstCharOf region = (rangeOf here.text region).from # \from -> case region of
    Lines a _ -> (lineAt here.text a).start
    Chars _ _ -> from
  -- `cc` keeps the line, emptied; `cw` takes the characters.
  cut' region tr = case region of
    Lines a b | (lineAt here.text a).kind == TextLine -> do
      let range = rangeOf here.text region
      delete tr (lineAt here.text a).start (endOf (lineAt here.text b))
      pure (remembered register false { slice: slice here.doc range.from range.to, linewise: true } here.vim)
    _ -> cut here register region tr
  reopened region tr = case region of
    Lines a _ | (lineAt here.text a).kind == AtomLine -> do
      let at = (lineAt here.text a).whole.from
      insertParagraph tr at
      pure (at + Pos 1)
    Lines a _ -> pure (lineAt here.text a).start
    Chars a _ -> pure (posOf here.text a)
  nested deeper region = do
    let range = case region of
          Lines a b -> { from: (lineAt here.text a).start, to: endOf (lineAt here.text b) }
          Chars _ _ -> rangeOf here.text region
    commit here \tr -> setTextSelection tr range.from range.to $> here.vim
    void (nestListItem here.view deeper)
    after <- lookAround here.hooks here.view here.vim
    commit after \tr -> do
      placeCursorAt tr (selection after.state).from
      pure (repeatable here.vim) { mode = Normal }
  eachChar region tr change = do
    let range = rangeOf here.text region
    let chars = Array.concat (Array.range 0 (lineCount here.text - 1) <#> \index -> charsOf index range)
    for_ (Array.reverse chars) \(pos /\ c) -> for_ (change c) \replacement ->
      when (replacement /= CodeUnits.singleton c) (insertText tr replacement pos (pos + Pos 1))
  charsOf index range = do
    let line = lineAt here.text index
    Array.mapWithIndex (\offset c -> (line.start + Pos offset) /\ c) (CodeUnits.toCharArray line.text)
      # Array.filter (\(pos /\ c) -> pos >= range.from && pos < range.to && c /= '\xFFFC' && line.kind == TextLine)

recased :: Case -> Char -> String
recased how c = case how of
  ToUpper -> toUpper (CodeUnits.singleton c)
  ToLower -> toLower (CodeUnits.singleton c)
  Toggled -> if toUpper (CodeUnits.singleton c) == CodeUnits.singleton c then toLower (CodeUnits.singleton c) else toUpper (CodeUnits.singleton c)

-- | Takes the region out of the document, into the register.
cut :: Here -> Register -> Region -> Transaction -> Effect VimState
cut here register region tr = do
  let range = rangeOf here.text region
  let content = { slice: slice here.doc range.from range.to, linewise: isLines region }
  case region of
    Chars _ _ -> delete tr range.from range.to
    Lines _ _ -> do
      deleteBlocks tr range.from range.to
      emptied <- docOf tr <#> docSize
      when (emptied == 0) (insertParagraph tr (Pos 0))
  pure (remembered register false content here.vim)

-- | `J`: the next line joins this one, with one space between, its leading blanks gone; where it
-- | joined.
joinNext :: Transaction -> Int -> Effect (Maybe Pos)
joinNext tr index = do
  text <- textNow tr
  let this = lineAt text index
  let next = lineAt text (index + 1)
  let blanks = CodeUnits.toCharArray next.text # Array.takeWhile isBlank # Array.length
  let rest = CodeUnits.drop blanks next.text
  let spaced = this.text /= "" && not (endsBlank this.text) && rest /= "" && CodeUnits.take 1 rest /= ")"
  if index + 1 >= lineCount text || this.kind == AtomLine || next.kind == AtomLine then pure Nothing
  else do
    let at = endOf this
    delete tr at (next.start + Pos blanks)
    when spaced (insertText tr " " at at)
    pure (Just at)
  where
  endsBlank line = CodeUnits.charAt (CodeUnits.length line - 1) line # maybe false isBlank

inserting :: Here -> Command -> Count -> Entry -> Effect Unit
inserting here command count entry = case entry, line.kind of
  LineBelow, _ -> openLine true
  LineAbove, _ -> openLine false
  AtCursor, AtomLine -> openLine false
  AtLineStart, AtomLine -> openLine false
  _, AtomLine -> openLine true
  _, TextLine -> changing here \tr -> do
    let offset = case entry of
          AfterCursor -> min (lengthOf line) (here.cursor.offset + 1)
          AtLineStart -> (firstNonBlank here.text here.cursor.line).offset
          AtLineEnd -> lengthOf line
          _ -> here.cursor.offset
    let at = line.start + Pos offset
    setTextSelection tr at at
    pure (typing at)
  where
  line = lineAt here.text here.cursor.line
  typing at = here.vim { mode = Insert, insertion = Just { start: at, command, times: fromMaybe 1 count, marks: Nothing }, goal = Nothing }
  -- A new line below or above: what Enter makes at the end or start of this one (a list item in a
  -- list, a paragraph after a heading); a paragraph next to an atom.
  openLine below = case line.kind of
    AtomLine -> changing here \tr -> do
      let at = if below then line.whole.to else line.whole.from
      insertParagraph tr at
      setTextSelection tr (at + Pos 1) (at + Pos 1)
      pure (typing (at + Pos 1))
    TextLine -> do
      changing here \tr -> do
        let at = if below then endOf line else line.start
        setTextSelection tr at at
        pure here.vim { mode = Insert }
      void (press here.view (pressedKey (Key "<CR>")))
      after <- lookAround here.hooks here.view here.vim
      commit after \tr -> do
        let at = if below then (selection after.state).head else (lineAt after.text here.cursor.line).start
        setTextSelection tr at at
        pure (vimState after.state) { mode = Insert, insertion = Just { start: at, command, times: fromMaybe 1 count, marks: Nothing } }

-- | `r`: the characters under the cursor become this one, keeping their marks.
replaced :: Here -> Command -> Count -> Char -> Effect Unit
replaced here command count c = do
  let n = fromMaybe 1 count
  let line = lineAt here.text here.cursor.line
  if here.cursor.offset + n > lengthOf line || line.kind == AtomLine then stay here
  else changing here \tr -> do
    let from = posOf here.text here.cursor
    insertText tr (CodeUnits.fromCharArray (Array.replicate n c)) from (from + Pos n)
    placeCursorAt tr (from + Pos (n - 1))
    pure here.vim { lastChange = Just { command, typed: Nothing } }

-- | `~`: the case of the characters under the cursor turned round, the cursor past them.
toggled :: Here -> Command -> Count -> Effect Unit
toggled here command count = do
  let line = lineAt here.text here.cursor.line
  let n = min (fromMaybe 1 count) (lengthOf line - here.cursor.offset)
  let from = posOf here.text here.cursor
  if n <= 0 || line.kind == AtomLine then stay here
  else changing here \tr -> do
    for_ (Array.range 0 (n - 1)) \i -> for_ (CodeUnits.charAt (here.cursor.offset + i) line.text) \c ->
      when (c /= '\xFFFC') (insertText tr (recased Toggled c) (from + Pos i) (from + Pos (i + 1)))
    placeCursorAt tr (from + Pos n)
    pure here.vim { lastChange = Just { command, typed: Nothing } }

-- | `p` and `P`: whole lines go below or above this one, characters after or before the cursor;
-- | in visual mode, in place of the selection.
pasted :: Here -> Command -> Register -> Count -> Side -> Effect Unit
pasted here command register count side = case recalled register here.vim of
  Nothing -> commit here \_ -> pure here.vim { message = Just "Nothing in register" }
  Just content -> changing here \tr -> case here.vim.mode of
    Visual _ -> do
      let region = selectedRegion here
      emptied <- cut here Nothing region tr
      let at = case region of
            Chars a _ -> posOf here.text a
            Lines a _ -> (lineAt here.text a).whole.from
      end <- replace tr at at content.slice
      landAfterPaste tr content.linewise at end
      pure emptied { mode = Normal }
    _ -> do
      let line = lineAt here.text here.cursor.line
      let at = case content.linewise, side of
            true, After -> line.whole.to
            true, Before -> line.whole.from
            false, After | lengthOf line > 0 && line.kind == TextLine -> posOf here.text here.cursor + Pos 1
            false, _ -> posOf here.text here.cursor
      end <- Array.foldM (\_ _ -> replace tr at at content.slice) at (Array.range 1 (fromMaybe 1 count))
      landAfterPaste tr content.linewise at end
      pure here.vim { mode = Normal, lastChange = Just { command, typed: Nothing } }
  where
  landAfterPaste tr linewise at end
    | linewise = placeCursor tr \text -> firstNonBlank text (Array.findIndex (\l -> l.start >= at) text # fromMaybe (lineCount text - 1))
    | otherwise = placeCursorAt tr (end - Pos 1)

-- | `u` and `<C-r>`: history takes back (or brings back) whole changes; the cursor goes where
-- | the change was.
undone :: Here -> Count -> (View -> Effect Boolean) -> Effect Unit
undone here count act = do
  for_ (Array.range 1 (fromMaybe 1 count)) \_ -> act here.view
  after <- lookAround here.hooks here.view here.vim
  commit after \tr -> do
    placeCursorAt tr (selection after.state).from
    pure here.vim { mode = Normal, insertion = Nothing }

-- | `.`: the last change again, typing and all.
repeated :: Here -> Count -> Effect Unit
repeated here count = case here.vim.lastChange of
  Nothing -> stay here
  Just change -> do
    run here.hooks here.view here.vim (withCount count change.command)
    for_ change.typed \typed -> do
      now <- lookAround here.hooks here.view (vimState here.state)
      let vim = vimState now.state
      when (vim.mode == Insert) do
        commit now { vim = vim } \tr -> do
          let at = (selection now.state).head
          end <- replace tr at at typed
          setTextSelection tr end end
          pure vim
        typedIn <- lookAround here.hooks here.view vim
        escaped typedIn { vim = vimState typedIn.state }
    done <- lookAround here.hooks here.view here.vim
    commit done \_ -> pure (vimState done.state) { lastChange = Just change }

visualized :: Here -> VisualKind -> Effect Unit
visualized here kind = case here.vim.mode of
  Visual current | current == kind -> commit here \tr -> do
    placeCursorAt tr here.vim.visual.head
    pure here.vim { mode = Normal }
  Visual _ -> commit here \tr -> do
    selectVisually tr kind here.vim.visual
    pure here.vim { mode = Visual kind }
  _ -> commit here \tr -> do
    let at = posOf here.text here.cursor
    selectVisually tr kind { anchor: at, head: at }
    pure here.vim { mode = Visual kind, visual = { anchor: at, head: at } }

escaped :: Here -> Effect Unit
escaped here = case here.vim.mode of
  Insert -> commit here \tr -> do
    let head = (selection here.state).head
    let typed = here.vim.insertion >>= \insertion -> if insertion.start <= head then Just (slice here.doc insertion.start head) else Nothing
    end <- case here.vim.insertion, typed of
      Just insertion, Just piece | insertion.times > 1 -> Array.foldM (\at _ -> replace tr at at piece) head (Array.range 2 insertion.times)
      _, _ -> pure head
    placeCursor tr \text -> spotOf text end # \at -> at { offset = max 0 (at.offset - 1) }
    pure here.vim
      { mode = Normal
      , insertion = Nothing
      , goal = Nothing
      , lastChange = (here.vim.insertion <#> \insertion -> { command: insertion.command, typed }) <|> here.vim.lastChange
      }
  Visual _ -> commit here \tr -> do
    placeCursorAt tr here.vim.visual.head
    pure here.vim { mode = Normal }
  Normal -> commit here \_ -> pure here.vim

-- | Enter on the command line: a search, or an ex command.
submitted :: Here -> Prompt -> String -> Effect Unit
submitted here prompt typed = case prompt of
  SearchPrompt direction -> do
    let pattern = if typed == "" then maybe "" _.search.pattern here.vim.search else typed
    moved here { vim = here.vim { search = Just { search: { pattern, wholeWord: false }, direction }, highlight = true } } Nothing (NextMatch false)
  ExPrompt -> case parseEx typed of
    Just Write -> do
      commit here \_ -> pure here.vim { message = Just "written" }
      here.hooks.write
    Just NoHighlight -> commit here \_ -> pure here.vim { highlight = false }
    Just (GoToLine n) -> moved here (Just n) FirstLine
    Just (Substitute substitution) -> substituted here substitution
    Nothing -> commit here \_ -> pure here.vim { message = Just ("Not an editor command: " <> typed) }

-- | `:s/this/that/g` in this line, `:%s/…` in all of them; literally, with the marks kept.
substituted :: Here -> { everywhere :: Boolean, from :: String, to :: String, global :: Boolean } -> Effect Unit
substituted here substitution = do
  let lines = if substitution.everywhere then Array.range 0 (lineCount here.text - 1) else [ here.cursor.line ]
  let places = Array.concat (lines <#> placesIn)
  if Array.null places then commit here \_ -> pure here.vim { message = Just ("Pattern not found: " <> substitution.from) }
  else changing here \tr -> do
    for_ (Array.reverse places) \at -> insertText tr substitution.to at (at + Pos (CodeUnits.length substitution.from))
    placeCursor tr \text -> firstNonBlank text (fromMaybe here.cursor.line (Array.last lines >>= \_ -> (Array.last places <#> \at -> (spotOf here.text at).line)))
    pure here.vim { mode = Normal }
  where
  placesIn index = do
    let line = lineAt here.text index
    let found = everyIndex line.text 0
    (if substitution.global then found else Array.take 1 found) <#> \offset -> line.start + Pos offset
  everyIndex text from = case CodeUnits.indexOf' (Pattern substitution.from) from text of
    Just i -> Array.cons i (everyIndex text (i + max 1 (CodeUnits.length substitution.from)))
    Nothing -> []

-- | After a change vim didn't make: a selection made with the mouse is visual mode; otherwise
-- | the cursor sits on a character, in normal mode.
adjusted :: Array Transaction -> State -> Effect (Nullable Transaction)
adjusted transactions state = do
  let vim = vimState state
  let chosen = selection state
  let text = textOf (stateDoc state)
  let selecting = not chosen.empty && not chosen.node && not (Array.any docChanged transactions)
  let ends = { anchor: chosen.anchor, head: if chosen.head > chosen.anchor then chosen.head - Pos 1 else chosen.head }
  if Array.any hasVim transactions then pure null
  else if vim.mode == Insert then keepTyping vim chosen
  else do
    tr <- transaction state
    case vim.mode, selecting of
      Normal, true -> setVim tr vim { mode = Visual Charwise, visual = ends }
      Visual _, true -> setVim tr vim { visual = ends }
      _, _ -> do
        let at = clampToChar text (spotOf text (if chosen.node || not chosen.empty then chosen.from else chosen.head))
        when (posOf text at /= chosen.head || not chosen.empty && not chosen.node) (placeCursor tr (const at))
        setVim tr vim { mode = Normal }
    pure (notNull tr)
  where
  -- Text typed in place of what `c` took out has its marks, even a note's that doesn't grow at
  -- its end by itself.
  keepTyping vim chosen = case vim.insertion >>= \insertion -> insertion.marks <#> \marks -> insertion.start /\ marks of
    Just (start /\ marks) | Array.any docChanged transactions && chosen.empty && chosen.head >= start -> do
      tr <- transaction state
      setStoredMarks tr marks
      pure (notNull tr)
    _ -> pure null

-- | The block cursor on the character (or atom) under the cursor in normal and visual mode, as a
-- | highlight, so moving it changes nothing but paint; and what the search finds.
paint :: State -> Array Decoration
paint state = matches <> cursor
  where
  vim = vimState state
  doc = stateDoc state
  chosen = selection state
  at = case vim.mode of
    Visual _ -> vim.visual.head
    _ -> if chosen.node then chosen.from else chosen.head
  cursor = case vim.mode, charKind doc at of
    Insert, _ -> []
    _, TextChar -> [ { kind: "highlight", from: at, to: at + Pos 1, className: "vim-cursor" } ]
    _, InlineAtom -> [ { kind: "highlight", from: at, to: at + Pos 1, className: "vim-cursor" } ]
    _, BlockAtom -> []
    _, NoChar -> [ { kind: "widget", from: at, to: at, className: "vim-cursor vim-cursor-empty" } ]
  searching = case vim.commandLine of
    Just { prompt: SearchPrompt _, typed } | typed /= "" -> Just { pattern: typed, wholeWord: false }
    _ | vim.highlight -> vim.search <#> _.search
    _ -> Nothing
  matches = case searching of
    Just search | search.pattern /= "" -> allMatches search (textOf doc) <#> \found -> { kind: "inline", from: found.from, to: found.to, className: "vim-match" }
    _ -> []

-- | The mode as a class on the editor; the browser's caret hidden where the block cursor shows.
attributes :: State -> { class :: String, style :: String }
attributes state = case (vimState state).mode of
  Insert -> { class: "vim vim-insert", style: "" }
  Normal -> { class: "vim vim-normal", style: "caret-color: transparent" }
  Visual _ -> { class: "vim vim-visual", style: "caret-color: transparent" }

-- | Nothing happens but what vim remembers (keys typed so far forgotten, a message).
stay :: Here -> Effect Unit
stay here = commit here \_ -> pure here.vim

-- | The editor focused with the cursor on the first line on screen (below whatever covers the
-- | top of the window), the page staying where it is.
focusOnScreen :: Hooks -> View -> Effect Unit
focusOnScreen hooks view = do
  here <- lookAround hooks view (initial :: VimState)
  box <- editorBox view
  found <- Array.foldM (\found below -> if found == Nothing then posAt view { left: box.left + 2.0, top: max box.top 0.0 + below } else pure found) Nothing [ 12.0, 60.0, 120.0, 200.0 ]
  let vim = vimState here.state
  commit here { vim = vim } \tr -> do
    for_ found \at -> placeCursor tr \text -> firstNonBlank text (spotOf text at).line
    pure vim
  focusView view
