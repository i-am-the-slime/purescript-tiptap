-- | Keys in, commands out: what a sequence of keys means in normal and visual mode, or that it
-- | needs more keys, or that it means nothing.
-- |
-- |     parse Normal (keys "2d3w") == Complete (Operate Nothing Delete (Just 6) (ByMotion (NextWord Small)))
module Tiptap.Vim.Command
  ( Key(..)
  , keys
  , keyFromEvent
  , Count
  , Register
  , Motion(..)
  , Operator(..)
  , Case(..)
  , Target(..)
  , Entry(..)
  , Side(..)
  , VisualKind(..)
  , Prompt(..)
  , Command(..)
  , ParseMode(..)
  , Parsed(..)
  , parse
  , withCount
  , Ex(..)
  , parseEx
  ) where

import Prelude

import Control.Alt (class Alt, (<|>))
import Control.Plus (class Plus)
import Data.Array as Array
import Data.Foldable (oneOf)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (class Newtype)
import Data.String (Pattern(..), drop, joinWith, split, stripPrefix, stripSuffix, take)
import Data.String.CodeUnits as CodeUnits
import Tiptap.Vim.Text (Direction(..), Find, ObjectKind(..), Size(..), TextObject)

-- | One key in vim's notation: `"a"`, `"A"`, `" "`, `"<Esc>"`, `"<CR>"`, `"<C-r>"`.
newtype Key = Key String

derive instance Newtype Key _
derive newtype instance Eq Key
derive newtype instance Show Key

-- | Keys as written in vim: `keys "ciwNeu<Esc>"`; `<lt>` is `<`.
keys :: String -> Array Key
keys written = case CodeUnits.uncons written of
  Nothing -> []
  Just { head: '<', tail } | Just name <- Array.find (\candidate -> take (CodeUnits.length candidate + 1) tail == candidate <> ">") named ->
    Array.cons (Key (if name == "lt" then "<" else "<" <> name <> ">")) (keys (drop (CodeUnits.length name + 1) tail))
  Just { head, tail } -> Array.cons (Key (CodeUnits.singleton head)) (keys tail)
  where
  named = [ "Esc", "CR", "BS", "Del", "Tab", "Left", "Right", "Up", "Down", "Home", "End", "lt", "C-r", "C-[", "C-c" ]

-- | The key a keyboard event means to vim; `Nothing` for keys that aren't vim's: ⌘ shortcuts,
-- | modifiers on their own, dead keys, keys while composing.
keyFromEvent :: { key :: String, ctrl :: Boolean, meta :: Boolean, alt :: Boolean, composing :: Boolean } -> Maybe Key
keyFromEvent event
  | event.meta || event.composing = Nothing
  | event.ctrl = Just (Key ("<C-" <> event.key <> ">"))
  | CodeUnits.length event.key == 1 = Just (Key event.key)
  | otherwise = case event.key of
      "Escape" -> Just (Key "<Esc>")
      "Enter" -> Just (Key "<CR>")
      "Backspace" -> Just (Key "<BS>")
      "Delete" -> Just (Key "<Del>")
      "Tab" -> Just (Key "<Tab>")
      "ArrowLeft" -> Just (Key "<Left>")
      "ArrowRight" -> Just (Key "<Right>")
      "ArrowUp" -> Just (Key "<Up>")
      "ArrowDown" -> Just (Key "<Down>")
      "Home" -> Just (Key "<Home>")
      "End" -> Just (Key "<End>")
      _ -> Nothing

-- | How many times; `Nothing` when no count was typed.
type Count = Maybe Int

-- | A register's name, `Nothing` for the unnamed one.
type Register = Maybe String

data Motion
  = Left
  | Right
  | Down
  | Up
  | NextWord Size
  | PrevWord Size
  | WordEnd Size
  | LineStart
  | FirstNonBlankOfLine
  | LineEnd
  | FirstLine
  | LastLine
  | NextBlock
  | PrevBlock
  | FindChar Find
  | RepeatFind Boolean
  | MatchingBracket
  | NextMatch Boolean

derive instance Eq Motion

instance Show Motion where
  show = case _ of
    Left -> "h"
    Right -> "l"
    Down -> "j"
    Up -> "k"
    NextWord size -> sized size "w"
    PrevWord size -> sized size "b"
    WordEnd size -> sized size "e"
    LineStart -> "0"
    FirstNonBlankOfLine -> "^"
    LineEnd -> "$"
    FirstLine -> "gg"
    LastLine -> "G"
    NextBlock -> "}"
    PrevBlock -> "{"
    FindChar find -> (case find.direction, find.till of
      Forward, false -> "f"
      Forward, true -> "t"
      Backward, false -> "F"
      Backward, true -> "T") <> CodeUnits.singleton find.char
    RepeatFind reversed -> if reversed then "," else ";"
    MatchingBracket -> "%"
    NextMatch reversed -> if reversed then "N" else "n"
    where
    sized size key = case size of
      Small -> key
      Big -> CodeUnits.singleton (fromMaybe 'W' (CodeUnits.charAt 0 (upper key)))
    upper = case _ of
      "w" -> "W"
      "b" -> "B"
      _ -> "E"

data Case = ToUpper | ToLower | Toggled

derive instance Eq Case

data Operator = Delete | Change | Yank | Note | Indent | Outdent | Recase Case | JoinLines | ReplaceEach Char

derive instance Eq Operator

instance Show Operator where
  show = case _ of
    Delete -> "d"
    Change -> "c"
    Yank -> "y"
    Note -> "gc"
    Indent -> ">"
    Outdent -> "<"
    Recase ToUpper -> "gU"
    Recase ToLower -> "gu"
    Recase Toggled -> "g~"
    JoinLines -> "J"
    ReplaceEach c -> "r" <> CodeUnits.singleton c

-- | What an operator works on: where a motion goes, a text object, whole lines (`dd`), or what
-- | visual mode selected.
data Target = ByMotion Motion | ByObject TextObject | WholeLines | Selected

derive instance Eq Target

instance Show Target where
  show = case _ of
    ByMotion motion -> show motion
    ByObject object -> (if object.around then "a " else "i ") <> show object.kind
    WholeLines -> "lines"
    Selected -> "selection"

-- | Where `i`, `a`, `I`, `A`, `o` and `O` start typing.
data Entry = AtCursor | AfterCursor | AtLineStart | AtLineEnd | LineBelow | LineAbove

derive instance Eq Entry

instance Show Entry where
  show = case _ of
    AtCursor -> "i"
    AfterCursor -> "a"
    AtLineStart -> "I"
    AtLineEnd -> "A"
    LineBelow -> "o"
    LineAbove -> "O"

data Side = Before | After

derive instance Eq Side

data VisualKind = Charwise | Linewise

derive instance Eq VisualKind

data Prompt = SearchPrompt Direction | ExPrompt

derive instance Eq Prompt

data Command
  = Move Count Motion
  | Operate Register Operator Count Target
  | InsertAt Count Entry
  | Replace Count Char
  | ToggleCase Count
  | Paste Register Count Side
  | Undo Count
  | Redo Count
  | Repeat Count
  | Visualize VisualKind
  | SwapEnds
  | SelectObject TextObject
  | Ask Prompt
  | Submit Prompt String
  | SearchWord Direction
  | Escape

derive instance Eq Command

instance Show Command where
  show = case _ of
    Move n motion -> "Move " <> show n <> " " <> show motion
    Operate register operator n target -> "Operate " <> show register <> " " <> show operator <> " " <> show n <> " " <> show target
    InsertAt n entry -> "InsertAt " <> show n <> " " <> show entry
    Replace n c -> "Replace " <> show n <> " " <> show c
    ToggleCase n -> "ToggleCase " <> show n
    Paste register n side -> "Paste " <> show register <> " " <> show n <> (if side == After then " p" else " P")
    Undo n -> "Undo " <> show n
    Redo n -> "Redo " <> show n
    Repeat n -> "Repeat " <> show n
    Visualize kind -> if kind == Charwise then "v" else "V"
    SwapEnds -> "o"
    SelectObject object -> "SelectObject " <> show (ByObject object)
    Ask prompt -> "Ask " <> promptKey prompt
    Submit prompt typed -> "Submit " <> promptKey prompt <> typed
    SearchWord direction -> if direction == Forward then "*" else "#"
    Escape -> "Esc"
    where
    promptKey = case _ of
      SearchPrompt Forward -> "/"
      SearchPrompt Backward -> "?"
      ExPrompt -> ":"

-- | The same command, done `count` times.
withCount :: Count -> Command -> Command
withCount count command = case count, command of
  Nothing, _ -> command
  _, Operate register operator _ target -> Operate register operator count target
  _, InsertAt _ entry -> InsertAt count entry
  _, Replace _ c -> Replace count c
  _, ToggleCase _ -> ToggleCase count
  _, Paste register _ side -> Paste register count side
  _, Move _ motion -> Move count motion
  _, _ -> command

data ParseMode = NormalKeys | VisualKeys

data Parsed = Complete Command | Incomplete | Invalid

derive instance Eq Parsed

instance Show Parsed where
  show = case _ of
    Complete command -> "Complete (" <> show command <> ")"
    Incomplete -> "Incomplete"
    Invalid -> "Invalid"

-- | What the keys typed so far mean; keys after a complete command are left over (and ignored).
parse :: ParseMode -> Array Key -> Parsed
parse mode typed = case runParser (if isNormal then normal else visual) typed of
  Got command _ -> Complete command
  Wanting -> Incomplete
  Failing -> Invalid
  where
  isNormal = case mode of
    NormalKeys -> true
    VisualKeys -> false

normal :: Parser Command
normal = do
  register <- registerName
  count <- countOf
  oneOf
    [ the "d" *> operated register count Delete "d"
    , the "c" *> operated register count Change "c"
    , the "y" *> operated register count Yank "y"
    , the ">" *> operated register count Indent ">"
    , the "<" *> operated register count Outdent "<"
    , the "g" *> oneOf
        [ the "c" *> operated register count Note "c"
        , the "~" *> operated register count (Recase Toggled) "~"
        , the "u" *> operated register count (Recase ToLower) "u"
        , the "U" *> operated register count (Recase ToUpper) "U"
        , the "J" $> Operate register JoinLines (Just (max 2 (fromMaybe 2 count))) WholeLines
        ]
    , (the "x" <|> the "<Del>") $> Operate register Delete count (ByMotion Right)
    , the "X" $> Operate register Delete count (ByMotion Left)
    , the "D" $> Operate register Delete count (ByMotion LineEnd)
    , the "C" $> Operate register Change count (ByMotion LineEnd)
    , the "s" $> Operate register Change count (ByMotion Right)
    , the "S" $> Operate register Change count WholeLines
    , the "Y" $> Operate register Yank count WholeLines
    , the "J" $> Operate register JoinLines (Just (max 2 (fromMaybe 2 count))) WholeLines
    , the "i" $> InsertAt count AtCursor
    , the "a" $> InsertAt count AfterCursor
    , the "I" $> InsertAt count AtLineStart
    , the "A" $> InsertAt count AtLineEnd
    , the "o" $> InsertAt count LineBelow
    , the "O" $> InsertAt count LineAbove
    , the "r" *> (typedChar <#> Replace count)
    , the "~" $> ToggleCase count
    , the "p" $> Paste register count After
    , the "P" $> Paste register count Before
    , the "u" $> Undo count
    , the "<C-r>" $> Redo count
    , the "." $> Repeat count
    , the "v" $> Visualize Charwise
    , the "V" $> Visualize Linewise
    , prompts
    , the "*" $> SearchWord Forward
    , the "#" $> SearchWord Backward
    , escape $> Escape
    , motionKeys <#> Move count
    ]

visual :: Parser Command
visual = do
  register <- registerName
  count <- countOf
  oneOf
    [ (the "d" <|> the "x" <|> the "<Del>") $> Operate register Delete count Selected
    , (the "c" <|> the "s") $> Operate register Change count Selected
    , the "y" $> Operate register Yank count Selected
    , the ">" $> Operate register Indent count Selected
    , the "<" $> Operate register Outdent count Selected
    , the "~" $> Operate register (Recase Toggled) count Selected
    , the "u" $> Operate register (Recase ToLower) count Selected
    , the "U" $> Operate register (Recase ToUpper) count Selected
    , the "J" $> Operate register JoinLines count Selected
    , the "r" *> (typedChar <#> \c -> Operate register (ReplaceEach c) count Selected)
    , the "g" *> (the "c" $> Operate register Note count Selected)
    , the "p" $> Paste register count After
    , the "P" $> Paste register count Before
    , the "o" $> SwapEnds
    , textObject <#> SelectObject
    , the "v" $> Visualize Charwise
    , the "V" $> Visualize Linewise
    , prompts
    , escape $> Escape
    , motionKeys <#> Move count
    ]

prompts :: Parser Command
prompts = oneOf
  [ the "/" $> Ask (SearchPrompt Forward)
  , the "?" $> Ask (SearchPrompt Backward)
  , the ":" $> Ask ExPrompt
  ]

escape :: Parser Unit
escape = the "<Esc>" <|> the "<C-[>" <|> the "<C-c>"

-- | After an operator: its own key again for whole lines (`dd`), a text object, or a motion,
-- | with a count of its own that multiplies (`2d3w`).
operated :: Register -> Count -> Operator -> String -> Parser Command
operated register count operator again = do
  inner <- countOf
  let total = times count inner
  oneOf
    [ the again $> Operate register operator total WholeLines
    , textObject <#> ByObject >>> Operate register operator total
    , motionKeys <#> ByMotion >>> Operate register operator total
    ]
  where
  times = case _, _ of
    Just a, Just b -> Just (a * b)
    Just a, Nothing -> Just a
    Nothing, b -> b

motionKeys :: Parser Motion
motionKeys = oneOf
  [ (the "h" <|> the "<Left>" <|> the "<BS>") $> Left
  , (the "l" <|> the "<Right>" <|> the " ") $> Right
  , (the "j" <|> the "<Down>" <|> the "<CR>") $> Down
  , (the "k" <|> the "<Up>") $> Up
  , the "w" $> NextWord Small
  , the "W" $> NextWord Big
  , the "b" $> PrevWord Small
  , the "B" $> PrevWord Big
  , the "e" $> WordEnd Small
  , the "E" $> WordEnd Big
  , (the "0" <|> the "<Home>") $> LineStart
  , the "^" $> FirstNonBlankOfLine
  , (the "$" <|> the "<End>") $> LineEnd
  , the "g" *> the "g" $> FirstLine
  , the "G" $> LastLine
  , the "}" $> NextBlock
  , the "{" $> PrevBlock
  , the "f" *> found Forward false
  , the "t" *> found Forward true
  , the "F" *> found Backward false
  , the "T" *> found Backward true
  , the ";" $> RepeatFind false
  , the "," $> RepeatFind true
  , the "%" $> MatchingBracket
  , the "n" $> NextMatch false
  , the "N" $> NextMatch true
  ]
  where
  found direction till = typedChar <#> \char -> FindChar { char, direction, till }

textObject :: Parser TextObject
textObject = do
  around <- (the "i" $> false) <|> (the "a" $> true)
  Key name <- anyKey
  kind <- case name of
    "w" -> pure (WordObject Small)
    "W" -> pure (WordObject Big)
    "\"" -> pure (Quoted [ '"', '„', '“', '”' ])
    "'" -> pure (Quoted [ '\'', '‚', '‘', '’' ])
    "`" -> pure (Quoted [ '`' ])
    "(" -> pure (Bracketed '(' ')')
    ")" -> pure (Bracketed '(' ')')
    "b" -> pure (Bracketed '(' ')')
    "[" -> pure (Bracketed '[' ']')
    "]" -> pure (Bracketed '[' ']')
    "{" -> pure (Bracketed '{' '}')
    "}" -> pure (Bracketed '{' '}')
    "B" -> pure (Bracketed '{' '}')
    "<" -> pure (Bracketed '<' '>')
    ">" -> pure (Bracketed '<' '>')
    "p" -> pure Paragraph
    _ -> failing
  pure { around, kind }

registerName :: Parser Register
registerName = (the "\"" *> (anyKey >>= \(Key name) -> if CodeUnits.length name == 1 then pure (Just name) else failing)) <|> pure Nothing

-- | A count starts with 1–9; `0` alone is a motion.
countOf :: Parser Count
countOf = (Just <$> digits) <|> pure Nothing
  where
  digits = do
    first <- digit (_ /= "0")
    rest <- manyOf (digit (const true))
    pure (Int.fromString (first <> joinWith "" rest) # fromMaybe 1)
  digit allowed = anyKey >>= \(Key name) -> if allowed name && Array.elem name [ "0", "1", "2", "3", "4", "5", "6", "7", "8", "9" ] then pure name else failing

-- | A character typed after `f`, `t` or `r`.
typedChar :: Parser Char
typedChar = anyKey >>= \(Key name) -> case CodeUnits.toCharArray name of
  [ c ] -> pure c
  _ -> failing

the :: String -> Parser Unit
the wanted = anyKey >>= \(Key name) -> if name == wanted then pure unit else failing

data Result a = Got a (Array Key) | Wanting | Failing

-- | Reads keys; runs out of them with `Wanting`, so a command can be typed one key at a time.
newtype Parser a = Parser (Array Key -> Result a)

runParser :: forall a. Parser a -> Array Key -> Result a
runParser (Parser parser) = parser

instance Functor Parser where
  map f parser = Parser \input -> case runParser parser input of
    Got a rest -> Got (f a) rest
    Wanting -> Wanting
    Failing -> Failing

instance Apply Parser where
  apply = ap

instance Applicative Parser where
  pure a = Parser (Got a)

instance Bind Parser where
  bind parser f = Parser \input -> case runParser parser input of
    Got a rest -> runParser (f a) rest
    Wanting -> Wanting
    Failing -> Failing

instance Monad Parser

-- | The second only when the first can't be it: when the first wants more keys, so does this.
instance Alt Parser where
  alt first second = Parser \input -> case runParser first input of
    Failing -> runParser second input
    other -> other

instance Plus Parser where
  empty = failing

anyKey :: Parser Key
anyKey = Parser \input -> case Array.uncons input of
  Just { head, tail } -> Got head tail
  Nothing -> Wanting

failing :: forall a. Parser a
failing = Parser \_ -> Failing

-- | As many as there are; at the end of the keys, as many as there were.
manyOf :: forall a. Parser a -> Parser (Array a)
manyOf parser = Parser (go [])
  where
  go found input = case runParser parser input of
    Got a rest -> go (Array.snoc found a) rest
    _ -> Got found input

-- | What `:` can do: write, substitute in this line or all of them, stop highlighting, go to a
-- | line.
data Ex
  = Write
  | Substitute { everywhere :: Boolean, from :: String, to :: String, global :: Boolean }
  | NoHighlight
  | GoToLine Int

derive instance Eq Ex

instance Show Ex where
  show = case _ of
    Write -> "Write"
    Substitute s -> "Substitute " <> show s.everywhere <> " " <> show s.from <> " " <> show s.to <> " " <> show s.global
    NoHighlight -> "NoHighlight"
    GoToLine n -> "GoToLine " <> show n

parseEx :: String -> Maybe Ex
parseEx typed = case stripPrefix (Pattern "%s") typed, stripPrefix (Pattern "s") typed of
  _, _ | Array.elem typed [ "w", "write", "w!", "wq", "x", "up", "update" ] -> Just Write
  _, _ | Array.elem typed [ "noh", "nohl", "nohlsearch" ] -> Just NoHighlight
  _, _ | Just n <- Int.fromString typed -> Just (GoToLine n)
  Just rest, _ -> substitute true rest
  _, Just rest -> substitute false rest
  _, _ -> Nothing
  where
  substitute everywhere rest = case split (Pattern "/") rest of
    [ "", from, to ] | from /= "" -> Just (Substitute { everywhere, from, to, global: false })
    [ "", from, to, flags ] | from /= "" -> Just (Substitute { everywhere, from, to, global: flags == "g" || stripSuffix (Pattern "g") flags /= Nothing })
    _ -> Nothing
