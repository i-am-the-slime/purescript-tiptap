-- | The document as vim sees it: lines of characters. A line is a textblock (paragraph,
-- | heading, the text of a list item, a code block) or an atom between blocks; an atom in the
-- | text, or a hard break, is one character (`atom`), so the cursor never goes inside it.
-- |
-- | Everything here is pure: where a motion goes, what a text object covers, where a search
-- | finds something.
module Tiptap.Vim.Text
  ( Pos(..)
  , Range
  , LineKind(..)
  , Line
  , Text
  , Spot
  , atom
  , lineFrom
  , lineAt
  , lineCount
  , lengthOf
  , lastOffset
  , endOf
  , posOf
  , spotOf
  , clampToChar
  , clampToLine
  , charAt
  , CharClass(..)
  , classOf
  , isBlank
  , Size(..)
  , firstNonBlank
  , nextWordStart
  , prevWordStart
  , nextWordEnd
  , Direction(..)
  , Find
  , findChar
  , matchingBracket
  , nextBlock
  , prevBlock
  , Search
  , matchesIn
  , findMatch
  , allMatches
  , Region(..)
  , ObjectKind(..)
  , TextObject
  , objectRegion
  , wordAt
  , ordered
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Control.Alt ((<|>))
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (class Newtype, un)
import Data.String (toLower)
import Data.String.CodeUnits as CodeUnits
import Data.String.Pattern (Pattern(..))
import Data.Tuple.Nested (type (/\), (/\))
import Data.Char (toCharCode)

-- | A position in the ProseMirror document.
newtype Pos = Pos Int

derive instance Newtype Pos _
derive newtype instance Eq Pos
derive newtype instance Ord Pos
derive newtype instance Show Pos
derive newtype instance Semiring Pos
derive newtype instance Ring Pos

type Range = { from :: Pos, to :: Pos }

data LineKind = TextLine | AtomLine

derive instance Eq LineKind

-- | Where its first character is, its characters, and what `dd` takes away: the block, or the
-- | list item or quote it is the only thing in.
type Line = { start :: Pos, text :: String, kind :: LineKind, whole :: Range }

type Text = Array Line

-- | A character in the text: which line, and how far into it (in UTF-16 code units, like
-- | ProseMirror). The offset may be the line's length: just after its last character.
type Spot = { line :: Int, offset :: Int }

-- | An atom or hard break in the text.
atom :: Char
atom = '\xFFFC'

-- | A line from what ProseMirror says about the block: it takes along the nodes around it that
-- | hold nothing else.
lineFrom :: { start :: Pos, text :: String, atom :: Boolean, own :: Range, enclosing :: Array { from :: Pos, to :: Pos, children :: Int } } -> Line
lineFrom raw = { start: raw.start, text: raw.text, kind: if raw.atom then AtomLine else TextLine, whole: foldl widened { range: raw.own, alone: true } raw.enclosing # _.range }
  where
  widened acc around
    | acc.alone && around.children == 1 = { range: { from: around.from, to: around.to }, alone: true }
    | otherwise = acc { alone = false }

lineAt :: Text -> Int -> Line
lineAt text index = Array.index text index # fromMaybe { start: Pos 0, text: "", kind: TextLine, whole: { from: Pos 0, to: Pos 0 } }

lineCount :: Text -> Int
lineCount = Array.length

lengthOf :: Line -> Int
lengthOf line = CodeUnits.length line.text

-- | The offset of the line's last character (0 on an empty line).
lastOffset :: Line -> Int
lastOffset line = max 0 (lengthOf line - 1)

-- | Just after the line's last character.
endOf :: Line -> Pos
endOf line = line.start + Pos (lengthOf line)

posOf :: Text -> Spot -> Pos
posOf text spot = (lineAt text spot.line).start + Pos spot.offset

-- | The line the position is in (or the next one, between blocks), and how far into it.
spotOf :: Text -> Pos -> Spot
spotOf text pos = { line: index, offset: clamp 0 (lengthOf line) (un Pos (pos - line.start)) }
  where
  index = Array.findLastIndex (\candidate -> candidate.start <= pos) text # fromMaybe 0
  line = lineAt text index

-- | On a character: never past the last one, as in normal mode.
clampToChar :: Text -> Spot -> Spot
clampToChar text spot = { line, offset: clamp 0 (lastOffset (lineAt text line)) spot.offset }
  where
  line = clamp 0 (max 0 (lineCount text - 1)) spot.line

-- | Anywhere in the line, its end included, as in insert mode.
clampToLine :: Text -> Spot -> Spot
clampToLine text spot = { line, offset: clamp 0 (lengthOf (lineAt text line)) spot.offset }
  where
  line = clamp 0 (max 0 (lineCount text - 1)) spot.line

charAt :: Text -> Spot -> Maybe Char
charAt text spot = CodeUnits.charAt spot.offset (lineAt text spot.line).text

data CharClass = Blank | WordChar | Punctuation | AtomChar

derive instance Eq CharClass

-- | Letters (umlauts and all), digits and `_` make words; atoms are words of their own.
classOf :: Char -> CharClass
classOf c
  | c == atom = AtomChar
  | isBlank c = Blank
  | isWordChar (toCharCode c) = WordChar
  | otherwise = Punctuation

isWordChar :: Int -> Boolean
isWordChar code =
  (code >= 0x30 && code <= 0x39) || (code >= 0x41 && code <= 0x5A) || (code >= 0x61 && code <= 0x7A) || code == 0x5F
    || (code >= 0xC0 && code /= 0xD7 && code /= 0xF7 && not (code >= 0x2000 && code <= 0x2BFF) && not (code >= 0x3000 && code <= 0x303F) && not (code >= 0xFE30 && code <= 0xFE4F))

isBlank :: Char -> Boolean
isBlank c = Array.elem (toCharCode c) [ 0x20, 0x09, 0x0A, 0x0D, 0xA0, 0x202F, 0x205F, 0x3000 ] || (toCharCode c >= 0x2000 && toCharCode c <= 0x200B)

-- | `w` and `W`: words of letters, or anything between blanks.
data Size = Small | Big

derive instance Eq Size

-- | What is at a spot for word motions: a character of a class, or an empty line.
data At = OnChar CharClass | OnEmptyLine | AtEnd

derive instance Eq At

at :: Size -> Text -> Spot -> At
at size text spot
  | lengthOf (lineAt text spot.line) == 0 = OnEmptyLine
  | otherwise = case charAt text spot of
      Just c -> OnChar (sized (classOf c))
      Nothing -> AtEnd
  where
  sized = case size of
    Small -> identity
    Big -> case _ of
      Blank -> Blank
      _ -> WordChar

-- | Characters of the same word: atoms never share one.
sameWord :: CharClass -> CharClass -> Boolean
sameWord a b = a == b && a /= AtomChar

forward :: Text -> Spot -> Maybe Spot
forward text spot
  | spot.offset + 1 < lengthOf (lineAt text spot.line) = Just spot { offset = spot.offset + 1 }
  | spot.line + 1 < lineCount text = Just { line: spot.line + 1, offset: 0 }
  | otherwise = Nothing

backward :: Text -> Spot -> Maybe Spot
backward text spot
  | spot.offset > 0 = Just spot { offset = spot.offset - 1 }
  | spot.line > 0 = Just { line: spot.line - 1, offset: lastOffset (lineAt text (spot.line - 1)) }
  | otherwise = Nothing

-- | Just past the document's last character.
theEnd :: Text -> Spot
theEnd text = { line: max 0 (lineCount text - 1), offset: lengthOf (lineAt text (lineCount text - 1)) }

-- | The first character that isn't blank (the last one, if they all are).
firstNonBlank :: Text -> Int -> Spot
firstNonBlank text line = { line, offset: CodeUnits.toCharArray (lineAt text line).text # Array.findIndex (not <<< isBlank) # fromMaybe (lastOffset (lineAt text line)) }

-- | `w`: past this word and the blanks after it, to the next word or empty line; just past the
-- | end of the document when there is none.
nextWordStart :: Size -> Text -> Spot -> Spot
nextWordStart size text spot = case at size text spot of
  OnChar Blank -> overBlanks (Just spot)
  OnChar class_ -> overBlanks (forward text (endOfRun class_ spot))
  _ -> overBlanks (forward text spot)
  where
  endOfRun class_ s = case at size text s { offset = s.offset + 1 } of
    OnChar next | sameWord next class_ -> endOfRun class_ s { offset = s.offset + 1 }
    _ -> s
  overBlanks = case _ of
    Nothing -> theEnd text
    Just s -> case at size text s of
      OnChar Blank -> overBlanks (forward text s)
      _ -> s

-- | `b`: back to the start of this word, or of the one before.
prevWordStart :: Size -> Text -> Spot -> Spot
prevWordStart size text spot = case backward text spot of
  Nothing -> spot
  Just s -> startOfRun (overBlanks s)
  where
  overBlanks s = case at size text s of
    OnChar Blank -> maybe' s overBlanks (backward text s)
    _ -> s
  startOfRun s = case at size text s, s.offset of
    OnChar class_, offset | offset > 0, OnChar before <- at size text s { offset = offset - 1 }, sameWord before class_ -> startOfRun s { offset = offset - 1 }
    _, _ -> s

-- | `e`: on to the end of this word, or of the next one.
nextWordEnd :: Size -> Text -> Spot -> Spot
nextWordEnd size text spot = case forward text spot of
  Nothing -> spot
  Just s -> endOfRun (overBlanks s)
  where
  overBlanks s = case at size text s of
    OnChar Blank -> maybe' s overBlanks (forward text s)
    OnEmptyLine -> maybe' s overBlanks (forward text s)
    _ -> s
  endOfRun s = case at size text s of
    OnChar class_ | s.offset + 1 < lengthOf (lineAt text s.line), OnChar after <- at size text s { offset = s.offset + 1 }, sameWord after class_ -> endOfRun s { offset = s.offset + 1 }
    _ -> s

maybe' :: forall a b. b -> (a -> b) -> Maybe a -> b
maybe' fallback f = case _ of
  Just a -> f a
  Nothing -> fallback

data Direction = Forward | Backward

derive instance Eq Direction

-- | `f`, `t`, `F` and `T`: a character to find in the line, which way, and whether to stop just
-- | before it.
type Find = { char :: Char, direction :: Direction, till :: Boolean }

-- | Where the character is found the `count`th time, or stopped before; `again` for `;`, which
-- | doesn't stay put in front of the character it stopped at.
findChar :: Text -> Find -> Boolean -> Int -> Spot -> Maybe Spot
findChar text find again count spot = found <#> \offset -> spot { offset = stopped offset }
  where
  chars = CodeUnits.toCharArray (lineAt text spot.line).text
  skip = if again && find.till then 1 else 0
  found = case find.direction of
    Forward -> Array.index (Array.filter (\i -> Array.index chars i == Just find.char) (Array.range (spot.offset + 1 + skip) (Array.length chars - 1))) (count - 1)
    Backward -> Array.index (Array.filter (\i -> Array.index chars i == Just find.char) (Array.reverse (Array.range 0 (spot.offset - 1 - skip)))) (count - 1)
  stopped offset
    | find.till = case find.direction of
        Forward -> offset - 1
        Backward -> offset + 1
    | otherwise = offset

-- | `%`: from the next bracket in the line to the one it pairs with.
matchingBracket :: Text -> Spot -> Maybe Spot
matchingBracket text spot = do
  start <- Array.findIndex isBracket (Array.drop spot.offset chars) <#> (_ + spot.offset)
  c <- Array.index chars start
  pairing <- Array.find (\(open /\ close) -> c == open || c == close) brackets
  matched <- scan pairing (c == fst' pairing) start
  pure spot { offset = matched }
  where
  chars = CodeUnits.toCharArray (lineAt text spot.line).text
  isBracket c = Array.any (\(open /\ close) -> c == open || c == close) brackets
  fst' (open /\ _) = open
  scan (open /\ close) opening from = go (if opening then from + 1 else from - 1) 0
    where
    go i depth = case Array.index chars i of
      Nothing -> Nothing
      Just c
        | c == (if opening then close else open) && depth == 0 -> Just i
        | c == (if opening then close else open) -> go (step i) (depth - 1)
        | c == (if opening then open else close) -> go (step i) (depth + 1)
        | otherwise -> go (step i) depth
    step i = if opening then i + 1 else i - 1

brackets :: Array (Char /\ Char)
brackets = [ '(' /\ ')', '[' /\ ']', '{' /\ '}' ]

-- | `}`: to the start of a block further down, or past the end of the last.
nextBlock :: Text -> Int -> Spot -> Spot
nextBlock text count spot
  | spot.line + count < lineCount text = { line: spot.line + count, offset: 0 }
  | otherwise = theEnd text

-- | `{`: to the start of this block, or of one further up.
prevBlock :: Text -> Int -> Spot -> Spot
prevBlock _ count spot = { line: max 0 (spot.line - (if spot.offset > 0 then count - 1 else count)), offset: 0 }

-- | What `/`, `?`, `*` and `#` look for: the text, ignoring case unless it has capitals; with
-- | `wholeWord`, not as part of a longer word.
type Search = { pattern :: String, wholeWord :: Boolean }

-- | Where in the line the search finds something.
matchesIn :: Search -> String -> Array Int
matchesIn search line
  | search.pattern == "" = []
  | otherwise = go 0 [] # Array.filter whole
  where
  caseSensitive = toLower search.pattern /= search.pattern
  folded = if caseSensitive then identity else toLower
  needle = folded search.pattern
  haystack = folded line
  size = CodeUnits.length needle
  go from found = case CodeUnits.indexOf' (Pattern needle) from haystack of
    Just i | i + size <= CodeUnits.length haystack -> go (i + max 1 size) (Array.snoc found i)
    _ -> found
  whole i = not search.wholeWord || (not (wordy (i - 1)) && not (wordy (i + size)))
  wordy i = case CodeUnits.charAt i line of
    Just c -> classOf c == WordChar
    Nothing -> false

-- | Every place the search finds something.
allMatches :: Search -> Text -> Array { from :: Pos, to :: Pos }
allMatches search text = Array.concat (text <#> \line -> matchesIn search line.text <#> \i -> { from: line.start + Pos i, to: line.start + Pos (i + CodeUnits.length search.pattern) })

-- | The next place the search finds something, going round the end of the document.
findMatch :: Text -> Search -> Direction -> Spot -> Maybe Spot
findMatch text search direction spot = case direction of
  Forward -> Array.find (\s -> after s spot) everywhere <|> Array.head everywhere
  Backward -> Array.find (\s -> after spot s) (Array.reverse everywhere) <|> Array.last everywhere
  where
  everywhere = Array.concat (Array.mapWithIndex (\line l -> matchesIn search l.text <#> \offset -> { line, offset }) text)
  after a b = a.line > b.line || (a.line == b.line && a.offset > b.offset)

-- | What an operator works on: characters from one spot up to (not including) another, or whole
-- | lines.
data Region = Chars Spot Spot | Lines Int Int

derive instance Eq Region

instance Show Region where
  show = case _ of
    Chars a b -> "Chars " <> show a <> " " <> show b
    Lines a b -> "Lines " <> show a <> " " <> show b

data ObjectKind = WordObject Size | Quoted (Array Char) | Bracketed Char Char | Paragraph

derive instance Eq ObjectKind

instance Show ObjectKind where
  show = case _ of
    WordObject Small -> "word"
    WordObject Big -> "WORD"
    Quoted cs -> "quoted " <> CodeUnits.fromCharArray cs
    Bracketed open close -> "bracketed " <> CodeUnits.fromCharArray [ open, close ]
    Paragraph -> "paragraph"

-- | `iw`, `a"`, `i(`, `ap` …: `around` takes the blanks, quotes or brackets around it too.
type TextObject = { around :: Boolean, kind :: ObjectKind }

objectRegion :: Text -> Spot -> TextObject -> Maybe Region
objectRegion text spot object = case object.kind of
  WordObject size -> word size
  Quoted quotes -> quoted quotes
  Bracketed open close -> bracketed open close
  Paragraph -> Just (Lines spot.line (if object.around then emptyAfter spot.line else spot.line))
  where
  chars = CodeUnits.toCharArray (lineAt text spot.line).text
  classAt size i = Array.index chars i <#> \c -> case size, classOf c of
    Big, Blank -> Blank
    Big, _ -> WordChar
    Small, class_ -> class_
  word size = do
    class_ <- classAt size spot.offset
    let runFrom = extend (\i -> i - 1) (\i -> classAt size i # maybe' false (sameRun class_)) spot.offset
    let runTo = extend (_ + 1) (\i -> classAt size i # maybe' false (sameRun class_)) spot.offset
    let blanksAfter = extend (_ + 1) (\i -> classAt size i == Just Blank) runTo
    let blanksBefore = extend (\i -> i - 1) (\i -> classAt size i == Just Blank) runFrom
    pure case object.around, class_ of
      false, _ -> Chars spot { offset = runFrom } spot { offset = runTo + 1 }
      true, Blank -> case classAt size (runTo + 1) of
        Just next -> Chars spot { offset = runFrom } spot { offset = extend (_ + 1) (\i -> classAt size i # maybe' false (sameRun next)) (runTo + 1) + 1 }
        Nothing -> Chars spot { offset = runFrom } spot { offset = runTo + 1 }
      true, _
        | blanksAfter > runTo -> Chars spot { offset = runFrom } spot { offset = blanksAfter + 1 }
        | otherwise -> Chars spot { offset = blanksBefore } spot { offset = runTo + 1 }
  sameRun class_ c = c == class_ && (class_ /= AtomChar)
  -- From `i`, as far as `further` goes while `keeps` holds.
  extend further keeps i = if keeps (further i) then extend further keeps (further i) else i
  quoted quotes = do
    let positions = Array.filter (\i -> maybe' false (\c -> Array.elem c quotes) (Array.index chars i)) (Array.range 0 (Array.length chars - 1))
    let pairs = pairUp positions
    open /\ close <- Array.find (\(o /\ c) -> o <= spot.offset && spot.offset <= c) pairs <|> Array.find (\(o /\ _) -> o > spot.offset) pairs
    pure if object.around then Chars spot { offset = open } spot { offset = close + 1 } else Chars spot { offset = open + 1 } spot { offset = close }
  pairUp positions = case Array.take 2 positions of
    [ o, c ] -> Array.cons (o /\ c) (pairUp (Array.drop 2 positions))
    _ -> []
  bracketed open close = do
    o <- unmatched open close (\i -> i - 1) (if Array.index chars spot.offset == Just close then spot.offset - 1 else spot.offset)
    c <- unmatched close open (_ + 1) (o + 1)
    pure if object.around then Chars spot { offset = o } spot { offset = c + 1 } else Chars spot { offset = o + 1 } spot { offset = c }
  -- The first `wanted` going `further` from `i` that isn't paired with an `other` on the way.
  unmatched wanted other further i = go i 0
    where
    go j depth = case Array.index chars j of
      Nothing -> Nothing
      Just c
        | c == wanted && depth == 0 -> Just j
        | c == wanted -> go (further j) (depth - 1)
        | c == other && j /= i -> go (further j) (depth + 1)
        | otherwise -> go (further j) depth
  emptyAfter line = if line + 1 < lineCount text && lengthOf (lineAt text (line + 1)) == 0 then emptyAfter (line + 1) else line

-- | The word under the cursor, for `*` and `#`.
wordAt :: Text -> Spot -> Maybe String
wordAt text spot = case objectRegion text spot { around: false, kind: WordObject Small } of
  Just (Chars a b) | Just WordChar <- charAt text a <#> classOf -> Just (CodeUnits.slice a.offset b.offset (lineAt text spot.line).text)
  _ -> Nothing

-- | The earlier of the two first.
ordered :: Spot -> Spot -> Spot /\ Spot
ordered a b = if a.line < b.line || (a.line == b.line && a.offset <= b.offset) then a /\ b else b /\ a
