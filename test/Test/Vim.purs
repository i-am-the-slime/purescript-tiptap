module Test.Vim (spec) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (un)
import Data.String (joinWith)
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import Effect.Ref as Ref
import Foreign (Foreign, unsafeToForeign)
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual)
import Tiptap (AttributeName(..), ClassName(..), Content(..), Editor, TagName(..), TypeName(..), createEditor, getJSON, replaceBeforeCursor, textBeforeCursor)
import Tiptap.Extension (Inclusive(..), Placement(..), atom, element, mark, off, starterKit, text)
import Tiptap.Vim (Mode(..), Status, VisualKind(..), feedKeys, status, vim)
import Tiptap.Vim.Command (Command(..), Entry(..), Ex(..), Key(..), Motion(..), Operator(..), ParseMode(..), Parsed(..), Target(..), keyFromEvent, keys, parse, parseEx)
import Tiptap.Vim.ProseMirror (editorView, selection, viewState)
import Tiptap.Vim.Text (Direction(..), LineKind(..), ObjectKind(..), Pos(..), Region(..), Size(..), Text, nextWordEnd, nextWordStart, objectRegion, prevWordStart)
import Yoga.JSON (read_, unsafeStringify)

spec :: Spec Unit
spec = do
  describe "Vim keys" do
    it "reads counts, registers, operators and motions" do
      parse NormalKeys (keys "2d3w") `shouldEqual` Complete (Operate Nothing Delete (Just 6) (ByMotion (NextWord Small)))
      parse NormalKeys (keys "\"ayy") `shouldEqual` Complete (Operate (Just "a") Yank Nothing WholeLines)
      parse NormalKeys (keys "ciw") `shouldEqual` Complete (Operate Nothing Change Nothing (ByObject { around: false, kind: WordObject Small }))
      parse NormalKeys (keys "da(") `shouldEqual` Complete (Operate Nothing Delete Nothing (ByObject { around: true, kind: Bracketed '(' ')' }))
      parse NormalKeys (keys "dtx") `shouldEqual` Complete (Operate Nothing Delete Nothing (ByMotion (FindChar { char: 'x', direction: Forward, till: true })))
      parse NormalKeys (keys "10l") `shouldEqual` Complete (Move (Just 10) Right)
      parse NormalKeys (keys "0") `shouldEqual` Complete (Move Nothing LineStart)
      parse NormalKeys (keys "gg") `shouldEqual` Complete (Move Nothing FirstLine)
      parse NormalKeys (keys "x") `shouldEqual` Complete (Operate Nothing Delete Nothing (ByMotion Right))
      parse NormalKeys (keys "A") `shouldEqual` Complete (InsertAt Nothing AtLineEnd)
      parse NormalKeys (keys "gcc") `shouldEqual` Complete (Operate Nothing Note Nothing WholeLines)

    it "waits for the rest of a command, and drops what means nothing" do
      parse NormalKeys (keys "d") `shouldEqual` Incomplete
      parse NormalKeys (keys "2") `shouldEqual` Incomplete
      parse NormalKeys (keys "di") `shouldEqual` Incomplete
      parse NormalKeys (keys "\"") `shouldEqual` Incomplete
      parse NormalKeys (keys "dq") `shouldEqual` Invalid
      parse NormalKeys (keys "d<Esc>") `shouldEqual` Invalid

    it "reads visual mode's own keys" do
      parse VisualKeys (keys "iw") `shouldEqual` Complete (SelectObject { around: false, kind: WordObject Small })
      parse VisualKeys (keys "gc") `shouldEqual` Complete (Operate Nothing Note Nothing Selected)
      parse VisualKeys (keys "d") `shouldEqual` Complete (Operate Nothing Delete Nothing Selected)
      parse VisualKeys (keys "o") `shouldEqual` Complete SwapEnds

    it "takes keyboard events, but not ⌘ shortcuts" do
      keyFromEvent { key: "Escape", ctrl: false, meta: false, alt: false, composing: false } `shouldEqual` Just (Key "<Esc>")
      keyFromEvent { key: "r", ctrl: true, meta: false, alt: false, composing: false } `shouldEqual` Just (Key "<C-r>")
      keyFromEvent { key: "b", ctrl: false, meta: true, alt: false, composing: false } `shouldEqual` Nothing
      keyFromEvent { key: "Shift", ctrl: false, meta: false, alt: false, composing: false } `shouldEqual` Nothing
      keyFromEvent { key: "{", ctrl: false, meta: false, alt: true, composing: false } `shouldEqual` Just (Key "{")

    it "reads ex commands" do
      parseEx "w" `shouldEqual` Just Write
      parseEx "s/a/b/g" `shouldEqual` Just (Substitute { everywhere: false, from: "a", to: "b", global: true })
      parseEx "%s/a/b/" `shouldEqual` Just (Substitute { everywhere: true, from: "a", to: "b", global: false })
      parseEx "12" `shouldEqual` Just (GoToLine 12)
      parseEx "quatsch" `shouldEqual` Nothing

  describe "Vim's text" do
    it "goes by words across lines, umlauts and all, with atoms as words of their own" do
      nextWordStart Small lines { line: 0, offset: 0 } `shouldEqual` { line: 0, offset: 4 }
      nextWordStart Small lines { line: 0, offset: 4 } `shouldEqual` { line: 0, offset: 9 }
      nextWordStart Small lines { line: 0, offset: 9 } `shouldEqual` { line: 0, offset: 11 }
      nextWordStart Small lines { line: 0, offset: 11 } `shouldEqual` { line: 0, offset: 13 }
      nextWordStart Small lines { line: 0, offset: 13 } `shouldEqual` { line: 1, offset: 0 }
      nextWordStart Small lines { line: 1, offset: 0 } `shouldEqual` { line: 2, offset: 0 }
      nextWordStart Big lines { line: 0, offset: 0 } `shouldEqual` { line: 0, offset: 4 }
      prevWordStart Small lines { line: 2, offset: 0 } `shouldEqual` { line: 1, offset: 0 }
      prevWordStart Small lines { line: 0, offset: 7 } `shouldEqual` { line: 0, offset: 4 }
      nextWordEnd Small lines { line: 0, offset: 0 } `shouldEqual` { line: 0, offset: 2 }
      nextWordEnd Small lines { line: 0, offset: 13 } `shouldEqual` { line: 2, offset: 3 }

    it "finds words, quotes and brackets around the cursor" do
      objectRegion lines { line: 0, offset: 5 } { around: false, kind: WordObject Small } `shouldEqual` Just (Chars { line: 0, offset: 4 } { line: 0, offset: 9 })
      objectRegion lines { line: 0, offset: 5 } { around: true, kind: WordObject Small } `shouldEqual` Just (Chars { line: 0, offset: 3 } { line: 0, offset: 9 })
      objectRegion lines { line: 3, offset: 5 } { around: false, kind: Quoted [ '"', '„', '“' ] } `shouldEqual` Just (Chars { line: 3, offset: 5 } { line: 3, offset: 9 })
      objectRegion lines { line: 3, offset: 12 } { around: true, kind: Bracketed '(' ')' } `shouldEqual` Just (Chars { line: 3, offset: 11 } { line: 3, offset: 20 })
      objectRegion lines { line: 1, offset: 0 } { around: false, kind: Paragraph } `shouldEqual` Just (Lines 1 1)

  describe "Vim in an editor" do
    it "starts in normal mode and types only in insert mode" do
      editor <- editorWith [ paragraph [ plain "Satz" ] ]
      feedKeys "xyz" editor # liftEffect
      modeOf editor >>= shouldEqual Normal
      feedKeys "iNeuer <Esc>" editor # liftEffect
      modeOf editor >>= shouldEqual Normal
      textsOf editor >>= shouldEqual [ "Neuer atz" ]

    it "deletes a word with dw and keeps the bold of what stays" do
      editor <- editorWith [ fatSentence ]
      feedKeys "dw" editor # liftEffect
      jsonOf editor >>= shouldEqual (stringify [ paragraph [ bold "fetter", plain " Satz" ] ])

    it "changes a bold word with ciw, and what is typed is bold" do
      editor <- editorWith [ fatSentence ]
      feedKeys "wlciwdicker<Esc>" editor # liftEffect
      jsonOf editor >>= shouldEqual (stringify [ paragraph [ plain "Ein ", bold "dicker", plain " Satz" ] ])

    it "changes a word inside a note with ciw, and the note stays on it with what it says" do
      editor <- editorWith [ paragraph [ plain "Hallo ", noted "schöne Welt" ] ]
      feedKeys "$ciwErde<Esc>" editor # liftEffect
      jsonOf editor >>= shouldEqual (stringify [ paragraph [ plain "Hallo ", noted "schöne Erde" ] ])

    it "duplicates a paragraph with its marks with yyp" do
      editor <- editorWith [ fatSentence, paragraph [ plain "Zwei" ] ]
      feedKeys "yyp" editor # liftEffect
      jsonOf editor >>= shouldEqual (stringify [ fatSentence, fatSentence, paragraph [ plain "Zwei" ] ])

    it "moves a paragraph down with ddp" do
      editor <- editorWith [ paragraph [ plain "Eins" ], paragraph [ plain "Zwei" ], paragraph [ plain "Drei" ] ]
      feedKeys "ddp" editor # liftEffect
      textsOf editor >>= shouldEqual [ "Zwei", "Eins", "Drei" ]

    it "goes down three lines with 3j" do
      editor <- editorWith (paragraph <<< pure <<< plain <$> [ "a", "b", "c", "d", "e" ])
      feedKeys "3jx" editor # liftEffect
      textsOf editor >>= shouldEqual [ "a", "b", "c", "", "e" ]

    it "repeats cw with what was typed, with ." do
      editor <- editorWith [ paragraph [ plain "eins zwei drei" ] ]
      feedKeys "cwvier<Esc>w." editor # liftEffect
      textsOf editor >>= shouldEqual [ "vier vier drei" ]

    it "undoes a change and its typing in one step, and nothing before it" do
      editor <- editorWith [ paragraph [ plain "eins zwei drei" ] ]
      feedKeys "xcwvier<Esc>" editor # liftEffect
      textsOf editor >>= shouldEqual [ "vier zwei drei" ]
      feedKeys "u" editor # liftEffect
      textsOf editor >>= shouldEqual [ "ins zwei drei" ]
      feedKeys "u" editor # liftEffect
      textsOf editor >>= shouldEqual [ "eins zwei drei" ]
      feedKeys "<C-r>" editor # liftEffect
      textsOf editor >>= shouldEqual [ "ins zwei drei" ]

    it "keeps the cursor on the last character in normal mode" do
      editor <- editorWith [ paragraph [ plain "abc" ] ]
      feedKeys "$" editor # liftEffect
      headOf editor >>= shouldEqual (Pos 3)
      feedKeys "A!<Esc>" editor # liftEffect
      headOf editor >>= shouldEqual (Pos 4)
      textsOf editor >>= shouldEqual [ "abc!" ]

    it "treats an atom in the text as one character" do
      editor <- editorWith [ paragraph [ plain "ab", footnote, plain "cd" ] ]
      feedKeys "llx" editor # liftEffect
      textsOf editor >>= shouldEqual [ "abcd" ]
      jsonOf editor >>= shouldEqual (stringify [ paragraph [ plain "abcd" ] ])

    it "opens lines, joins them, replaces and toggles characters" do
      editor <- editorWith [ paragraph [ plain "eins" ], paragraph [ plain "  zwei" ] ]
      feedKeys "Jrx~" editor # liftEffect
      textsOf editor >>= shouldEqual [ "einsXzwei" ]
      feedKeys "oneu<Esc>" editor # liftEffect
      textsOf editor >>= shouldEqual [ "einsXzwei", "neu" ]
      feedKeys "Oalt<Esc>" editor # liftEffect
      textsOf editor >>= shouldEqual [ "einsXzwei", "alt", "neu" ]

    it "finds with f and t, and repeats with ;" do
      editor <- editorWith [ paragraph [ plain "a-b-c-d" ] ]
      feedKeys "f-;D" editor # liftEffect
      textsOf editor >>= shouldEqual [ "a-b" ]
      feedKeys "0dt-" editor # liftEffect
      textsOf editor >>= shouldEqual [ "-b" ]

    it "selects in visual mode and deletes, yanks into named registers, puts whole lines" do
      editor <- editorWith [ paragraph [ plain "eins zwei" ], paragraph [ plain "drei" ] ]
      feedKeys "vex" editor # liftEffect
      textsOf editor >>= shouldEqual [ " zwei", "drei" ]
      feedKeys "j\"ayyk\"aP" editor # liftEffect
      textsOf editor >>= shouldEqual [ "drei", " zwei", "drei" ]
      feedKeys "Vjd" editor # liftEffect
      textsOf editor >>= shouldEqual [ "drei" ]

    it "searches with / and n, and * finds the word under the cursor" do
      editor <- editorWith [ paragraph [ plain "Satz eins" ], paragraph [ plain "Satzung" ], paragraph [ plain "noch ein Satz" ] ]
      feedKeys "*x" editor # liftEffect
      textsOf editor >>= shouldEqual [ "Satz eins", "Satzung", "noch ein atz" ]
      feedKeys "/satz<CR>nx" editor # liftEffect
      textsOf editor >>= shouldEqual [ "Satz eins", "atzung", "noch ein atz" ]

    it "writes on :w, substitutes on :s, and says what it doesn't know" do
      written <- Ref.new 0 # liftEffect
      editor <- editorHooked { write: Ref.modify_ (_ + 1) written, note: pure unit } [ paragraph [ plain "a b a" ] ] # liftEffect
      feedKeys ":w<CR>" editor # liftEffect
      Ref.read written # liftEffect >>= shouldEqual 1
      feedKeys ":s/a/x/g<CR>" editor # liftEffect
      textsOf editor >>= shouldEqual [ "x b x" ]
      feedKeys ":quatsch<CR>" editor # liftEffect
      statusOf editor >>= \s -> s.message `shouldEqual` Just "Not an editor command: quatsch"

    it "selects with gc and calls for a note on it" do
      noted' <- Ref.new 0 # liftEffect
      editor <- editorHooked { write: pure unit, note: Ref.modify_ (_ + 1) noted' } [ fatSentence ] # liftEffect
      feedKeys "wgciw" editor # liftEffect
      Ref.read noted' # liftEffect >>= shouldEqual 1
      modeOf editor >>= shouldEqual (Visual Charwise)
      view <- editorView editor # liftEffect
      state <- viewState view # liftEffect
      let chosen = selection state
      [ chosen.from, chosen.to ] `shouldEqual` [ Pos 5, Pos 11 ]

    it "puts yanked characters with their marks after the cursor" do
      editor <- editorWith [ fatSentence ]
      feedKeys "wyiw$p" editor # liftEffect
      jsonOf editor >>= shouldEqual (stringify [ paragraph [ plain "Ein ", bold "fetter", plain " Satz", bold "fetter" ] ])

    it "repeats x and dd with ., and multiplies counts" do
      editor <- editorWith [ paragraph [ plain "abcdef" ] ]
      feedKeys "2x." editor # liftEffect
      textsOf editor >>= shouldEqual [ "ef" ]
      lined <- editorWith (paragraph <<< pure <<< plain <$> [ "a", "b", "c", "d", "e", "f", "g" ])
      feedKeys "dd.2d2d" lined # liftEffect
      textsOf lined >>= shouldEqual [ "g" ]

    it "changes case with gU and with ~ in visual mode" do
      editor <- editorWith [ paragraph [ plain "eins zwei" ] ]
      feedKeys "gUiwwve~" editor # liftEffect
      textsOf editor >>= shouldEqual [ "EINS ZWEI" ]

    it "deletes around words, in quotes and brackets" do
      editor <- editorWith [ paragraph [ plain "sag „hallo“ (und tschüss) jetzt" ] ]
      feedKeys "fhdi\"fuda(daw" editor # liftEffect
      textsOf editor >>= shouldEqual [ "sag „“" ]

    it "jumps to the matching bracket with %" do
      editor <- editorWith [ paragraph [ plain "a (b [c] d) e" ] ]
      feedKeys "%x" editor # liftEffect
      textsOf editor >>= shouldEqual [ "a (b [c] d e" ]

    it "replaces the selection with what was yanked, with p in visual mode" do
      editor <- editorWith [ paragraph [ plain "eins zwei" ] ]
      feedKeys "yiwwviwp" editor # liftEffect
      textsOf editor >>= shouldEqual [ "eins eins" ]

    it "goes onto an atom between blocks and deletes it with dd" do
      editor <- editorWith [ paragraph [ plain "a" ], film, paragraph [ plain "b" ] ]
      feedKeys "jdd" editor # liftEffect
      textsOf editor >>= shouldEqual [ "a", "b" ]
      feedKeys "u" editor # liftEffect
      jsonOf editor >>= shouldEqual (stringify [ paragraph [ plain "a" ], film, paragraph [ plain "b" ] ])

    it "joins three lines with 3J" do
      editor <- editorWith (paragraph <<< pure <<< plain <$> [ "a", "  b", "c" ])
      feedKeys "3J" editor # liftEffect
      textsOf editor >>= shouldEqual [ "a b c" ]

    it "nests a list item with >> and takes it out with <<, and o makes a new item" do
      editor <- editorWith [ list [ "eins", "zwei" ] ]
      feedKeys "j>>" editor # liftEffect
      jsonOf editor >>= shouldEqual (stringify [ unsafeToForeign { type: "bulletList", content: [ unsafeToForeign { type: "listItem", content: [ paragraph [ plain "eins" ], list [ "zwei" ] ] } ] } ])
      feedKeys "<<" editor # liftEffect
      jsonOf editor >>= shouldEqual (stringify [ list [ "eins", "zwei" ] ])
      feedKeys "odrei<Esc>" editor # liftEffect
      jsonOf editor >>= shouldEqual (stringify [ list [ "eins", "zwei", "drei" ] ])

  describe "Completing what is typed" do
    it "reads the line up to the cursor, an atom as one U+FFFC, and replaces its end with the completion" do
      editor <- editorWith [ paragraph [ plain "Erste" ], paragraph [ plain "Über ", footnote, plain " siehe [[Zwe" ] ]
      feedKeys "jA" editor # liftEffect
      textBeforeCursor editor # liftEffect >>= shouldEqual "Über \xFFFC siehe [[Zwe"
      replaceBeforeCursor 5 "[[Zweite Notiz]]" editor # liftEffect
      textsOf editor >>= shouldEqual [ "Erste", "Über [1] siehe [[Zweite Notiz]]" ]
      textBeforeCursor editor # liftEffect >>= shouldEqual "Über \xFFFC siehe [[Zweite Notiz]]"
      feedKeys "!" editor # liftEffect
      textsOf editor >>= shouldEqual [ "Erste", "Über [1] siehe [[Zweite Notiz]]!" ]

    it "never replaces past the start of the line" do
      editor <- editorWith [ paragraph [ plain "Erste" ], paragraph [ plain "ab" ] ]
      feedKeys "jA" editor # liftEffect
      replaceBeforeCursor 10 "xy" editor # liftEffect
      textsOf editor >>= shouldEqual [ "Erste", "xy" ]
  where
  lines :: Text
  lines =
    [ line 1 "Ein fröhl. \xFFFC x"
    , line 20 ""
    , line 22 "Neue Zeile"
    , line 40 "Was „hier“ (auch da) steht"
    ]
  line start content = { start: Pos start, text: content, kind: TextLine, whole: { from: Pos (start - 1), to: Pos (start + 1) } }
  fatSentence = paragraph [ plain "Ein ", bold "fetter", plain " Satz" ]

modeOf :: Editor -> Aff Mode
modeOf editor = statusOf editor <#> _.mode

statusOf :: Editor -> Aff Status
statusOf editor = status editor # liftEffect

headOf :: Editor -> Aff Pos
headOf editor = liftEffect do
  view <- editorView editor
  state <- viewState view
  pure (selection state).head

editorWith :: Array Foreign -> Aff Editor
editorWith blocks = editorHooked { write: pure unit, note: pure unit } blocks # liftEffect

editorHooked :: { write :: Effect Unit, note :: Effect Unit } -> Array Foreign -> Effect Editor
editorHooked hooks blocks = createEditor
  { extensions:
      [ starterKit { undoRedo: off, trailingNode: off }
      , vim { write: hooks.write, note: hooks.note, status: \_ -> pure unit }
      , mark { name: TypeName "anm", attributes: [ AttributeName "says" ], tag: TagName "mark", className: ClassName "note", inclusive: Exclusive, excludes: [] }
      , atom { name: TypeName "footnote", placement: InlineAtom, attributes: [ AttributeName "label" ], render: \_ -> element "sup" [ "class" /\ "footnote" ] [ text "1" ], plainText: \_ -> "[1]" }
      , atom { name: TypeName "film", placement: BlockAtom, attributes: [ AttributeName "name" ], render: \_ -> element "div" [] [ text "Film" ], plainText: \_ -> "" }
      ]
  , content: Content (unsafeToForeign { type: "doc", content: blocks })
  }

jsonOf :: Editor -> Aff String
jsonOf editor = getJSON editor # liftEffect <#> un Content >>> unsafeStringify

stringify :: Array Foreign -> String
stringify blocks = unsafeStringify { type: "doc", content: blocks }

-- | The text of each block, with each atom as `[1]`.
textsOf :: Editor -> Aff (Array String)
textsOf editor = do
  json <- getJSON editor # liftEffect
  let blocks = (read_ (un Content json) :: Maybe { content :: Array { content :: Maybe (Array { text :: Maybe String }) } }) <#> _.content # fromMaybe []
  pure (blocks <#> \block -> joinWith "" (fromMaybe [] block.content <#> \inline -> fromMaybe "[1]" inline.text))

paragraph :: Array Foreign -> Foreign
paragraph content = if Array.null content then unsafeToForeign { type: "paragraph" } else unsafeToForeign { type: "paragraph", content }

plain :: String -> Foreign
plain s = unsafeToForeign { type: "text", text: s }

bold :: String -> Foreign
bold s = unsafeToForeign { type: "text", marks: [ { type: "bold" } ], text: s }

noted :: String -> Foreign
noted s = unsafeToForeign { type: "text", marks: [ { type: "anm", attrs: { says: "Wer?" } } ], text: s }

film :: Foreign
film = unsafeToForeign { type: "film", attrs: { name: "f" } }

list :: Array String -> Foreign
list items = unsafeToForeign { type: "bulletList", content: items <#> \item -> unsafeToForeign { type: "listItem", content: [ paragraph [ plain item ] ] } }

footnote :: Foreign
footnote = unsafeToForeign { type: "footnote", attrs: { label: "1" } }
