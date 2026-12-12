module Test.Main where

import Prelude

import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Class (liftEffect)
import Foreign (unsafeToForeign)
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual)
import Test.Spec.Reporter (consoleReporter)
import Test.Spec.Runner.Node (runSpecAndExitProcess)
import Effect.Ref as Ref
import Effect.Uncurried (EffectFn1, runEffectFn1)
import Tiptap (AttributeName(..), ClassName(..), Content(..), Editor, TagName(..), TypeName(..), createEditor, getJSON, redressMarks, replaceBeforeCursor, replaceContentKeepingSelection, setContent, textBeforeCursor, undo)
import Tiptap.Extension (InHtml(..), Inclusive(..), OnSplit(..), Placement(..), atom, attributesOn, code, dressedMark, element, excludingMarks, mark, off, starterKit, text)
import Test.Vim as Vim
import Yoga.JSON (unsafeStringify)

main :: Effect Unit
main = runSpecAndExitProcess [ consoleReporter ] (spec *> dressedMarks *> Vim.spec)

dressedMarks :: Spec Unit
dressedMarks = describe "A dressed mark" do
  it "is drawn in its wrapper, dressed as the page says" do
    standing <- Ref.new "open" # liftEffect
    editor <- createEditor { extensions: dressed standing, content: noted } # liftEffect
    shown <- shownHtml editor # liftEffect
    shown `shouldEqual` "<p><span data-says=\"&quot;Wer?&quot;\" data-mark=\"note\" class=\"note open\" data-standing=\"open\"><mark class=\"note-text\">Hallo</mark></span></p>"

  it "is dressed again once how its note stands has changed" do
    standing <- Ref.new "open" # liftEffect
    editor <- createEditor { extensions: dressed standing, content: noted } # liftEffect
    Ref.write "answered" standing # liftEffect
    redressMarks (TypeName "note") editor # liftEffect
    shown <- shownHtml editor # liftEffect
    shown `shouldEqual` "<p><span data-says=\"&quot;Wer?&quot;\" data-mark=\"note\" class=\"note answered\" data-standing=\"answered\"><mark class=\"note-text\">Hallo</mark></span></p>"

  it "keeps the document as it was given" do
    standing <- Ref.new "open" # liftEffect
    editor <- createEditor { extensions: dressed standing, content: noted } # liftEffect
    json <- getJSON editor # liftEffect
    unsafeStringify json `shouldEqual` unsafeStringify noted
  where
  dressed standing =
    [ starterKit { trailingNode: off, underline: off }
    , dressedMark
        { name: TypeName "note", attributes: [ AttributeName "says" ], wrapper: TagName "span", tag: TagName "mark", className: ClassName "note-text", inclusive: Exclusive, excludes: []
        , dress: \_ -> Ref.read standing <#> \now -> { classes: ClassName ("note " <> now), attributes: [ AttributeName "data-standing" /\ now ] }
        }
    ]
  noted = Content $ unsafeToForeign
    { type: "doc", content: [ { type: "paragraph", content: [ { type: "text", marks: [ { type: "note", attrs: { says: "Wer?" } } ], text: "Hallo" } ] } ] }

shownHtml :: Editor -> Effect String
shownHtml = runEffectFn1 shownHtmlImpl

foreign import shownHtmlImpl :: EffectFn1 Editor String

spec :: Spec Unit
spec = describe "An editor outside React" do
  it "keeps a document with its own marks, atoms and attributes as it was given" do
    editor <- createEditor { extensions, content: annotated } # liftEffect
    json <- getJSON editor # liftEffect
    unsafeStringify json `shouldEqual` unsafeStringify annotated

  it "lets inline code share its text with other marks" do
    editor <- createEditor { extensions, content: codeInNote } # liftEffect
    json <- getJSON editor # liftEffect
    unsafeStringify json `shouldEqual` unsafeStringify codeInNote

  it "takes back a new document with undo" do
    editor <- createEditor { extensions, content: annotated } # liftEffect
    setContent plain editor # liftEffect
    undo editor # liftEffect
    json <- getJSON editor # liftEffect
    unsafeStringify json `shouldEqual` unsafeStringify annotated

  it "keeps a replaced document out of undo" do
    editor <- createEditor { extensions, content: annotated } # liftEffect
    replaceContentKeepingSelection plain editor # liftEffect
    undo editor # liftEffect
    json <- getJSON editor # liftEffect
    unsafeStringify json `shouldEqual` unsafeStringify plain

  it "replaces only what changed, giving the rest its new attributes" do
    editor <- createEditor { extensions, content: plain } # liftEffect
    replaceContentKeepingSelection moved editor # liftEffect
    json <- getJSON editor # liftEffect
    unsafeStringify json `shouldEqual` unsafeStringify moved

  it "keeps the cursor on its character when someone else writes in its paragraph, before it or after it, or in another one" do
    editor <- createEditor { extensions, content: twoParagraphs "zwei" "Drei vier" } # liftEffect
    replaceBeforeCursor 0 "Eins " editor # liftEffect
    textBeforeCursor editor # liftEffect >>= (_ `shouldEqual` "Eins ")
    replaceContentKeepingSelection (twoParagraphs "Ach, Eins zwei" "Drei vier") editor # liftEffect
    textBeforeCursor editor # liftEffect >>= (_ `shouldEqual` "Ach, Eins ")
    replaceContentKeepingSelection (twoParagraphs "Ach, Eins zwei und drei 🗂" "Drei vier") editor # liftEffect
    textBeforeCursor editor # liftEffect >>= (_ `shouldEqual` "Ach, Eins ")
    replaceContentKeepingSelection (twoParagraphs "Ach, Eins zwei und drei 🗂" "Vorne. Drei vier") editor # liftEffect
    textBeforeCursor editor # liftEffect >>= (_ `shouldEqual` "Ach, Eins ")
    replaceContentKeepingSelection (twoParagraphs "Ach, Eins Eins zwei und drei 🗂" "Vorne. Drei vier") editor # liftEffect
    json <- getJSON editor # liftEffect
    unsafeStringify json `shouldEqual` unsafeStringify (twoParagraphs "Ach, Eins Eins zwei und drei 🗂" "Vorne. Drei vier")
  where
  twoParagraphs first second = Content $ unsafeToForeign
    { type: "doc", content: [ { type: "paragraph", attrs: { from: unsafeToForeign 1 }, content: [ { type: "text", text: first } ] }, { type: "paragraph", attrs: { from: unsafeToForeign 2 }, content: [ { type: "text", text: second } ] } ] }
  extensions =
    [ starterKit { trailingNode: off, underline: off, code: off }
    , code # excludingMarks []
    , attributesOn [ TypeName "paragraph" ] [ { name: AttributeName "from", onSplit: DroppedOnSplit, inHtml: LeftOutOfHtml } ]
    , mark { name: TypeName "note", attributes: [ AttributeName "says" ], tag: TagName "mark", className: ClassName "note", inclusive: Exclusive, excludes: [] }
    , atom
        { name: TypeName "footnote"
        , placement: InlineAtom
        , attributes: [ AttributeName "label" ]
        , render: \_ -> element "sup" [ "class" /\ "footnote" ] [ text "1" ]
        , plainText: \_ -> "[1]"
        }
    ]
  annotated = Content $ unsafeToForeign
    { type: "doc"
    , content:
        [ { type: "paragraph"
          , attrs: { from: 12 }
          , content:
              [ unsafeToForeign { type: "text", marks: [ { type: "note", attrs: { says: "Wer?" } } ], text: "Hallo " }
              , unsafeToForeign { type: "footnote", attrs: { label: "1" } }
              ]
          }
        ]
    }
  codeInNote = Content $ unsafeToForeign
    { type: "doc"
    , content: [ { type: "paragraph", attrs: { from: unsafeToForeign 1 }, content: [ { type: "text", marks: [ unsafeToForeign { type: "code" }, unsafeToForeign { type: "note", attrs: { says: "?" } } ], text: "x" } ] } ]
    }
  moved = Content $ unsafeToForeign
    { type: "doc", content: [ { type: "paragraph", attrs: { from: unsafeToForeign 7 }, content: [ { type: "text", text: "Neu" } ] }, { type: "paragraph", attrs: { from: unsafeToForeign 9 }, content: [ { type: "text", text: "Dazu" } ] } ] }
  plain = Content $ unsafeToForeign
    { type: "doc", content: [ { type: "paragraph", attrs: { from: unsafeToForeign 3 }, content: [ { type: "text", text: "Neu" } ] } ] }
