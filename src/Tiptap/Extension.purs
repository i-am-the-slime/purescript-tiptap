-- | What an editor is made of: Tiptap's StarterKit and lists, and marks, atoms and attributes of
-- | your own.
-- |
-- |     extensions =
-- |       [ starterKit { trailingNode: off, underline: off }
-- |       , mark { name: TypeName "note", attributes: [ AttributeName "id" ], tag: TagName "mark", className: ClassName "note", inclusive: Exclusive, excludes: [] }
-- |       , atom { name: TypeName "footnote", placement: InlineAtom, attributes: [ AttributeName "label" ], render: \_ -> element "sup" [] [ text "1" ], plainText: \_ -> "[1]" }
-- |       ]
-- |
-- | Attributes of your marks and atoms survive copy and paste: they go into the HTML as
-- | `data-<name>` JSON and come back from there.
module Tiptap.Extension
  ( Extension
  , Off
  , off
  , StarterKitOptions
  , starterKit
  , LinkOptions
  , link
  , code
  , taskList
  , taskItem
  , Nesting(..)
  , excludingMarks
  , Attribute
  , OnSplit(..)
  , InHtml(..)
  , attributesOn
  , Inclusive(..)
  , MarkSpec
  , mark
  , DressedMarkSpec
  , Dress
  , dressedMark
  , Placement(..)
  , AtomSpec
  , atom
  , Html(..)
  , Element
  , element
  , text
  , blurredSelection
  ) where

import Prelude

import Effect (Effect)
import Data.Newtype (un)
import Data.Tuple.Nested (type (/\), (/\))
import Foreign (Foreign, unsafeToForeign)
import Foreign.Object as Object
import Prim.Row (class Union)
import Tiptap.Types (AttributeName(..), Attributes, ClassName(..), TagName(..), TypeName(..))
import Data.String (joinWith)
import Data.Function.Uncurried (Fn2, runFn2)

foreign import data Extension :: Type

-- | Leaves a part of the StarterKit out.
foreign import data Off :: Type

foreign import off :: Off

-- | Every part of the StarterKit can be left out with `off`.
type StarterKitOptions =
  ( blockquote :: Off
  , bold :: Off
  , bulletList :: Off
  , code :: Off
  , codeBlock :: Off
  , document :: Off
  , dropcursor :: Off
  , gapcursor :: Off
  , hardBreak :: Off
  , heading :: Off
  , horizontalRule :: Off
  , italic :: Off
  , link :: Off
  , listItem :: Off
  , listKeymap :: Off
  , orderedList :: Off
  , paragraph :: Off
  , strike :: Off
  , text :: Off
  , trailingNode :: Off
  , underline :: Off
  , undoRedo :: Off
  )

-- | Paragraphs, headings, lists, quotes, code, the common marks, undo and redo.
starterKit :: forall given rest. Union given rest StarterKitOptions => { | given } -> Extension
starterKit = starterKitImpl

foreign import starterKitImpl :: forall given. { | given } -> Extension

type LinkOptions =
  ( openOnClick :: Boolean
  , autolink :: Boolean
  , linkOnPaste :: Boolean
  )

-- | Links, as a mark with `href` and `title`. Leave the StarterKit's `link` off to use this one.
link :: forall given rest. Union given rest LinkOptions => { | given } -> Extension
link = linkImpl

foreign import linkImpl :: forall given. { | given } -> Extension

-- | Inline code. Leave the StarterKit's `code` off to use this one, e.g. with `excludingMarks`.
foreign import code :: Extension

-- | Lists of things to do, with `taskItem`s in them.
foreign import taskList :: Extension

-- | Whether a task item can hold a list of its own.
data Nesting = Nested | Flat

-- | An item of a `taskList`, with a `checked` attribute.
taskItem :: Nesting -> Extension
taskItem nesting = taskItemImpl case nesting of
  Nested -> true
  Flat -> false

foreign import taskItemImpl :: Boolean -> Extension

-- | The mark, with the marks it can't share text with: `[]` lets it share text with any.
excludingMarks :: Array TypeName -> Extension -> Extension
excludingMarks marks extension = runFn2 excludingMarksImpl (joinWith " " (marks <#> un TypeName)) extension

foreign import excludingMarksImpl :: Fn2 String Extension Extension

-- | Whether the part after an Enter keeps the attribute too, or starts without it.
data OnSplit = KeptOnSplit | DroppedOnSplit

-- | Whether the attribute goes into the HTML (and so into copy and paste), or stays in the
-- | document only.
data InHtml = WrittenToHtml | LeftOutOfHtml

type Attribute = { name :: AttributeName, onSplit :: OnSplit, inHtml :: InHtml }

-- | Attributes for node types that exist already, like the StarterKit's paragraphs.
attributesOn :: Array TypeName -> Array Attribute -> Extension
attributesOn types attributes = runFn2 attributesOnImpl (types <#> un TypeName) (attributes <#> plain)
  where
  plain attribute =
    { name: un AttributeName attribute.name
    , keepOnSplit: case attribute.onSplit of
        KeptOnSplit -> true
        DroppedOnSplit -> false
    , rendered: case attribute.inHtml of
        WrittenToHtml -> true
        LeftOutOfHtml -> false
    }

foreign import attributesOnImpl :: Fn2 (Array String) (Array { name :: String, keepOnSplit :: Boolean, rendered :: Boolean }) Extension

-- | Whether text typed right at the end of a mark gets the mark too.
data Inclusive = Inclusive | Exclusive

-- | A mark of your own, shown as `<tag class="className" data-mark="name">`.
type MarkSpec =
  { name :: TypeName
  , attributes :: Array AttributeName
  , tag :: TagName
  , className :: ClassName
  , inclusive :: Inclusive
  -- | The marks it can't share text with; `[]` for none.
  , excludes :: Array TypeName
  }

mark :: MarkSpec -> Extension
mark spec = markImpl
  { name: un TypeName spec.name
  , attributes: spec.attributes <#> un AttributeName
  , tag: un TagName spec.tag
  , className: un ClassName spec.className
  , inclusive: case spec.inclusive of
      Inclusive -> true
      Exclusive -> false
  , excludes: joinWith " " (spec.excludes <#> un TypeName)
  }

foreign import markImpl :: { name :: String, attributes :: Array String, tag :: String, className :: String, inclusive :: Boolean, excludes :: String } -> Extension

-- | A mark in a wrapper the page dresses: `<wrapper data-mark="name" class="…"><tag class="className">…</tag></wrapper>`.
-- | `dress` gives each wrapper its classes and attributes, from the mark's attributes and how
-- | things stand outside the document right now; `redressMarks` asks again for every wrapper on
-- | screen once that changed. Whatever the page puts on a wrapper, the editor leaves alone.
-- |
-- |     dressedMark { name: TypeName "note", attributes: [ AttributeName "id" ], wrapper: TagName "span", tag: TagName "mark", className: ClassName "note-text", inclusive: Exclusive, excludes: [], dress: \_ -> pure { classes: ClassName "note answered", attributes: [] } }
type DressedMarkSpec =
  { name :: TypeName
  , attributes :: Array AttributeName
  , wrapper :: TagName
  , tag :: TagName
  , className :: ClassName
  , inclusive :: Inclusive
  , excludes :: Array TypeName
  , dress :: Attributes -> Effect Dress
  }

-- | A wrapper's classes, and attributes of its own (beside `data-mark` and the mark's).
type Dress = { classes :: ClassName, attributes :: Array (AttributeName /\ String) }

dressedMark :: DressedMarkSpec -> Extension
dressedMark spec = dressedMarkImpl
  { name: un TypeName spec.name
  , attributes: spec.attributes <#> un AttributeName
  , wrapper: un TagName spec.wrapper
  , tag: un TagName spec.tag
  , className: un ClassName spec.className
  , inclusive: case spec.inclusive of
      Inclusive -> true
      Exclusive -> false
  , excludes: joinWith " " (spec.excludes <#> un TypeName)
  , dress: spec.dress >>> map plain
  }
  where
  plain dress = { className: un ClassName dress.classes, attributes: dress.attributes <#> \(AttributeName name /\ value) -> { name, value } }

foreign import dressedMarkImpl :: { name :: String, attributes :: Array String, wrapper :: String, tag :: String, className :: String, inclusive :: Boolean, excludes :: String, dress :: Attributes -> Effect { className :: String, attributes :: Array { name :: String, value :: String } } } -> Extension

-- | Whether an atom sits in the text, or between blocks.
data Placement = InlineAtom | BlockAtom

-- | A node that is one piece: it can be selected, dragged, deleted, copied, but not edited
-- | inside. `render` draws it from its attributes; `plainText` is what copying it as text gives.
type AtomSpec =
  { name :: TypeName
  , placement :: Placement
  , attributes :: Array AttributeName
  , render :: Attributes -> Element
  , plainText :: Attributes -> String
  }

atom :: AtomSpec -> Extension
atom spec = atomImpl
  { name: un TypeName spec.name
  , inline: case spec.placement of
      InlineAtom -> true
      BlockAtom -> false
  , attributes: spec.attributes <#> un AttributeName
  , render: spec.render >>> outputSpec
  , plainText: spec.plainText
  }

foreign import atomImpl :: { name :: String, inline :: Boolean, attributes :: Array String, render :: Attributes -> Foreign, plainText :: Attributes -> String } -> Extension

-- | What an atom looks like in the editor.
data Html = HtmlElement Element | HtmlText String

type Element = { tag :: TagName, attributes :: Array (AttributeName /\ String), children :: Array Html }

element :: String -> Array (String /\ String) -> Array Html -> Element
element tag attributes children = { tag: TagName tag, attributes: attributes <#> \(name /\ value) -> AttributeName name /\ value, children }

text :: String -> Html
text = HtmlText

-- | ProseMirror's `["tag", { attributes }, ...children]`.
outputSpec :: Element -> Foreign
outputSpec { tag, attributes, children } = unsafeToForeign ([ unsafeToForeign (un TagName tag), attributeObject ] <> (children <#> child))
  where
  attributeObject = unsafeToForeign (Object.fromFoldable (attributes <#> \(AttributeName name /\ value) -> name /\ value))
  child = case _ of
    HtmlElement inner -> outputSpec inner
    HtmlText string -> unsafeToForeign string

-- | Keeps the selection visible while the editor doesn't have the focus, say while a note on it
-- | is written in a field next to the editor: the selected text gets the class.
blurredSelection :: ClassName -> Extension
blurredSelection (ClassName name) = blurredSelectionImpl name

foreign import blurredSelectionImpl :: String -> Extension
