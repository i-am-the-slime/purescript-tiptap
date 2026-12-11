-- | What vim needs from ProseMirror, and no more: the document as lines, the selection,
-- | transactions that delete, replace and select, history, and where things are on the screen.
-- | Every decision is made in PureScript; this only carries it out.
module Tiptap.Vim.ProseMirror
  ( View
  , State
  , Transaction
  , Doc
  , Slice
  , Marks
  , KeyEvent
  , RawLine
  , Selection
  , Box
  , PressedKey
  , Decoration
  , Spec
  , vimExtension
  , editorView
  , viewState
  , vimOf
  , transaction
  , dispatch
  , setVim
  , hasVim
  , docChanged
  , stateDoc
  , docOf
  , rawLines
  , selection
  , setTextSelection
  , setNodeSelection
  , delete
  , deleteBlocks
  , slice
  , sliceText
  , replace
  , insertText
  , insertParagraph
  , docSize
  , marksAt
  , setStoredMarks
  , closeHistory
  , scrollIntoView
  , press
  , typeText
  , undo
  , redo
  , nestListItem
  , coordsAt
  , Side(..)
  , posAt
  , keyOf
  , CharKind(..)
  , charKind
  , editorBox
  , focusView
  ) where

import Prelude

import Data.Function.Uncurried (Fn2, Fn3, runFn2, runFn3)
import Data.Maybe (Maybe)
import Data.Nullable (Nullable, toMaybe)
import Effect (Effect)
import Effect.Uncurried (EffectFn1, EffectFn2, EffectFn3, EffectFn4, runEffectFn1, runEffectFn2, runEffectFn3, runEffectFn4)
import Tiptap (Editor)
import Tiptap.Extension (Extension)
import Tiptap.Vim.Text (Pos)

foreign import data View :: Type
foreign import data State :: Type
foreign import data Transaction :: Type
foreign import data Doc :: Type
-- | A piece of the document with its marks, as cut, yanked or typed.
foreign import data Slice :: Type
foreign import data Marks :: Type
foreign import data KeyEvent :: Type

-- | A textblock or block atom as ProseMirror has it: where its content starts, its inline content
-- | as text (U+FFFC for each atom), its own range, and the nodes around it, innermost first.
type RawLine =
  { start :: Pos
  , text :: String
  , atom :: Boolean
  , own :: { from :: Pos, to :: Pos }
  , enclosing :: Array { from :: Pos, to :: Pos, children :: Int }
  }

type Selection = { anchor :: Pos, head :: Pos, from :: Pos, to :: Pos, empty :: Boolean, node :: Boolean }

type Box = { left :: Number, right :: Number, top :: Number, bottom :: Number }

type PressedKey = { key :: String, ctrl :: Boolean, meta :: Boolean, alt :: Boolean }

-- | Something drawn over the document: `kind` is `"inline"`, `"node"` or `"widget"`, or
-- | `"highlight"`: the CSS highlight `className` (`::highlight(name)`), painted over the text without
-- | touching it, so nothing around it is shaped or laid out anew (an inline decoration where the
-- | browser has no CSS highlights).
type Decoration = { kind :: String, from :: Pos, to :: Pos, className :: String }

-- | How the vim plugin behaves, all decided by vim's state `v`.
type Spec v =
  { initial :: v
  , mapped :: Fn2 v (Pos -> Pos) v
  , keyDown :: EffectFn2 View KeyEvent Boolean
  , blocksTyping :: EffectFn1 State Boolean
  , adjusted :: EffectFn2 (Array Transaction) State (Nullable Transaction)
  , paint :: EffectFn1 State (Array Decoration)
  , attributes :: EffectFn1 State { class :: String, style :: String }
  , changed :: EffectFn1 State Unit
  }

vimExtension :: forall v. Spec v -> Extension
vimExtension = vimExtensionImpl

foreign import vimExtensionImpl :: forall v. Spec v -> Extension

editorView :: Editor -> Effect View
editorView = runEffectFn1 editorViewImpl

foreign import editorViewImpl :: EffectFn1 Editor View

viewState :: View -> Effect State
viewState = runEffectFn1 viewStateImpl

foreign import viewStateImpl :: EffectFn1 View State

-- | Vim's state in this editor state; only ever the `v` the extension was made with.
vimOf :: forall v. State -> v
vimOf = vimOfImpl

foreign import vimOfImpl :: forall v. State -> v

transaction :: State -> Effect Transaction
transaction = runEffectFn1 transactionImpl

foreign import transactionImpl :: EffectFn1 State Transaction

dispatch :: View -> Transaction -> Effect Unit
dispatch = runEffectFn2 dispatchImpl

foreign import dispatchImpl :: EffectFn2 View Transaction Unit

setVim :: forall v. Transaction -> v -> Effect Unit
setVim = runEffectFn2 setVimImpl

foreign import setVimImpl :: forall v. EffectFn2 Transaction v Unit

hasVim :: Transaction -> Boolean
hasVim = hasVimImpl

foreign import hasVimImpl :: Transaction -> Boolean

docChanged :: Transaction -> Boolean
docChanged = docChangedImpl

foreign import docChangedImpl :: Transaction -> Boolean

stateDoc :: State -> Doc
stateDoc = stateDocImpl

foreign import stateDocImpl :: State -> Doc

-- | The document as the transaction has made it so far.
docOf :: Transaction -> Effect Doc
docOf = runEffectFn1 docOfImpl

foreign import docOfImpl :: EffectFn1 Transaction Doc

rawLines :: Doc -> Array RawLine
rawLines = linesImpl

foreign import linesImpl :: Doc -> Array RawLine

selection :: State -> Selection
selection = selectionImpl

foreign import selectionImpl :: State -> Selection

setTextSelection :: Transaction -> Pos -> Pos -> Effect Unit
setTextSelection = runEffectFn3 setTextSelectionImpl

foreign import setTextSelectionImpl :: EffectFn3 Transaction Pos Pos Unit

setNodeSelection :: Transaction -> Pos -> Effect Unit
setNodeSelection = runEffectFn2 setNodeSelectionImpl

foreign import setNodeSelectionImpl :: EffectFn2 Transaction Pos Unit

delete :: Transaction -> Pos -> Pos -> Effect Unit
delete = runEffectFn3 deleteImpl

foreign import deleteImpl :: EffectFn3 Transaction Pos Pos Unit

-- | Deletes whole blocks, with the nodes around them that would be left empty.
deleteBlocks :: Transaction -> Pos -> Pos -> Effect Unit
deleteBlocks = runEffectFn3 deleteBlocksImpl

foreign import deleteBlocksImpl :: EffectFn3 Transaction Pos Pos Unit

slice :: Doc -> Pos -> Pos -> Slice
slice = runFn3 sliceImpl

foreign import sliceImpl :: Fn3 Doc Pos Pos Slice

sliceText :: Slice -> String
sliceText = sliceTextImpl

foreign import sliceTextImpl :: Slice -> String

-- | Puts the slice in place of the range; where what was put in ends.
replace :: Transaction -> Pos -> Pos -> Slice -> Effect Pos
replace = runEffectFn4 replaceImpl

foreign import replaceImpl :: EffectFn4 Transaction Pos Pos Slice Pos

-- | Text in place of the range, with the marks of the text it replaces.
insertText :: Transaction -> String -> Pos -> Pos -> Effect Unit
insertText tr text from to = runEffectFn4 insertTextImpl tr text from to

foreign import insertTextImpl :: EffectFn4 Transaction String Pos Pos Unit

-- | An empty paragraph (the document's default block) at a position between blocks.
insertParagraph :: Transaction -> Pos -> Effect Unit
insertParagraph = runEffectFn2 insertParagraphImpl

foreign import insertParagraphImpl :: EffectFn2 Transaction Pos Unit

docSize :: Doc -> Int
docSize = docSizeImpl

foreign import docSizeImpl :: Doc -> Int

-- | The marks of the character after the position.
marksAt :: Doc -> Pos -> Marks
marksAt = runFn2 marksAtImpl

foreign import marksAtImpl :: Fn2 Doc Pos Marks

setStoredMarks :: Transaction -> Marks -> Effect Unit
setStoredMarks = runEffectFn2 setStoredMarksImpl

foreign import setStoredMarksImpl :: EffectFn2 Transaction Marks Unit

-- | The next change starts a new undo step.
closeHistory :: Transaction -> Effect Unit
closeHistory = runEffectFn1 closeHistoryImpl

foreign import closeHistoryImpl :: EffectFn1 Transaction Unit

scrollIntoView :: Transaction -> Effect Unit
scrollIntoView = runEffectFn1 scrollIntoViewImpl

foreign import scrollIntoViewImpl :: EffectFn1 Transaction Unit

-- | A key pressed as if on the keyboard, through every plugin's key handling; whether one took it.
press :: View -> PressedKey -> Effect Boolean
press = runEffectFn2 pressImpl

foreign import pressImpl :: EffectFn2 View PressedKey Boolean

-- | Text typed as if on the keyboard.
typeText :: View -> String -> Effect Unit
typeText = runEffectFn2 typeTextImpl

foreign import typeTextImpl :: EffectFn2 View String Unit

undo :: View -> Effect Boolean
undo = runEffectFn1 undoImpl

foreign import undoImpl :: EffectFn1 View Boolean

redo :: View -> Effect Boolean
redo = runEffectFn1 redoImpl

foreign import redoImpl :: EffectFn1 View Boolean

-- | The list item with the selection one level deeper (`true`) or out; whether there was one.
nestListItem :: View -> Boolean -> Effect Boolean
nestListItem = runEffectFn2 nestListItemImpl

foreign import nestListItemImpl :: EffectFn2 View Boolean Boolean

-- | Which character a position's box is taken from: the one before it or the one after.
data Side = Before | After

-- | Where the position is in the window; all zeros where nothing is laid out.
coordsAt :: View -> Pos -> Side -> Effect Box
coordsAt view pos side = runEffectFn3 coordsAtImpl view pos case side of
  Before -> -1
  After -> 1

foreign import coordsAtImpl :: EffectFn3 View Pos Int Box

posAt :: View -> { left :: Number, top :: Number } -> Effect (Maybe Pos)
posAt view coords = runEffectFn2 posAtImpl view coords <#> toMaybe

foreign import posAtImpl :: EffectFn2 View { left :: Number, top :: Number } (Nullable Pos)

keyOf :: KeyEvent -> { key :: String, ctrl :: Boolean, meta :: Boolean, alt :: Boolean, composing :: Boolean }
keyOf = keyOfImpl

foreign import keyOfImpl :: KeyEvent -> { key :: String, ctrl :: Boolean, meta :: Boolean, alt :: Boolean, composing :: Boolean }

data CharKind = TextChar | InlineAtom | BlockAtom | NoChar

derive instance Eq CharKind

charKind :: Doc -> Pos -> CharKind
charKind doc pos = case runFn2 charKindImpl doc pos of
  "text" -> TextChar
  "inline" -> InlineAtom
  "block" -> BlockAtom
  _ -> NoChar

foreign import charKindImpl :: Fn2 Doc Pos String

-- | Where the editor is in the window.
editorBox :: View -> Effect Box
editorBox = runEffectFn1 editorBoxImpl

foreign import editorBoxImpl :: EffectFn1 View Box

focusView :: View -> Effect Unit
focusView = runEffectFn1 focusViewImpl

foreign import focusViewImpl :: EffectFn1 View Unit
