-- | A Tiptap editor in a React component: `useEditor` makes it, `editorContent` shows it, and
-- | its document comes and goes as ProseMirror JSON.
-- |
-- |     editor <- useEditor { extensions: [ starterKit {} ], content, onUpdate: \e -> getJSON e >>= save }
-- |     pure (foldMap editorContent editor)
module Tiptap
  ( Editor
  , UseEditor
  , EditorOptions
  , useEditor
  , createEditor
  , editorContent
  , getJSON
  , setContent
  , replaceContentKeepingSelection
  , undo
  , redo
  , focus
  , toggleMark
  , markSelection
  , selectedText
  , Box
  , selectionBox
  , bubbleMenu
  , destroy
  , module Tiptap.Types
  ) where

import Prelude

import Data.Maybe (Maybe)
import Data.Nullable (Nullable, toMaybe)
import Effect (Effect)
import Effect.Uncurried (EffectFn1, EffectFn2, EffectFn3, mkEffectFn1, runEffectFn1, runEffectFn2, runEffectFn3)
import Data.Newtype (un)
import Prim.Row (class Union)
import React.Basic (JSX, ReactComponent, element)
import React.Basic.Hooks (Hook, unsafeHook)
import Tiptap.Extension (Extension)
import Tiptap.Types (AttributeName(..), Attributes(..), ClassName(..), Content(..), TagName(..), TypeName(..))

foreign import data Editor :: Type

foreign import data UseEditor :: Type -> Type

type EditorOptions =
  ( extensions :: Array Extension
  , content :: Content
  -- | The classes of the editable element, `.ProseMirror`.
  , className :: ClassName
  , onCreate :: Editor -> Effect Unit
  -- | The document changed.
  , onUpdate :: Editor -> Effect Unit
  , onSelectionUpdate :: Editor -> Effect Unit
  , onFocus :: Editor -> Effect Unit
  , onBlur :: Editor -> Effect Unit
  )

-- | An editor that lives as long as the component. The callbacks may change from render to
-- | render; the editor always calls the latest.
useEditor :: forall given rest. Union given rest EditorOptions => { | given } -> Hook UseEditor (Maybe Editor)
useEditor options = unsafeHook (runEffectFn2 useEditorImpl mkEffectFn1 options <#> toMaybe)

foreign import useEditorImpl :: forall given. EffectFn2 ((Editor -> Effect Unit) -> EffectFn1 Editor Unit) { | given } (Nullable Editor)

-- | An editor outside React, without a view: for tests, or for working on documents.
createEditor :: forall given rest. Union given rest EditorOptions => { | given } -> Effect Editor
createEditor options = runEffectFn2 createEditorImpl mkEffectFn1 options

foreign import createEditorImpl :: forall given. EffectFn2 ((Editor -> Effect Unit) -> EffectFn1 Editor Unit) { | given } Editor

-- | Where the editor's text is on the page.
editorContent :: Editor -> JSX
editorContent editor = element editorContentImpl { editor }

foreign import editorContentImpl :: ReactComponent { editor :: Editor }

getJSON :: Editor -> Effect Content
getJSON = runEffectFn1 getJSONImpl

foreign import getJSONImpl :: EffectFn1 Editor Content

-- | Replaces the document, without calling `onUpdate`.
setContent :: Content -> Editor -> Effect Unit
setContent = runEffectFn2 setContentImpl

foreign import setContentImpl :: EffectFn2 Content Editor Unit

-- | Replaces the document like `setContent`, but only the top-level blocks whose content changed:
-- | the others stay (taking new attributes), and so does the selection in them. Undo doesn't
-- | take the replacement back, and `onUpdate` isn't called.
replaceContentKeepingSelection :: Content -> Editor -> Effect Unit
replaceContentKeepingSelection = runEffectFn2 replaceContentKeepingSelectionImpl

foreign import replaceContentKeepingSelectionImpl :: EffectFn2 Content Editor Unit

undo :: Editor -> Effect Unit
undo = runEffectFn1 undoImpl

foreign import undoImpl :: EffectFn1 Editor Unit

redo :: Editor -> Effect Unit
redo = runEffectFn1 redoImpl

foreign import redoImpl :: EffectFn1 Editor Unit

focus :: Editor -> Effect Unit
focus = runEffectFn1 focusImpl

foreign import focusImpl :: EffectFn1 Editor Unit

-- | Bold, italic, or a mark of your own on the selection, or off it if it is there.
toggleMark :: TypeName -> Editor -> Effect Unit
toggleMark name editor = runEffectFn2 toggleMarkImpl (un TypeName name) editor

foreign import toggleMarkImpl :: EffectFn2 String Editor Unit

-- | Puts the mark with these attributes on the selection, then puts the cursor at its end and
-- | the focus back into the editor.
markSelection :: TypeName -> Attributes -> Editor -> Effect Unit
markSelection name attributes editor = runEffectFn3 markSelectionImpl (un TypeName name) attributes editor

foreign import markSelectionImpl :: EffectFn3 String Attributes Editor Unit

-- | The selected text, without markup; `""` when nothing is selected.
selectedText :: Editor -> Effect String
selectedText = runEffectFn1 selectedTextImpl

foreign import selectedTextImpl :: EffectFn1 Editor String

-- | Where something is in the window, in CSS pixels.
type Box = { top :: Number, bottom :: Number, left :: Number, right :: Number }

-- | From the start of the selection to its end, in the window.
selectionBox :: Editor -> Effect Box
selectionBox = runEffectFn1 selectionBoxImpl

foreign import selectionBoxImpl :: EffectFn1 Editor Box

-- | Children shown in a bubble above the selection while there is one.
bubbleMenu :: { editor :: Editor, className :: ClassName } -> Array JSX -> JSX
bubbleMenu { editor, className } children = element bubbleMenuImpl { editor, className: un ClassName className, children }

foreign import bubbleMenuImpl :: ReactComponent { editor :: Editor, className :: String, children :: Array JSX }

destroy :: Editor -> Effect Unit
destroy = runEffectFn1 destroyImpl

foreign import destroyImpl :: EffectFn1 Editor Unit
