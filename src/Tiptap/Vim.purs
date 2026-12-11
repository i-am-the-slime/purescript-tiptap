-- | Vim in a Tiptap editor: normal, insert, visual and visual-line mode, motions with counts,
-- | operators with motions and text objects, registers, `.`, undo by whole changes, search, and
-- | `:w`. Formatting survives everything: what is cut, yanked and put keeps its marks.
-- |
-- |     extensions = [ starterKit { undoRedo: off }, vim { write: save, note: openNoteBubble, status: showMode } ]
-- |
-- | Vim brings its own undo history (one step per change, however long the typing after it
-- | takes), so leave the StarterKit's `undoRedo` off.
-- |
-- | The editor gets the class `vim-normal`, `vim-insert` or `vim-visual`; the block cursor is the
-- | CSS highlight `::highlight(vim-cursor)` (the browser paints it over the text, so moving it moves
-- | nothing; a `.vim-cursor` span where there are no CSS highlights, and a `.vim-cursor-empty` span
-- | on an empty line), search matches are `.vim-match`, for you to style.
-- |
-- | `gc` is an operator that selects what it covers (`gciw`, `gcc`, `gc` in visual mode) and
-- | calls `note`: for commenting on it.
module Tiptap.Vim
  ( vim
  , Hooks
  , Status
  , module Exports
  , status
  , feedKeys
  , focusOnScreen
  ) where

import Prelude

import Data.Foldable (for_)
import Data.Newtype (un)
import Data.String.CodeUnits as CodeUnits
import Effect (Effect)
import Tiptap (Editor)
import Tiptap.Extension (Extension)
import Tiptap.Vim.Command (Key(..), keys)
import Tiptap.Vim.Command (VisualKind(..)) as Exports
import Tiptap.Vim.ProseMirror (editorView, press, typeText, vimExtension, vimOf, viewState)
import Tiptap.Vim.Run (pressedKey, spec)
import Tiptap.Vim.Run as Run
import Tiptap.Vim.State (VimState, statusOf)
import Tiptap.Vim.State (Mode(..), modeLabel) as Exports
import Tiptap.Vim.State as State

-- | What vim does outside the editor: `:w` (`write`), `gc` (`note`, on the selection), and
-- | telling which mode it is in (`status`).
type Hooks = Run.Hooks

-- | The mode, the keys typed so far, the command line (`/Satz`, `:w`), the last message.
type Status = State.Status

vim :: Hooks -> Extension
vim hooks = vimExtension (spec hooks)

-- | The mode vim is in, the keys typed so far, the command line, the last message.
status :: Editor -> Effect Status
status editor = do
  view <- editorView editor
  state <- viewState view
  pure (statusOf (vimOf state :: VimState))

-- | Keys as if typed, in vim's notation: `feedKeys "ciwNeu<Esc>" editor`. What vim doesn't
-- | take is typed into the document, as in insert mode.
feedKeys :: String -> Editor -> Effect Unit
feedKeys written editor = do
  view <- editorView editor
  for_ (keys written) \key -> do
    taken <- press view (pressedKey key)
    unless taken (when (CodeUnits.length (un Key key) == 1) (typeText view (un Key key)))

-- | Focuses the editor with the cursor on the first line on screen, without scrolling: for when
-- | the editor opens where the reader was.
focusOnScreen :: Editor -> Effect Unit
focusOnScreen editor = editorView editor >>= Run.focusOnScreen { write: pure unit, note: pure unit, status: \_ -> pure unit }
