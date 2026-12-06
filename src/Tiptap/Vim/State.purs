-- | What vim remembers between keys, and what a key does to it: wait for more keys, run a
-- | command, edit the command line, or let the editor have the key (typing in insert mode).
module Tiptap.Vim.State
  ( Mode(..)
  , modeLabel
  , Content
  , Insertion
  , Change
  , CommandLine
  , VimState
  , initial
  , mapped
  , Decision(..)
  , decide
  , remembered
  , recalled
  , Status
  , statusOf
  ) where

import Prelude

import Data.Array as Array
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (un)
import Data.String (joinWith)
import Data.String.CodeUnits as CodeUnits
import Tiptap.Vim.Command (Command(..), Key(..), ParseMode(..), Parsed(..), Prompt(..), Register, VisualKind(..), parse)
import Tiptap.Vim.ProseMirror (Marks, Slice)
import Tiptap.Vim.Text (Direction(..), Find, Pos, Search)

data Mode = Normal | Insert | Visual VisualKind

derive instance Eq Mode

instance Show Mode where
  show = modeLabel

modeLabel :: Mode -> String
modeLabel = case _ of
  Normal -> "NORMAL"
  Insert -> "INSERT"
  Visual Charwise -> "VISUAL"
  Visual Linewise -> "V-LINE"

-- | What a register holds: a piece of the document with its marks, and whether it is whole
-- | lines (blocks).
type Content = { slice :: Slice, linewise :: Boolean }

-- | Typing since insert mode began: where it began, the command that began it, how often to type
-- | it (`3ihi<Esc>`), the marks of what a change took out, for what is typed in its place.
type Insertion = { start :: Pos, command :: Command, times :: Int, marks :: Maybe Marks }

-- | The last change, for `.`: the command and what was typed after it.
type Change = { command :: Command, typed :: Maybe Slice }

type CommandLine = { prompt :: Prompt, typed :: String }

type VimState =
  { mode :: Mode
  , pending :: Array Key
  , registers :: Map String Content
  , lastChange :: Maybe Change
  , lastFind :: Maybe Find
  , search :: Maybe { search :: Search, direction :: Direction }
  , highlight :: Boolean
  , commandLine :: Maybe CommandLine
  -- | Where `j` and `k` try to stay, in pixels from the left.
  , goal :: Maybe Number
  , visual :: { anchor :: Pos, head :: Pos }
  , insertion :: Maybe Insertion
  , message :: Maybe String
  }

initial :: VimState
initial =
  { mode: Normal
  , pending: []
  , registers: Map.empty
  , lastChange: Nothing
  , lastFind: Nothing
  , search: Nothing
  , highlight: false
  , commandLine: Nothing
  , goal: Nothing
  , visual: { anchor: zero, head: zero }
  , insertion: Nothing
  , message: Nothing
  }

-- | Positions kept across changes to the document move along with the text.
mapped :: (Pos -> Pos) -> VimState -> VimState
mapped move vim = vim
  { visual = { anchor: move vim.visual.anchor, head: move vim.visual.head }
  , insertion = vim.insertion <#> \insertion -> insertion { start = move insertion.start }
  }

data Decision
  -- | Not vim's: the editor handles it (typing in insert mode).
  = PassOn
  -- | Taken; vim's state is now this.
  | Wait VimState
  | Run VimState Command

-- | What the key does, given what came before it.
decide :: VimState -> Key -> Decision
decide vim key = case vim.commandLine of
  Just line -> onCommandLine line
  Nothing -> case vim.mode of
    Insert
      | leaves -> Run vim Escape
      | otherwise -> PassOn
    Normal -> keyed NormalKeys
    Visual _ -> keyed VisualKeys
  where
  leaves = Array.elem key [ Key "<Esc>", Key "<C-[>", Key "<C-c>" ]
  typed = Array.snoc vim.pending key
  keyed mode = case parse mode typed of
    Complete command -> Run vim { pending = [], message = Nothing } command
    Incomplete -> Wait vim { pending = typed, message = Nothing }
    Invalid -> Wait vim { pending = [] }
  onCommandLine line
    | leaves = Wait vim { commandLine = Nothing }
    | key == Key "<CR>" = Run vim { commandLine = Nothing } (Submit line.prompt line.typed)
    | key == Key "<BS>" = Wait vim { commandLine = if line.typed == "" then Nothing else Just line { typed = CodeUnits.dropRight 1 line.typed } }
    | CodeUnits.length (un Key key) == 1 = Wait vim { commandLine = Just line { typed = line.typed <> un Key key } }
    | otherwise = Wait vim

-- | Into a register: the named one (and the unnamed one), `"0` too for yanks; `"_` forgets it.
remembered :: Register -> Boolean -> Content -> VimState -> VimState
remembered register yanked content vim = case register of
  Just "_" -> vim
  _ -> vim { registers = vim.registers # Map.insert "\"" content # named # yank }
  where
  named = case register of
    Just name | name /= "\"" -> Map.insert name content
    _ -> identity
  yank = if yanked && register == Nothing then Map.insert "0" content else identity

recalled :: Register -> VimState -> Maybe Content
recalled register vim = Map.lookup (fromMaybe "\"" register) vim.registers

-- | What to show next to the editor: the mode, keys typed so far, the command line, a message.
type Status = { mode :: Mode, keys :: String, commandLine :: Maybe String, message :: Maybe String }

statusOf :: VimState -> Status
statusOf vim =
  { mode: vim.mode
  , keys: joinWith "" (vim.pending <#> un Key)
  , commandLine: vim.commandLine <#> \line -> promptKey line.prompt <> line.typed
  , message: vim.message
  }
  where
  promptKey = case _ of
    SearchPrompt Forward -> "/"
    SearchPrompt Backward -> "?"
    ExPrompt -> ":"
