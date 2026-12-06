-- | The words the binding speaks in: names of node and mark types, of attributes and tags, and
-- | the editor's document as ProseMirror JSON.
module Tiptap.Types
  ( TypeName(..)
  , AttributeName(..)
  , TagName(..)
  , ClassName(..)
  , Content(..)
  , Attributes(..)
  ) where

import Prelude

import Data.Newtype (class Newtype)
import Foreign (Foreign)

-- | The name of a node or mark type: `"paragraph"`, `"bold"`, or one you define.
newtype TypeName = TypeName String

derive instance Newtype TypeName _
derive newtype instance Eq TypeName
derive newtype instance Ord TypeName
derive newtype instance Show TypeName

-- | The name of an attribute of a node or mark, or of an HTML element.
newtype AttributeName = AttributeName String

derive instance Newtype AttributeName _
derive newtype instance Eq AttributeName
derive newtype instance Ord AttributeName
derive newtype instance Show AttributeName

-- | An HTML tag: `"span"`, `"div"`, `"sup"`.
newtype TagName = TagName String

derive instance Newtype TagName _
derive newtype instance Eq TagName
derive newtype instance Show TagName

-- | One or more CSS classes, separated by spaces.
newtype ClassName = ClassName String

derive instance Newtype ClassName _
derive newtype instance Eq ClassName
derive newtype instance Show ClassName

-- | A document (or part of one) as ProseMirror JSON: `{ type, attrs, content, marks, text }`.
-- | Read and write it with yoga-json or your own decoder.
newtype Content = Content Foreign

derive instance Newtype Content _

-- | A node's or mark's attributes, as the JSON object ProseMirror keeps.
newtype Attributes = Attributes Foreign

derive instance Newtype Attributes _
