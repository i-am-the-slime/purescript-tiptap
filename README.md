# purescript-tiptap

A rich text editor in your React app, from PureScript. It's a binding to [Tiptap](https://tiptap.dev) 3 (so ProseMirror underneath): `useEditor`, `EditorContent`, the document as JSON, a few commands, and a way to add marks and atoms of your own.

```purescript
import Tiptap (ClassName(..), Content(..), editorContent, getJSON, useEditor)
import Tiptap.Extension (off, starterKit)

mkNotes :: Component { content :: Content, save :: Content -> Effect Unit }
mkNotes = component "Notes" \{ content, save } -> React.do
  editor <- useEditor
    { extensions: [ starterKit { trailingNode: off } ]
    , content
    , className: ClassName "my-editor"
    , onUpdate: \changed -> getJSON changed >>= save
    }
  pure (foldMap editorContent editor)
```

All options are optional. The callbacks get the editor, and the editor always calls the ones from the latest render, so closing over state is fine.

The document comes and goes as ProseMirror JSON (`Content`, a newtype around `Foreign`). Read it with yoga-json or your own decoder.

## Marks and atoms of your own

```purescript
import Tiptap.Extension (Inclusive(..), Placement(..), atom, element, mark, text)

-- <mark class="note" data-mark="note" data-says="…">…</mark>
note = mark { name: TypeName "note", attributes: [ AttributeName "says" ], tag: TagName "mark", className: ClassName "note", inclusive: Exclusive, excludes: [] }

-- a footnote number you can select, drag, delete and copy, but not type into
footnote = atom
  { name: TypeName "footnote"
  , placement: InlineAtom
  , attributes: [ AttributeName "label" ]
  , render: \attributes -> element "sup" [ "class" /\ "footnote" ] [ text (labelOf attributes) ]
  , plainText: \attributes -> "[^" <> labelOf attributes <> "]"
  }
```

The attributes go into the HTML as `data-<name>` JSON and come back from there, so copy and paste keeps them. `render` gets the attributes as JSON too.

Need attributes on nodes that already exist, like remembering where a paragraph came from? `attributesOn [ TypeName "paragraph" ] [ { name: AttributeName "from", onSplit: DroppedOnSplit, inHtml: LeftOutOfHtml } ]`. `DroppedOnSplit` means the new block after Enter at the end doesn't get it (Enter in the middle copies the attributes to both halves, that's ProseMirror).

## Commands and the bubble

- `undo`, `redo`, `focus`, `toggleMark`
- `setContent` replaces the document without calling `onUpdate`
- `replaceContentKeepingSelection` replaces only the top-level blocks whose content changed, keeps the selection where it was, and stays out of undo. Handy when someone else changed the document and you want to show it without yanking the cursor around.
- `selectedText`, `selectionBox`, `markSelection` (puts a mark with attributes on the selection and moves the cursor to its end)
- `bubbleMenu { editor, className } children` shows children above the selection while there is one

`createEditor` makes an editor outside React. With a `document` around it gets a detached view, so undo and input rules work; the specs use that with happy-dom.

## Getting it

React 18+ and the Tiptap packages:

```bash
bun add @tiptap/core @tiptap/react @tiptap/pm @tiptap/starter-kit @tiptap/extension-list @tiptap/extension-link @tiptap/extension-code @floating-ui/dom
```

`bun run test` builds it and runs the specs.
