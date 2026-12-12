import { Editor } from "@tiptap/core";
import { useEditor, EditorContent } from "@tiptap/react";
import { BubbleMenu } from "@tiptap/react/menus";
import { Fragment } from "@tiptap/pm/model";

// Callbacks get the editor, not Tiptap's { editor, transaction }; absent ones stay absent.
const tiptapOptions = (mkEffectFn1, { onCreate, onUpdate, onSelectionUpdate, onFocus, onBlur, className, ...rest }) => {
  const handlers = Object.entries({ onCreate, onUpdate, onSelectionUpdate, onFocus, onBlur })
    .filter(([, handler]) => handler !== undefined)
    .map(([name, handler]) => [name, ({ editor }) => mkEffectFn1(handler)(editor)]);
  const classes = className === undefined ? {} : { editorProps: { attributes: { class: className } } };
  return { ...rest, ...Object.fromEntries(handlers), ...classes };
};

export const useEditorImpl = (mkEffectFn1, options) => useEditor(tiptapOptions(mkEffectFn1, options), []);

// Without a page it has no view, and with no view no plugins: no undo, no input rules.
export const createEditorImpl = (mkEffectFn1, options) =>
  new Editor({ element: typeof document === "undefined" ? null : document.createElement("div"), ...tiptapOptions(mkEffectFn1, options) });

export const editorContentImpl = EditorContent;

export const getJSONImpl = (editor) => editor.getJSON();

export const setContentImpl = (content, editor) => {
  editor.commands.setContent(content, { emitUpdate: false });
};

// Only what changed is replaced: the top-level blocks whose content differs, and inside a block
// that is the only one changed (with its counterpart of the same kind), only the characters that
// differ. The rest keeps its place and just takes the new attributes, so the selection moves along
// with the steps: a cursor in the same paragraph as the change, before or after it, stays on its
// character.
export const replaceContentKeepingSelectionImpl = (content, editor) => {
  const after = editor.schema.nodeFromJSON(content);
  editor
    .chain()
    .command(({ tr }) => {
      replaceChanged(tr, tr.doc, after, 0);
      tr.doc.forEach((node, offset, index) => {
        const wanted = after.child(index);
        if (!attrsEqual(node.attrs, wanted.attrs)) tr.setNodeMarkup(offset, null, wanted.attrs, wanted.marks);
      });
      tr.setMeta("addToHistory", false).setMeta("preventUpdate", true);
      return true;
    })
    .run();
};

// `before`'s children (its content starts at `inside` in the transaction's document) made
// `after`'s, replacing as little as it can.
const replaceChanged = (tr, before, after, inside) => {
  const same = (a, b) => a.type === b.type && a.content.eq(b.content);
  let first = 0;
  while (first < before.childCount && first < after.childCount && same(before.child(first), after.child(first))) first++;
  let endBefore = before.childCount;
  let endAfter = after.childCount;
  while (endBefore > first && endAfter > first && same(before.child(endBefore - 1), after.child(endAfter - 1))) {
    endBefore--;
    endAfter--;
  }
  if (first === endBefore && first === endAfter) return;
  const positionOf = (node, index) => {
    let position = inside;
    for (let i = 0; i < index; i++) position += node.child(i).nodeSize;
    return position;
  };
  const one = endBefore - first === 1 && endAfter - first === 1 && before.child(first).type === after.child(first).type;
  if (one && before.child(first).isTextblock) {
    const was = before.child(first);
    const is = after.child(first);
    const at = positionOf(before, first) + 1;
    if (!attrsEqual(was.attrs, is.attrs)) tr.setNodeMarkup(at - 1, null, is.attrs, is.marks);
    const start = was.content.findDiffStart(is.content);
    if (start === null) return;
    let { a: endWas, b: endIs } = was.content.findDiffEnd(is.content);
    // Repeated characters let the end run past the start: the change is at least empty.
    const overlap = start - Math.min(endWas, endIs);
    if (overlap > 0) {
      endWas += overlap;
      endIs += overlap;
    }
    tr.replace(at + start, at + endWas, is.slice(start, endIs));
  } else if (one && !before.child(first).isLeaf && !before.child(first).isAtom) {
    const at = positionOf(before, first);
    const wanted = after.child(first);
    if (!attrsEqual(before.child(first).attrs, wanted.attrs)) tr.setNodeMarkup(at, null, wanted.attrs, wanted.marks);
    replaceChanged(tr, before.child(first), wanted, at + 1);
  } else {
    const replacement = [];
    for (let i = first; i < endAfter; i++) replacement.push(after.child(i));
    tr.replaceWith(positionOf(before, first), positionOf(before, endBefore), Fragment.from(replacement));
  }
};

const attrsEqual = (a, b) => JSON.stringify(a) === JSON.stringify(b);

export const undoImpl = (editor) => {
  editor.commands.undo();
};

export const redoImpl = (editor) => {
  editor.commands.redo();
};

export const focusImpl = (editor) => {
  editor.commands.focus();
};

export const toggleMarkImpl = (name, editor) => {
  editor.chain().focus().toggleMark(name).run();
};

export const markSelectionImpl = (name, attributes, editor) => {
  const { to } = editor.state.selection;
  editor.chain().focus().setMark(name, attributes).setTextSelection(to).run();
};

export const selectedTextImpl = (editor) => {
  const { from, to } = editor.state.selection;
  return editor.state.doc.textBetween(from, to, " ", "");
};

export const textBeforeCursorImpl = (editor) => {
  const { $head } = editor.state.selection;
  return $head.parent.textBetween(0, $head.parentOffset, undefined, "\uFFFC");
};

export const replaceBeforeCursorImpl = (count, text, editor) => {
  const { head } = editor.state.selection;
  editor.view.dispatch(editor.state.tr.insertText(text, head - count, head));
};

export const selectionBoxImpl = (editor) => {
  const { from, to } = editor.state.selection;
  const start = editor.view.coordsAtPos(from);
  const end = editor.view.coordsAtPos(to);
  return { top: start.top, bottom: end.bottom, left: start.left, right: end.right };
};

export const bubbleMenuImpl = BubbleMenu;

export const destroyImpl = (editor) => editor.destroy();

export const redressMarksImpl = (name, editor) => {
  for (const wrapper of editor.extensionStorage[name]?.wrappers ?? []) wrapper.redress();
};
