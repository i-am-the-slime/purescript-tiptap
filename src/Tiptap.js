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

// Only the top-level blocks whose content changed are replaced; the others keep their place and
// just take the new attributes, so the selection moves along with the steps.
export const replaceContentKeepingSelectionImpl = (content, editor) => {
  const after = editor.schema.nodeFromJSON(content);
  editor
    .chain()
    .command(({ tr }) => {
      const before = tr.doc;
      const same = (a, b) => a.type === b.type && a.content.eq(b.content);
      let first = 0;
      while (first < before.childCount && first < after.childCount && same(before.child(first), after.child(first))) first++;
      let endBefore = before.childCount;
      let endAfter = after.childCount;
      while (endBefore > first && endAfter > first && same(before.child(endBefore - 1), after.child(endAfter - 1))) {
        endBefore--;
        endAfter--;
      }
      const positionOf = (doc, index) => {
        let position = 0;
        for (let i = 0; i < index; i++) position += doc.child(i).nodeSize;
        return position;
      };
      const replacement = [];
      for (let i = first; i < endAfter; i++) replacement.push(after.child(i));
      tr.replaceWith(positionOf(before, first), positionOf(before, endBefore), Fragment.from(replacement));
      tr.doc.forEach((node, offset, index) => {
        const wanted = after.child(index);
        if (!attrsEqual(node.attrs, wanted.attrs)) tr.setNodeMarkup(offset, null, wanted.attrs, wanted.marks);
      });
      tr.setMeta("addToHistory", false).setMeta("preventUpdate", true);
      return true;
    })
    .run();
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
