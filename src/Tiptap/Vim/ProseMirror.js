import { Extension } from "@tiptap/core";
import { UndoRedo } from "@tiptap/extensions";
import { Plugin, PluginKey, TextSelection, NodeSelection } from "@tiptap/pm/state";
import { Decoration, DecorationSet } from "@tiptap/pm/view";
import { closeHistory, undo, redo } from "@tiptap/pm/history";
import { sinkListItem, liftListItem } from "@tiptap/pm/schema-list";

const vimKey = new PluginKey("vim");

// Vim's state rides along in the editor state; every decision is made by the functions in `spec`.
// Undo groups only end where vim says so (`closeHistory`), not after a pause.
export const vimExtensionImpl = (spec) =>
  Extension.create({
    name: "vim",
    priority: 10000,
    addExtensions: () => [UndoRedo.configure({ newGroupDelay: Number.MAX_SAFE_INTEGER })],
    addProseMirrorPlugins: () => [
      new Plugin({
        key: vimKey,
        state: {
          init: () => spec.initial,
          apply: (tr, value) => {
            const next = tr.getMeta(vimKey);
            if (next !== undefined) return next;
            return tr.docChanged ? spec.mapped(value, (pos) => tr.mapping.map(pos, -1)) : value;
          },
        },
        appendTransaction: (transactions, _, state) => spec.adjusted(transactions, state),
        props: {
          handleKeyDown: (view, event) => spec.keyDown(view, event),
          handleTextInput: (view) => spec.blocksTyping(view.state),
          decorations: (state) => DecorationSet.create(state.doc, spec.paint(state).filter(inTheDocument).map(decoration)),
          attributes: (state) => spec.attributes(state),
        },
        view: (view) => {
          const highlights = highlightsOf(view);
          highlights.paint(spec.paint(view.state));
          return {
            update: (view, before) => {
              highlights.paint(spec.paint(view.state));
              if (vimKey.getState(view.state) !== vimKey.getState(before)) {
                spec.changed(view.state);
                caretTakenAnew(view);
              }
            },
            destroy: () => highlights.paint([]),
          };
        },
      }),
    ],
  });

// On an empty line the cursor is a widget the caret stands beside. Once it is gone (insert mode),
// WebKit types nothing at that caret, though it reports the same spot; set again where it is, it does.
const caretTakenAnew = (view) => {
  const { selection: at } = view.state;
  if (!view.hasFocus() || !at.empty || at.$head.parent.content.size > 0) return;
  const { node, offset } = view.domAtPos(at.head);
  view.dom.ownerDocument.getSelection()?.collapse(node, offset);
};

// A highlight is painted by the browser over the text as it is (CSS Custom Highlights), so the text
// around it keeps its shaping (kerning, ligatures) and nothing moves; where the browser has none,
// it is an inline decoration with that class.
const canHighlight = () => typeof Highlight === "function" && globalThis.CSS?.highlights !== undefined;

const inTheDocument = ({ kind }) => kind !== "highlight" || !canHighlight();

// The editor's highlights, by name: painted anew after every update of the view.
const highlightsOf = (view) => {
  const own = new Map();
  return {
    paint: (painted) => {
      if (!canHighlight()) return;
      const wanted = painted.filter(({ kind }) => kind === "highlight");
      for (const name of new Set([...own.keys(), ...wanted.map(({ className }) => className)])) {
        const highlight = own.get(name) ?? new Highlight();
        own.set(name, highlight);
        highlight.clear();
        for (const { from, to, className } of wanted) if (className === name) highlight.add(rangeIn(view, from, to));
        if (highlight.size > 0) CSS.highlights.set(name, highlight);
        else if (CSS.highlights.get(name) === highlight) CSS.highlights.delete(name);
      }
    },
  };
};

const rangeIn = (view, from, to) => {
  const start = view.domAtPos(from), end = view.domAtPos(to);
  const range = document.createRange();
  range.setStart(start.node, start.offset);
  range.setEnd(end.node, end.offset);
  return range;
};

const decoration = ({ kind, from, to, className }) => {
  if (kind === "node") return Decoration.node(from, to, { class: className });
  if (kind === "widget") {
    return Decoration.widget(from, () => Object.assign(document.createElement("span"), { className }), { side: 1 });
  }
  return Decoration.inline(from, to, { class: className });
};

export const editorViewImpl = (editor) => editor.view;

export const viewStateImpl = (view) => view.state;

export const vimOfImpl = (state) => vimKey.getState(state);

export const transactionImpl = (state) => state.tr;

export const dispatchImpl = (view, tr) => view.dispatch(tr);

export const setVimImpl = (tr, value) => {
  tr.setMeta(vimKey, value);
};

export const hasVimImpl = (tr) => tr.getMeta(vimKey) !== undefined;

export const docChangedImpl = (tr) => tr.docChanged;

export const stateDocImpl = (state) => state.doc;

export const docOfImpl = (tr) => tr.doc;

// Every textblock and every block atom, in order: where its content starts, its inline content as
// text (anything that isn't text counts as one U+FFFC), and the nodes around it.
export const linesImpl = (doc) => {
  const lines = [];
  doc.descendants((node, pos) => {
    if (node.isTextblock) {
      let text = "";
      node.forEach((child) => {
        text += child.isText ? child.text : "￼";
      });
      lines.push(line(doc, pos, node, pos + 1, text, false));
      return false;
    }
    if (node.isBlock && node.isLeaf) {
      lines.push(line(doc, pos, node, pos, "￼", true));
      return false;
    }
    return true;
  });
  return lines;
};

const line = (doc, pos, node, start, text, atom) => {
  const $pos = doc.resolve(pos);
  const enclosing = [];
  for (let depth = $pos.depth; depth >= 1; depth--) {
    enclosing.push({ from: $pos.before(depth), to: $pos.after(depth), children: $pos.node(depth).childCount });
  }
  return { start, text, atom, own: { from: pos, to: pos + node.nodeSize }, enclosing };
};

export const selectionImpl = (state) => {
  const { anchor, head, from, to, empty } = state.selection;
  return { anchor, head, from, to, empty, node: state.selection instanceof NodeSelection };
};

export const setTextSelectionImpl = (tr, anchor, head) => {
  tr.setSelection(TextSelection.create(tr.doc, anchor, head));
};

export const setNodeSelectionImpl = (tr, pos) => {
  tr.setSelection(NodeSelection.create(tr.doc, pos));
};

export const deleteImpl = (tr, from, to) => {
  tr.delete(from, to);
};

export const deleteBlocksImpl = (tr, from, to) => {
  tr.deleteRange(from, to);
};

export const sliceImpl = (doc, from, to) => doc.slice(from, to);

export const sliceTextImpl = (slice) => slice.content.textBetween(0, slice.content.size, "\n", "￼");

// Where the inserted slice ends.
export const replaceImpl = (tr, from, to, slice) => {
  const steps = tr.steps.length;
  tr.replace(from, to, slice);
  return tr.mapping.slice(steps).map(to, 1);
};

export const insertTextImpl = (tr, text, from, to) => {
  tr.insertText(text, from, to);
};

export const insertParagraphImpl = (tr, pos) => {
  tr.insert(pos, tr.doc.type.contentMatch.defaultType.create());
};

export const docSizeImpl = (doc) => doc.content.size;

// The marks of the character after the position.
export const marksAtImpl = (doc, pos) => {
  const $pos = doc.resolve(pos);
  const after = $pos.parent.inlineContent ? $pos.parent.childAfter($pos.parentOffset).node : null;
  return after ? after.marks : $pos.marks();
};

export const setStoredMarksImpl = (tr, marks) => {
  tr.setStoredMarks(marks);
};

export const closeHistoryImpl = (tr) => {
  closeHistory(tr);
};

export const scrollIntoViewImpl = (tr) => {
  tr.scrollIntoView();
};

export const pressImpl = (view, key) =>
  view.someProp("handleKeyDown", (f) =>
    f(view, new KeyboardEvent("keydown", { key: key.key, ctrlKey: key.ctrl, metaKey: key.meta, altKey: key.alt, bubbles: true, cancelable: true })),
  ) === true;

// Text as if typed: through the editor's input handlers first, like the browser's input.
export const typeTextImpl = (view, text) => {
  const { from, to } = view.state.selection;
  const handled = view.someProp("handleTextInput", (f) => f(view, from, to, text, () => view.state.tr.insertText(text, from, to)));
  if (!handled) view.dispatch(view.state.tr.insertText(text, from, to));
};

export const undoImpl = (view) => undo(view.state, view.dispatch);

export const redoImpl = (view) => redo(view.state, view.dispatch);

// The list item (or task item) the selection is in, one level deeper or out.
export const nestListItemImpl = (view, deeper) => {
  const command = deeper ? sinkListItem : liftListItem;
  return ["listItem", "taskItem"].some((name) => {
    const type = view.state.schema.nodes[name];
    return type !== undefined && command(type)(view.state, view.dispatch);
  });
};

export const coordsAtImpl = (view, pos, side) => {
  try {
    const { left, right, top, bottom } = view.coordsAtPos(pos, side);
    return { left, right, top, bottom };
  } catch {
    return { left: 0, right: 0, top: 0, bottom: 0 };
  }
};

// Only what is in the window can be found: a point outside it is scrolled in first.
export const posAtImpl = (view, { left, top }) => {
  try {
    const height = window.innerHeight;
    const shift = top < 0 ? top - height / 4 : top > height ? top - (height * 3) / 4 : 0;
    if (shift !== 0) window.scrollBy({ top: shift, behavior: "instant" });
    const found = view.posAtCoords({ left, top: top - shift });
    return found ? found.pos : null;
  } catch {
    return null;
  }
};

export const keyOfImpl = (event) => ({
  key: event.key,
  ctrl: event.ctrlKey,
  meta: event.metaKey,
  alt: event.altKey,
  composing: event.isComposing || event.keyCode === 229,
});

// What the character after the position is: text, an inline atom, a block atom, or nothing
// (the end of a line).
export const charKindImpl = (doc, pos) => {
  if (pos < 0 || pos > doc.content.size) return "none";
  const $pos = doc.resolve(pos);
  const after = $pos.nodeAfter;
  if (!after) return "none";
  if (after.isText) return "text";
  return after.isInline ? "inline" : "block";
};

export const editorBoxImpl = (view) => {
  const { left, right, top, bottom } = view.dom.getBoundingClientRect();
  return { left, right, top, bottom };
};

// ProseMirror focuses without scrolling.
export const focusViewImpl = (view) => {
  view.focus();
};
