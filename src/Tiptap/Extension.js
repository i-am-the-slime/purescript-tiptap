import { Extension, Mark, Node, mergeAttributes } from "@tiptap/core";
import { Plugin, PluginKey } from "@tiptap/pm/state";
import { Decoration, DecorationSet } from "@tiptap/pm/view";
import StarterKit from "@tiptap/starter-kit";
import Link from "@tiptap/extension-link";
import Code from "@tiptap/extension-code";
import { TaskItem, TaskList } from "@tiptap/extension-list";

export const off = false;

export const starterKitImpl = (options) => StarterKit.configure(options);

export const linkImpl = (options) => Link.configure(options);

export const code = Code;

export const taskList = TaskList;

export const taskItemImpl = (nested) => TaskItem.configure({ nested });

export const excludingMarksImpl = (excludes, extension) => extension.extend({ excludes });

// Attributes that live in the HTML as data-<name> JSON, so copy and paste keeps them.
const inHtml = (names) =>
  Object.fromEntries(
    names.map((name) => [
      name,
      {
        default: null,
        parseHTML: (element) => {
          const value = element.getAttribute(`data-${name}`);
          try {
            return value === null ? null : JSON.parse(value);
          } catch {
            return null;
          }
        },
        renderHTML: (attributes) =>
          attributes[name] == null ? {} : { [`data-${name}`]: JSON.stringify(attributes[name]) },
      },
    ]),
  );

export const attributesOnImpl = (types, attributes) =>
  Extension.create({
    name: `attributesOn-${types.join("-")}`,
    addGlobalAttributes() {
      const written = inHtml(attributes.filter((a) => a.rendered).map((a) => a.name));
      return [
        {
          types,
          attributes: Object.fromEntries(
            attributes.map((a) => [
              a.name,
              a.rendered
                ? { ...written[a.name], keepOnSplit: a.keepOnSplit }
                : { default: null, rendered: false, keepOnSplit: a.keepOnSplit },
            ]),
          ),
        },
      ];
    },
  });

export const markImpl = (spec) =>
  Mark.create({
    name: spec.name,
    inclusive: spec.inclusive,
    excludes: spec.excludes,
    addAttributes: () => inHtml(spec.attributes),
    parseHTML: () => [{ tag: `${spec.tag}[data-mark="${spec.name}"]` }],
    renderHTML: ({ HTMLAttributes }) => [
      spec.tag,
      mergeAttributes(HTMLAttributes, { "data-mark": spec.name, class: spec.className }),
      0,
    ],
  });

// The mark in a wrapper the page dresses. Each wrapper on screen is kept in the extension's
// storage, so `redressMarksImpl` can dress them all again; ProseMirror is told to ignore what the
// page changes on a wrapper's attributes.
export const dressedMarkImpl = (spec) =>
  Mark.create({
    name: spec.name,
    inclusive: spec.inclusive,
    excludes: spec.excludes,
    addAttributes: () => inHtml(spec.attributes),
    addStorage: () => ({ wrappers: new Set() }),
    parseHTML: () => [
      { tag: `${spec.wrapper}[data-mark="${spec.name}"]`, contentElement: (dom) => dom.querySelector(spec.tag) ?? dom },
    ],
    renderHTML: ({ HTMLAttributes }) => [
      spec.wrapper,
      mergeAttributes(HTMLAttributes, { "data-mark": spec.name }),
      [spec.tag, { class: spec.className }, 0],
    ],
    addMarkView() {
      const wrappers = this.storage.wrappers;
      return ({ mark, HTMLAttributes }) => {
        const dom = document.createElement(spec.wrapper);
        for (const [name, value] of Object.entries(HTMLAttributes)) dom.setAttribute(name, value);
        dom.setAttribute("data-mark", spec.name);
        const contentDOM = document.createElement(spec.tag);
        contentDOM.className = spec.className;
        dom.append(contentDOM);
        let dressedWith = [];
        const wrapper = {
          redress: () => {
            const dress = spec.dress(mark.attrs)();
            if (dom.className !== dress.className) dom.className = dress.className;
            const names = dress.attributes.map((attribute) => attribute.name);
            for (const name of dressedWith) if (!names.includes(name)) dom.removeAttribute(name);
            for (const { name, value } of dress.attributes) if (dom.getAttribute(name) !== value) dom.setAttribute(name, value);
            dressedWith = names;
          },
        };
        wrapper.redress();
        wrappers.add(wrapper);
        return {
          dom,
          contentDOM,
          ignoreMutation: (mutation) => mutation.type === "attributes" && mutation.target === dom,
          destroy: () => wrappers.delete(wrapper),
        };
      };
    },
  });

export const atomImpl = (spec) =>
  Node.create({
    name: spec.name,
    group: spec.inline ? "inline" : "block",
    inline: spec.inline,
    atom: true,
    selectable: true,
    draggable: true,
    addAttributes: () => inHtml(spec.attributes),
    parseHTML: () => [{ tag: `[data-atom="${spec.name}"]` }],
    renderHTML: ({ node, HTMLAttributes }) => {
      const [tag, attributes, ...children] = spec.render(node.attrs);
      return [tag, mergeAttributes(attributes, HTMLAttributes, { "data-atom": spec.name }), ...children];
    },
    renderText: ({ node }) => spec.plainText(node.attrs),
  });

// While the editor doesn't have the focus (someone types in a field next to it), its selection
// stays visible: a CSS highlight (`::highlight(<className>)`) the browser paints over the text as it
// is, so nothing in the text is split or moves (WebKit would shape the pieces anew); where the
// browser has no CSS highlights, an inline decoration with that class.
export const blurredSelectionImpl = (className) =>
  Extension.create({
    name: "blurredSelection",
    addProseMirrorPlugins() {
      const key = new PluginKey("blurredSelection");
      let shown = null;
      const kept = (view, state) => {
        const { from, to } = state.selection;
        return view.hasFocus() || from === to ? null : { from, to };
      };
      const paint = (view) => {
        if (!canHighlight()) return;
        const keep = kept(view, view.state);
        const highlight = new Highlight();
        if (keep) highlight.add(rangeIn(view, keep.from, keep.to));
        if (highlight.size > 0) CSS.highlights.set(className, highlight);
        else CSS.highlights.delete(className);
      };
      const redrawn = (view) => {
        view.dispatch(view.state.tr.setMeta(key, true));
        return false;
      };
      return [
        new Plugin({
          key,
          props: {
            decorations(state) {
              if (canHighlight() || !shown) return null;
              const keep = kept(shown, state);
              return keep ? DecorationSet.create(state.doc, [Decoration.inline(keep.from, keep.to, { class: className })]) : null;
            },
            handleDOMEvents: { focus: redrawn, blur: redrawn },
          },
          view: (view) => {
            shown = view;
            paint(view);
            return {
              update: paint,
              destroy: () => {
                shown = null;
                if (canHighlight()) CSS.highlights.delete(className);
              },
            };
          },
        }),
      ];
    },
  });

const canHighlight = () => typeof Highlight === "function" && globalThis.CSS?.highlights !== undefined;

const rangeIn = (view, from, to) => {
  const start = view.domAtPos(from), end = view.domAtPos(to);
  const range = document.createRange();
  range.setStart(start.node, start.offset);
  range.setEnd(end.node, end.offset);
  return range;
};
