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
// stays visible: the selected text gets the class.
export const blurredSelectionImpl = (className) =>
  Extension.create({
    name: "blurredSelection",
    addProseMirrorPlugins() {
      const key = new PluginKey("blurredSelection");
      return [
        new Plugin({
          key,
          state: {
            init: () => false,
            apply: (tr, focused) => {
              const told = tr.getMeta(key);
              return told === undefined ? focused : told;
            },
          },
          props: {
            decorations(state) {
              const { from, to } = state.selection;
              if (key.getState(state) || from === to) return null;
              return DecorationSet.create(state.doc, [Decoration.inline(from, to, { class: className })]);
            },
            handleDOMEvents: {
              focus: (view) => {
                view.dispatch(view.state.tr.setMeta(key, true));
                return false;
              },
              blur: (view) => {
                view.dispatch(view.state.tr.setMeta(key, false));
                return false;
              },
            },
          },
        }),
      ];
    },
  });
