import { Extension, Mark, Node, mergeAttributes } from "@tiptap/core";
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
