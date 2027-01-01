+++
title = "Component Kit"
description = "Buttons, cards, fields, selects, tabs and dialogs to copy into an app and change there."
weight = 9
template = "page.html"
+++

# Component Kit

The kit is a set of components you copy into your app. The copies are yours:
change a look, add a variant or remove what you do not need. Nothing in the
platform depends on them. The [Component Kit example](@/examples/component-kit.md)
shows every component on one settings page.

The design follows [shadcn/ui](https://ui.shadcn.com/), and the theme
variables have the same names.

## Add components

Run `add` in your app's directory, with the components you want:

```sh
roc signals.roc add button dialog
```

It writes them to `kit/`, with the kit modules they import and `kit/kit.css`.
It never overwrites a file, so it is safe to run again after you change one.
With no names it lists the components.

Load the styles in `index.html`, before a stylesheet of your own:

```html
<link rel="stylesheet" href="kit/kit.css">
```

Then import a component by its place in your app, such as `import kit/Button`.

## Components

Each has a `view` that takes a props record and, where it has content, its
children. Records also take `class` and `attrs` unless the table says not.
`Dialog.footer` takes its children alone.

| Component | Use | Main fields |
|---|---|---|
| `Button` | `Button.view({ variant: Outline, on_click }, ["Reset"])` | `variant`: `Default`, `Destructive`, `Outline`, `Secondary`, `Ghost`, `Link`; `size`: `Default`, `Xs`, `Sm`, `Lg`, `Icon`; `type`, `Button` unless you say `Submit` or `Reset`; `label`, for a button that shows only an icon; `disabled` |
| `Badge` | `Badge.view({ variant: Secondary }, ["Draft"])` | `variant`: `Default`, `Secondary`, `Destructive`, `Outline` |
| `Card` | `Card.view({}, [Card.header({}, [...]), Card.content({}, [...])])` | Parts: `header`, `title`, `description`, `action`, `content`, `footer` |
| `Field` | `Field.view({ id: "email", label: "Email" }, \|field\| ...)` | `description`; `validity`, a signal of `Valid` or `Invalid(reason)` |
| `Input` | `Input.view({ field, value, on_input })` | `type`, `placeholder`, `disabled` |
| `Select` | `Select.view({ field, value, options, on_change })` | `options`, a fixed list of your own type, which needs `to_str` and `is_eq`; `disabled` |
| `Tabs` | `Tabs.view({ id, label, value, on_change }, tabs)` | A tab is `{ value, label, panel }`, and may be `disabled`; `variant`: `Default`, `Line` |
| `RadioGroup` | `RadioGroup.view({ id, label, value, on_change }, radios)` | A radio is `{ value, label }`, and may be `disabled`. It takes no `class` or `attrs` |
| `DropdownMenu` | `DropdownMenu.view({ id, label }, actions)` | An action is `{ label, on_select }`, and may be `disabled`. It takes no `class` or `attrs` |
| `Dialog` | `Dialog.view({ title, open, on_close }, [...])` | `description`; `Dialog.footer` for its buttons; `Dialog.closing(on_close)` for a Cancel button |

`Tabs`, `RadioGroup` and `DropdownMenu` are built on the `ui` package, which
holds their keys, focus and ARIA states. When you add one, `add` prints the
line that names the package in `main.roc`. The package and the platform must
come from the same release: with two, the app does not type-check, and the
errors do not say why.

Your app holds the state: the selected tab, whether a dialog is open and what a
field contains. A component only shows it and tells you what the user did.

## Fields

`Field` hands `field` to the function that builds its control. It carries the
id, the name and the error state, so the caption, the help text and the
message always belong to that control. For a control the kit does not have,
add `field.attrs()` to its `attrs` and use `field.label` as its `label`.

## Ids

The `id` of a field, tabs, a radio group or a menu must be unique on the page.
A menu's may hold only letters, digits and `-`. In a row of
a list, build them from the row's key: `id: "role-${row.key()}"`.

## Themes and styles

The colours and the corner radius are variables at the top of `kit/kit.css`.
Put the class `dark` on an element to give it and its contents the dark theme,
and `kit-page` on the element that holds your app to paint the theme's
background.

Every class starts with `kit-`. A class of your own in `class` wins over the
kit's when your stylesheet comes after `kit.css`. That includes Tailwind's
utilities.

Pass classes in `class`, not in `attrs`: an element has one `class` attribute.

## Build your own library

The `ui` package has no look of its own, so you can build a library that looks
nothing like the kit. The [Slab example](@/examples/slab.md) is one: its tabs are
a numbered list, its radio group is a set of cards and its menu is a drawer.
`signals.roc add` does not copy it. Copy `examples/slab/slab/` to start from it.

## Limits

- A click on the backdrop does not close a dialog. Escape does.
- A dialog has no closing animation, because its content is removed when it
  closes.
