import parser.Markup
import engine.Engine exposing [Attr, Elem, Handler, HandlerOf, Signal]
import engine.Layout
import engine.EngineMarkup
import engine.Web
import engine.Spelling
import Engine as WebEngine
import MarkupLiteral

## Typed helpers for common HTML elements, attributes and events, built on
## `Engine.element`, `Engine.attr` and `Engine.on`.
##
## Every helper is generic in the context `ctx`, so it works at the top level,
## inside a `state` or `derive` body and in a row of an `each` or a `table_view`.
##
## An element takes a props record and its children:
## `Html.button({ class: "button", on_click: save }, ["Save"])`. A field left
## out adds nothing, and a misspelt one is a type error. A field that takes a
## signal also takes a literal, which is static; wrap any other fixed value in
## `Engine.const`. Controls require a `label`, their accessible name.
##
## Import the names a view uses most, `import pf.Html exposing [div, p]`, and
## qualify the rest. A parameter or local of the same name hides an imported
## element without a warning, so qualify `Html.label`, `Html.input`,
## `Html.select` and `Html.form`, which are common names for app data.
Html := [].{

	## A checked element fragment with text signals bound to whole text or
	## quoted attribute holes. Fixed syntax is parsed while compiling the literal.
	## Handlers and child elements remain ordinary constructors around it.
	## Explicit format-hook calls parse their supplied segments; ordinary literal
	## binding, rendering and reactive updates do not parse source.
	Markup(ctx) :: { plan : MarkupLiteral.Plan, parts : List(Signal(ctx, Str)) }.{

		## Check fixed HTML, including embedded SVG/MathML, with exact authored
		## structure. The result retains constructor data, not parser source.
		from_quote : Str -> Try(Markup(ctx), [BadQuotedBytes(Str)])
		from_quote = |source| MarkupLiteral.compile([source], HtmlFragment)
			.map_ok(|plan| Markup.({ plan, parts: [] }))
			.map_err(|BadLiteral(note)| BadQuotedBytes(note))

		## Parse fixed segments once and bind homogeneous text-able signals.
		## Computed values are data; binding and later updates never parse them.
		from_interpolation : List(Str) -> Try((Iter(part) -> Markup(ctx)), [InvalidInterpolation(Str)])
			where [part.to_text_signal : part -> Signal(ctx, Str)]
		from_interpolation = |segments| {
			plan = MarkupLiteral.compile(segments, HtmlFragment).map_err(|BadLiteral(note)| InvalidInterpolation(note))?
			Ok(|parts| Markup.({ plan, parts: MarkupLiteral.bind(plan, parts.map(|part| part.to_text_signal())) }))
		}

		## Build the ordinary element and its existing text/attribute holes.
		## One-line spaces survive; ASCII indentation containing CR/LF is omitted,
		## even in whitespace-only pre content. Comments inside the root survive.
		to_elem : Markup(ctx) -> Elem(ctx)
		to_elem = |Markup.(bound)| MarkupLiteral.render(bound.plan, bound.parts)
	}

	## Temporary content for a deferred body. Checked markup and escaped text
	## lower to ordinary descriptions, without handlers, state, refs or effects.
	Static :: [Checked(MarkupLiteral.Plan, List(Str)), Escaped(Str)].{

		## Check a fixed HTML fragment at its literal. Normal browser resources
		## such as an image may load; engine-owned work starts in the live body.
		from_quote : Str -> Try(Static, [BadQuotedBytes(Str)])
		from_quote = |source| MarkupLiteral.compile([source], HtmlFragment)
			.map_ok(|plan| Static.Checked(plan, []))
			.map_err(|BadLiteral(note)| BadQuotedBytes(note))

		## Show computed text as text, with no HTML interpretation.
		from_text : Str -> Static
		from_text = |value| Static.Escaped(value)
	}

	## Readiness while waiting, True by default. Once the live body mounts,
	## later readiness changes do not replace it; its owning scope disposes it.
	PlaceholderProps(ctx) := { ready : Signal(ctx, Bool) ?? Engine.const(True) }

	## Keep static content until ready and given a browser-task opportunity.
	## The body receives current state when its scope mounts. Preparing its
	## immutable recipe may happen earlier to establish declared reads; live
	## state, handlers and effects start only on activation. There is no timing
	## guarantee while the browser is suspended. One body runs per opportunity.
	placeholder : PlaceholderProps(ctx), Static, (() -> Elem(ctx)) -> Elem(ctx)
	placeholder = |props, content, body| {
		static = match content {
			Static.Checked(plan, parts) => MarkupLiteral.render(plan, parts.map(Engine.const))
			Static.Escaped(value) => Engine.text(value)
		}
		EngineMarkup.placeholder(props.ready, static, body)
	}

	## A checked HTML input keyword. Raw Engine.attr("type", text) remains
	## available when an app deliberately wants the browser's raw behavior.
	InputType := [Hidden, Text, Search, Tel, Url, Email, Password, Date, Month, Week, Time, DatetimeLocal, Number, Range, Color, Checkbox, Radio, File, Submit, Image, Reset, Button].{

		## Check a computed keyword in any ASCII case and keep its typed meaning.
		from_str : Str -> Try(InputType, [NotAnInputType(Str)])
		from_str = |keyword| match Spelling.ascii_lower(keyword) {
			"hidden" => Ok(Hidden)
			"text" => Ok(Text)
			"search" => Ok(Search)
			"tel" => Ok(Tel)
			"url" => Ok(Url)
			"email" => Ok(Email)
			"password" => Ok(Password)
			"date" => Ok(Date)
			"month" => Ok(Month)
			"week" => Ok(Week)
			"time" => Ok(Time)
			"datetime-local" => Ok(DatetimeLocal)
			"number" => Ok(Number)
			"range" => Ok(Range)
			"color" => Ok(Color)
			"checkbox" => Ok(Checkbox)
			"radio" => Ok(Radio)
			"file" => Ok(File)
			"submit" => Ok(Submit)
			"image" => Ok(Image)
			"reset" => Ok(Reset)
			"button" => Ok(Button)
			_ => {
				words = Markup.Name.enumerated_values({ namespace: Uri("http://www.w3.org/1999/xhtml"), prefix: Unprefixed, local: "input" }, { attribute: { namespace: NoNamespace, prefix: Unprefixed, local: "type" } }) ?? crash "internal: Html.InputType: parser must describe input type keywords"
				hint = Spelling.suggest(keyword, words)
				advice = if (hint.is_empty()) " choose a listed HTML input keyword" else hint
				Err(NotAnInputType("${Str.inspect(keyword)} is not an input type;${advice}"))
			}
		}

		## Report a rejected keyword at its literal, before the input is built.
		from_quote : Str -> Try(InputType, [BadQuotedBytes(Str)])
		from_quote = |keyword| InputType.from_str(keyword).map_err(|NotAnInputType(note)| BadQuotedBytes(note))

		## Render the canonical lowercase keyword the browser understands.
		to_str : InputType -> Str
		to_str = |kind| match kind {
			Hidden => "hidden"
			Text => "text"
			Search => "search"
			Tel => "tel"
			Url => "url"
			Email => "email"
			Password => "password"
			Date => "date"
			Month => "month"
			Week => "week"
			Time => "time"
			DatetimeLocal => "datetime-local"
			Number => "number"
			Range => "range"
			Color => "color"
			Checkbox => "checkbox"
			Radio => "radio"
			File => "file"
			Submit => "submit"
			Image => "image"
			Reset => "reset"
			Button => "button"
		}

		## Equal kinds render the same input behavior and canonical keyword.
		is_eq : _
	}

	## The three HTML hidden states; UntilFound lets browser search reveal it.
	Hidden : [Shown, Hidden, UntilFound]

	## Encode Boolean presence: false removes this named attribute, true keeps
	## it with empty text. The name itself remains grammar-checked raw input;
	## this helper does not claim every name is an HTML Boolean attribute.
	boolean : Engine.AttrName, Signal(ctx, Bool) -> Attr(ctx)
	boolean = |name, value| Engine.attr_presence(name, value.map(|present| if (present) Present("") else Absent))

	# ------------------------------------------------------------ elements

	## What every element takes beside its children; `{}` for none of it.
	##
	## - `class`: the CSS classes, as a literal or a signal.
	## - `label`: the accessible name (`aria-label`), for an element whose
	##   content does not already name it. Spec `label` and `role` locators
	##   match it.
	## - `attrs`: any other attribute or handler. Give each attribute once:
	##   nothing reports one that repeats a field.
	Props(ctx) := {
		class ?: Signal(ctx, Str),
		label ?: Signal(ctx, Str),
		attrs : List(Attr(ctx)) ?? [],
	}

	## A text node that follows a signal, such as `text(count)`. Among children
	## a literal needs no `text`: write `"Save"` or `"${count} items"`. For a
	## computed `Str`, use `Engine.text`.
	text : Signal(ctx, a) -> Elem(ctx)
		where [a.to_str : a -> Str]
	text = |value| Engine.text_s(value.to_text_signal())

	## A `div`, as `div({ class: "toolbar" }, [...])`.
	div : Props(ctx), List(Elem(ctx)) -> Elem(ctx)
	div = |props, children| Engine.element("div", common(props), children)

	## A region of the page. Its accessible name is required and is not shown:
	## for a visible title, put a heading among the children.
	SectionProps(ctx) := {
		label : Signal(ctx, Str),
		class ?: Signal(ctx, Str),
		attrs : List(Attr(ctx)) ?? [],
	}

	## A named region, as `section({ label: "Team" }, [...])`.
	section : SectionProps(ctx), List(Elem(ctx)) -> Elem(ctx)
	section = |props, children| Engine.element("section", [Html.aria_label(props.label)].concat(optional(props.?class, Engine.class_s)).concat(props.attrs), children)

	## A top-level heading.
	h1 : Props(ctx), List(Elem(ctx)) -> Elem(ctx)
	h1 = |props, children| Engine.element("h1", common(props), children)

	## A second-level heading.
	h2 : Props(ctx), List(Elem(ctx)) -> Elem(ctx)
	h2 = |props, children| Engine.element("h2", common(props), children)

	## A third-level heading.
	h3 : Props(ctx), List(Elem(ctx)) -> Elem(ctx)
	h3 = |props, children| Engine.element("h3", common(props), children)

	## A paragraph, as `p({}, ["${count} items"])`.
	p : Props(ctx), List(Elem(ctx)) -> Elem(ctx)
	p = |props, children| Engine.element("p", common(props), children)

	## A run of text inside a line.
	span : Props(ctx), List(Elem(ctx)) -> Elem(ctx)
	span = |props, children| Engine.element("span", common(props), children)

	## Preformatted text.
	pre : Props(ctx), List(Elem(ctx)) -> Elem(ctx)
	pre = |props, children| Engine.element("pre", common(props), children)

	## An unordered list; its children are usually `li` elements or an `each`.
	ul : Props(ctx), List(Elem(ctx)) -> Elem(ctx)
	ul = |props, children| Engine.element("ul", common(props), children)

	## A list item.
	li : Props(ctx), List(Elem(ctx)) -> Elem(ctx)
	li = |props, children| Engine.element("li", common(props), children)

	## A link's checked destination beside the common props. A literal `href` is
	## checked while compiling; build a computed one with `Web.Link.from_str`.
	LinkProps(ctx) := {
		href : Web.Link,
		class ?: Signal(ctx, Str),
		label ?: Signal(ctx, Str),
		attrs : List(Attr(ctx)) ?? [],
	}

	## A link, as `link({ href: "/guide" }, ["Guide"])`. Following it is ordinary
	## browser navigation. An `href` among `attrs` is a contract error.
	link : LinkProps(ctx), List(Elem(ctx)) -> Elem(ctx)
	link = |props, children| EngineMarkup.checked_link(props.href, optional(props.?label, Html.aria_label).concat(optional(props.?class, Engine.class_s)).concat(props.attrs), children)

	## A caption's control: `for_id` is the `id` of the control it names.
	LabelProps(ctx) := {
		for_id : Signal(ctx, Str),
		class ?: Signal(ctx, Str),
		attrs : List(Attr(ctx)) ?? [],
	}

	## A caption for a control, as `label({ for_id: "format" }, ["Format"])`.
	## Import it qualified: `label` is also a common name for app data.
	label : LabelProps(ctx), List(Elem(ctx)) -> Elem(ctx)
	label = |props, children| Engine.element("label", [Engine.attr_s("for", props.for_id)].concat(optional(props.?class, Engine.class_s)).concat(props.attrs), children)

	## A dialog's controlled state and the handler that accepts browser closes.
	## `on_close` receives the state at dispatch.
	DialogProps(ctx) := {
		label : Signal(ctx, Str),
		open : Signal(ctx, Bool),
		on_close : HandlerOf(ctx, Bool),
		modal : [Modal, NonModal] ?? Modal,
		class ?: Signal(ctx, Str),
		attrs : List(Attr(ctx)) ?? [],
	}

	## A named dialog whose content lives only while open. Native modality
	## supplies focus and inertness.
	dialog : DialogProps(ctx), List(Elem(ctx)) -> Elem(ctx)
	dialog = |props, children| Engine.dialog_element({ label: props.label, open: props.open, on_close: props.on_close, modal: props.modal, attrs: optional(props.?class, Engine.class_s).concat(props.attrs), children })

	## A popover's controlled state, toggle echo and automatic dismissal policy.
	PopoverProps(ctx) := {
		label : Signal(ctx, Str),
		open : Signal(ctx, Bool),
		on_toggle : HandlerOf(ctx, Bool),
		dismiss : [Auto, Manual] ?? Auto,
		class ?: Signal(ctx, Str),
		attrs : List(Attr(ctx)) ?? [],
	}

	## A named div in the browser's popover layer. Its static mode is owned
	## by this helper; use Manual when several unrelated popovers stay shown.
	popover : PopoverProps(ctx), List(Elem(ctx)) -> Elem(ctx)
	popover = |props, children| Engine.popover_element({ label: props.label, open: props.open, on_toggle: props.on_toggle, dismiss: props.dismiss, attrs: optional(props.?class, Engine.class_s).concat(props.attrs), children })

	# ------------------------------------------------------------ controls

	## A button's options. Without a `type` the browser's default applies: a
	## button inside a form submits it, so give `type: Button` to one that
	## should not. Give a `label` to a button that shows only a glyph.
	ButtonProps(ctx) := {
		class ?: Signal(ctx, Str),
		label ?: Signal(ctx, Str),
		type ?: [Button, Submit, Reset],
		disabled ?: Signal(ctx, Bool),
		on_click ?: HandlerOf(ctx, Engine.Click),
		attrs : List(Attr(ctx)) ?? [],
	}

	## A button, as `button({ on_click: save }, ["Save"])`. Its children are
	## what it shows and, without a `label`, its accessible name.
	button : ButtonProps(ctx), List(Elem(ctx)) -> Elem(ctx)
	button = |props, children| Engine.element(
		"button",
		optional(props.?label, Html.aria_label)
			.concat(
				optional(
					props.?type,
					|kind| Engine.attr(
						"type",
						match kind {
							Button => "button"
							Submit => "submit"
							Reset => "reset"
						},
					),
				),
			)
			.concat(optional(props.?class, Engine.class_s))
			.concat(optional(props.?disabled, Html.disabled))
			.concat(props.attrs)
			.concat(optional(props.?on_click, Engine.on_click)),
		children,
	)

	## A form's accessible name and its submit handler. Forms are app-managed:
	## the runtime always prevents the browser's default, so the page never
	## navigates.
	FormProps(ctx) := {
		label : Signal(ctx, Str),
		on_submit ?: Handler(ctx),
		class ?: Signal(ctx, Str),
		attrs : List(Attr(ctx)) ?? [],
	}

	## A named form, as `form({ label: "Sign in", on_submit: sent }, [...])`.
	form : FormProps(ctx), List(Elem(ctx)) -> Elem(ctx)
	form = |props, children| Engine.element("form", [Html.aria_label(props.label)].concat(optional(props.?class, Engine.class_s)).concat(optional(props.?on_submit, Html.on_submit)).concat(props.attrs), children)

	## A one-line box's accessible name, value and handler. `on_input` receives
	## the new text on every `input` event. While the box is focused, the
	## user's draft wins over a differing `value`; it is applied on blur.
	InputProps(ctx) := {
		label : Signal(ctx, Str),
		value : Signal(ctx, Str),
		on_input : Handler(ctx),
		type : InputType ?? Text,
		class ?: Signal(ctx, Str),
		disabled ?: Signal(ctx, Bool),
		attrs : List(Attr(ctx)) ?? [],
	}

	## A one-line box, as `input({ label: "Name", value, on_input })`. With
	## `type: Number` the handler still receives text, which the app parses, so
	## a partial entry like `"-"` is kept rather than rejected.
	input : InputProps(ctx) -> Elem(ctx)
	input = |props| Engine.element("input", [Html.aria_label(props.label), Engine.attr("type", props.type.to_str()), Engine.prop_s(Engine.Prop.value, props.value), Engine.on("input", props.on_input)].concat(optional(props.?class, Engine.class_s)).concat(optional(props.?disabled, Html.disabled)).concat(props.attrs), [])

	## A multi-line box's accessible name, value and handler, which behave as
	## those of `input`.
	TextareaProps(ctx) := {
		label : Signal(ctx, Str),
		value : Signal(ctx, Str),
		on_input : Handler(ctx),
		class ?: Signal(ctx, Str),
		disabled ?: Signal(ctx, Bool),
		attrs : List(Attr(ctx)) ?? [],
	}

	## A multi-line text box; behaves like `input`.
	textarea : TextareaProps(ctx) -> Elem(ctx)
	textarea = |props| Engine.element("textarea", [Html.aria_label(props.label), Engine.prop_s(Engine.Prop.value, props.value), Engine.on("input", props.on_input)].concat(optional(props.?class, Engine.class_s)).concat(optional(props.?disabled, Html.disabled)).concat(props.attrs), [])

	## A checkbox's accessible name and state. `on_change` receives the new
	## checked state.
	CheckboxProps(ctx) := {
		label : Signal(ctx, Str),
		checked : Signal(ctx, Bool),
		on_change : HandlerOf(ctx, Bool),
		class ?: Signal(ctx, Str),
		disabled ?: Signal(ctx, Bool),
		attrs : List(Attr(ctx)) ?? [],
	}

	## A checkbox that follows `checked`.
	checkbox : CheckboxProps(ctx) -> Elem(ctx)
	checkbox = |props| Engine.element("input", [Html.aria_label(props.label), Engine.attr("type", "checkbox"), Engine.prop_s(Engine.Prop.checked, props.checked), Engine.on_checked(props.on_change)].concat(optional(props.?class, Engine.class_s)).concat(optional(props.?disabled, Html.disabled)).concat(props.attrs), [])

	## One radio of the group named `group`, checked while `selected` equals its
	## `value`. `on_change` runs, with the payload `"true"`, when the user picks
	## it.
	RadioProps(ctx) := {
		label : Signal(ctx, Str),
		group : Str,
		value : Str,
		selected : Signal(ctx, Str),
		on_change : Handler(ctx),
		class ?: Signal(ctx, Str),
		disabled ?: Signal(ctx, Bool),
		attrs : List(Attr(ctx)) ?? [],
	}

	## A radio button.
	radio : RadioProps(ctx) -> Elem(ctx)
	radio = |props| {
		value = props.value
		Engine.element("input", [Html.aria_label(props.label), Engine.attr("type", "radio"), Engine.attr("name", props.group), Engine.prop(Engine.Prop.value, value), Engine.prop_s(Engine.Prop.checked, props.selected.map(|current| current == value)), Engine.on("change", props.on_change)].concat(optional(props.?class, Engine.class_s)).concat(optional(props.?disabled, Html.disabled)).concat(props.attrs), [])
	}

	## Stable keys identify choices; labels are the text shown in their options.
	Choices(a) := { key : a -> Str, label : a -> Str }

	## A select's choices and the one shown. `option` says how a choice is keyed
	## and labelled. `on_change` receives the current choice with the picked
	## key, or `NotOffered` if no current choice has it.
	SelectProps(ctx, a) := {
		label : Signal(ctx, Str),
		value : Signal(ctx, a),
		choices : Signal(ctx, Engine.Rows(a)),
		option : Choices(a),
		on_change : HandlerOf(ctx, [Chose(a), NotOffered]),
		class ?: Signal(ctx, Str),
		disabled ?: Signal(ctx, Bool),
		attrs : List(Attr(ctx)) ?? [],
	}

	## A select whose keyed options follow `choices`. Offered choices carry
	## unique keys by construction (`Engine.Rows`). Lookup is linear in choices.
	select : SelectProps(ctx, a) -> Elem(ctx)
		where [a.is_eq : a, a -> Bool]
	select = |props| {
		choices = props.choices
		{ key, label: shown } = props.option
		Engine.element(
			"select",
			[
				Html.aria_label(props.label),
				Engine.prop_s(Engine.Prop.value, props.value.map(key)),
				Engine.on(
					"change",
					props.on_change.from_payload_by(
						choices,
						|offered, picked| match offered.to_list().find_first(|choice| key(choice) == picked) {
							Ok(choice) => Chose(choice)
							Err(_) => NotOffered
						},
					),
				),
			].concat(optional(props.?class, Engine.class_s)).concat(optional(props.?disabled, Html.disabled)).concat(props.attrs),
			[Engine.each(choices, |row| Engine.element("option", [Engine.prop_s(Engine.Prop.value, row.key())], [Engine.text_s(row.field(shown))]))],
		)
	}

	## What a file input lets the user choose.
	##
	## - `selection`: one file at a time (`Single`, the default) or several
	##   (`Multiple`).
	## - `accept`: any file (`Any`, the default), or the browser's list of
	##   types (`Types(".docx,application/pdf")`), which its chooser offers
	##   first. It is a hint to the chooser, not a check: a dropped or pasted
	##   file, or one the user picks with "all files", can be of any type.
	## - `on_files` (`State.set_value`) receives the chosen files as handles.
	FileInputProps(ctx) := {
		label : Signal(ctx, Str),
		on_files : WebEngine.FilesHandler(ctx),
		selection : [Single, Multiple] ?? Single,
		accept : [Any, Types(Str)] ?? Any,
		class ?: Signal(ctx, Str),
		disabled ?: Signal(ctx, Bool),
		attrs : List(Attr(ctx)) ?? [],
	}

	## A file picker, as `file_input({ label: "Document", on_files })`. The
	## browser opens its own chooser when the user activates it.
	file_input : FileInputProps(ctx) -> Elem(ctx)
	file_input = |props| {
		attrs = [Html.aria_label(props.label), Engine.attr("type", "file"), WebEngine.on_files(Change, props.on_files)]
		with_accept = match props.accept {
			Any => attrs
			Types(types) => attrs.append(Engine.attr("accept", types))
		}
		with_selection = match props.selection {
			Single => with_accept
			Multiple => with_accept.append(Engine.attr("multiple", ""))
		}
		Engine.element("input", with_selection.concat(optional(props.?class, Engine.class_s)).concat(optional(props.?disabled, Html.disabled)).concat(props.attrs), [])
	}

	# ---------------------------------------------- attributes and events

	## The three states of `hidden`, following a signal; wrap a fixed one in
	## `Engine.const`.
	hidden : Signal(ctx, Hidden) -> Attr(ctx)
	hidden = |value| Engine.attr_presence("hidden", value.map(hidden_presence))

	## Set a checked destination on a custom link layout. Scheme checking belongs
	## to Web.Link; raw Engine.attr remains available for deliberate raw text.
	href : Web.Link -> Attr(ctx)
	href = |destination| Engine.attr("href", destination.text())

	## Follow an explicitly optional checked destination. Absent removes an
	## earlier href; repeated absence and equal authored text prune normally.
	href_maybe : Signal(ctx, [Absent, Present(Web.Link)]) -> Attr(ctx)
	href_maybe = |destination| Engine.attr_presence(
		"href",
		destination.map(
			|presence| match presence {
				Absent => Absent
				Present(checked) => Present(checked.text())
			},
		),
	)

	## Mark this element as the nearest pointer zone under it. Empty text
	## disables it without removing the element or changing its identity.
	zone : Signal(ctx, Str) -> Attr(ctx)
	zone = |key| Engine.prop_s(Engine.Prop.pointer_zone, key)

	## The accessible name (`aria-label`) of an element built with
	## `Engine.element`; the elements here take it as `label`.
	aria_label : Signal(ctx, Str) -> Attr(ctx)
	aria_label = |name| Engine.attr_s("aria-label", name)

	## Points at the `id` of the element that describes this one (such as an error message).
	aria_describedby : Signal(ctx, Str) -> Attr(ctx)
	aria_describedby = |id| Engine.attr_s("aria-describedby", id)

	## Import bounded plain text from a paste, with the native paste prevented.
	on_paste_text : HandlerOf(ctx, Engine.Paste) -> Attr(ctx)
	on_paste_text = |handler| Engine.on_paste_text(handler)

	## Hear a dialog's native close request; prevention follows browser policy.
	on_cancel : Handler(ctx) -> Attr(ctx)
	on_cancel = |handler| Engine.on("cancel", handler)

	## Follow this element's scroll offsets at the next report drain.
	on_scroll : HandlerOf(ctx, Layout.Scroll) -> Attr(ctx)
	on_scroll = |handler| Engine.on_scroll(handler)

	## Observe the content box; the scope releases its registration on disposal.
	on_size : HandlerOf(ctx, Layout.Size) -> Attr(ctx)
	on_size = |handler| Engine.on_size(handler)

	## Report intersection one screen early when ahead is True.
	SeenProps : Engine.SeenProps

	## Observe visibility with the browser's default intersection threshold.
	on_seen : SeenProps, HandlerOf(ctx, Layout.Seen) -> Attr(ctx)
	on_seen = |props, handler| Engine.on_seen(props, handler)

	## Render Boolean text, including the meaningful ARIA value "false".
	## Use boolean for presence rather than encoding absence as text.
	flag : Engine.AttrName, Signal(ctx, Bool) -> Attr(ctx)
	flag = |name, v| Engine.attr_s(name, v.map(bool_str))

	## An attribute that is `"true"` while the value is true and absent otherwise
	## (such as `aria-invalid`).
	flag_maybe : Engine.AttrName, Signal(ctx, Bool) -> Attr(ctx)
	flag_maybe = |name, v| Engine.attr_presence(name, v.map(|b| if (b) Present("true") else Absent))

	## Make the element a drop target for files: `handler` (`State.set_value`)
	## receives the files dropped on it or a descendant, and the browser does
	## not open them.
	on_drop_files : WebEngine.FilesHandler(ctx) -> Attr(ctx)
	on_drop_files = |h| WebEngine.on_files(Drop, h)

	## `handler` (`State.set_value`) receives the files pasted into the element
	## or a descendant (an image copied from another app, say). A paste that
	## carries no files reaches no handler.
	on_paste_files : WebEngine.FilesHandler(ctx) -> Attr(ctx)
	on_paste_files = |h| WebEngine.on_files(Paste, h)

	## Receive a pointer press without capturing it.
	on_pointer_down : Engine.HandlerOf(ctx, Engine.Pointer) -> Attr(ctx)
	on_pointer_down = |handler| Engine.on_pointer(Down, handler)

	## Receive a pointer press and capture it on this element immediately.
	on_pointer_down_capture : Engine.HandlerOf(ctx, Engine.Pointer) -> Attr(ctx)
	on_pointer_down_capture = |handler| Engine.on_pointer_capture(handler)

	## Receive every pointer move as a separate occurrence.
	on_pointer_move : Engine.HandlerOf(ctx, Engine.Pointer) -> Attr(ctx)
	on_pointer_move = |handler| Engine.on_pointer(Move, handler)

	## Receive only the newest waiting move of each pointer per frame.
	on_pointer_move_paced : Engine.HandlerOf(ctx, Engine.Pointer) -> Attr(ctx)
	on_pointer_move_paced = |handler| Engine.on_pointer_paced(handler)

	## Receive a pointer release, after any earlier waiting paced move.
	on_pointer_up : Engine.HandlerOf(ctx, Engine.Pointer) -> Attr(ctx)
	on_pointer_up = |handler| Engine.on_pointer(Up, handler)

	## Receive browser cancellation so a drag can discard its pending target.
	on_pointer_cancel : Engine.HandlerOf(ctx, Engine.Pointer) -> Attr(ctx)
	on_pointer_cancel = |handler| Engine.on_pointer(Cancel, handler)

	## Parse HTML into a stable wrapper with ordinary attributes and handlers.
	## No escaping, validation or sanitization is performed: the app owns safety.
	## Browser insertion rules apply: nested scripts are ordinarily inert, while
	## inline handlers, custom elements and embedded documents can execute code.
	## Descendants are opaque to the engine and specs and have no engine state,
	## references or requests. Replacement receives no inferred JavaScript cleanup.
	## Equal strings emit nothing. Comparison costs string size; parsing and
	## replacement cost the imported content. Engine updates never traverse it.
	## Pictures refuse this wrapper even when its initial HTML is empty.
	unsafe_html : Engine.Tag, List(Attr(ctx)), Signal(ctx, Str) -> Elem(ctx)
	unsafe_html = |tag, attrs, html| EngineMarkup.unsafe_html(tag, attrs, html)

	## `aria-invalid="true"` while the value is true, absent otherwise.
	aria_invalid : Signal(ctx, Bool) -> Attr(ctx)
	aria_invalid = |v| Html.flag_maybe("aria-invalid", v)

	## Disables the control while the value is true.
	disabled : Signal(ctx, Bool) -> Attr(ctx)
	disabled = |v| Html.boolean("disabled", v)

	## Runs `handler` when the element or a descendant gains focus; the payload
	## is the control's value.
	on_focus : Handler(ctx) -> Attr(ctx)
	on_focus = |h| Engine.on("focus", h)

	## Runs `handler` when the element or a descendant loses focus; the payload
	## is the control's value.
	on_blur : Handler(ctx) -> Attr(ctx)
	on_blur = |h| Engine.on("blur", h)

	## Runs `handler` on every `input` event; the payload is the control's new value.
	on_input : Handler(ctx) -> Attr(ctx)
	on_input = |h| Engine.on("input", h)

	## Runs `handler` on `change`; the payload is `"true"`/`"false"` for a checkbox
	## or radio, otherwise the control's value.
	on_change : Handler(ctx) -> Attr(ctx)
	on_change = |h| Engine.on("change", h)

	## Runs `handler` when the form is submitted. Forms are app-managed: the
	## runtime always prevents the browser's default, so the page never navigates.
	on_submit : Handler(ctx) -> Attr(ctx)
	on_submit = |h| Engine.on("submit", h)

}

common : Html.Props(ctx) -> List(Attr(ctx))
common = |props| optional(props.?label, Html.aria_label).concat(optional(props.?class, Engine.class_s)).concat(props.attrs)

## The attribute of a props field, or none where the caller left it out.
optional : Try(a, [MissingField]), (a -> Attr(ctx)) -> List(Attr(ctx))
optional = |field, attribute| match field {
	Ok(value) => [attribute(value)]
	Err(MissingField) => []
}

bool_str : Bool -> Str
bool_str = |b| if (b) "true" else "false"

## Hidden is an enumeration, so absence and its two keywords stay distinct.
hidden_presence : Html.Hidden -> [Absent, Present(Str)]
hidden_presence = |state| match state {
	Shown => Absent
	Hidden => Present("hidden")
	UntilFound => Present("until-found")
}

## The closed union tracks the parser-owned keyword set exactly. A parser
## update cannot silently add a type the helper does not represent.
expect {
	kinds : List(Html.InputType)
	kinds = [Hidden, Text, Search, Tel, Url, Email, Password, Date, Month, Week, Time, DatetimeLocal, Number, Range, Color, Checkbox, Radio, File, Submit, Image, Reset, Button]
	kinds.map(|kind| kind.to_str()) == Markup.Name.enumerated_values({ namespace: Uri("http://www.w3.org/1999/xhtml"), prefix: Unprefixed, local: "input" }, { attribute: { namespace: NoNamespace, prefix: Unprefixed, local: "type" } })?
}

## Both literal and computed keyword checks fold only ASCII spelling.
expect {
	Html.InputType.from_quote("TeXt")?.to_str() == "text" and
		Html.InputType.from_str("CHECKBOX")?.to_str() == "checkbox" and
			Html.InputType.from_quote("chekbox") == Err(BadQuotedBytes("\"chekbox\" is not an input type; did you mean \"checkbox\"?")) and
				Html.InputType.from_str("unknown").is_err() and
					hidden_presence(Shown) == Absent and hidden_presence(Hidden) == Present("hidden") and hidden_presence(UntilFound) == Present("until-found")
}
