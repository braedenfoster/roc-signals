import pf.Engine exposing [Attr, Elem, Handler, HandlerOf, Signal]
import pf.Html
import ui.Menu
import ui.RadioGroup
import ui.Tabs
import ui.Toolbar

## A component library with a look and markup of its own: black rules, yellow
## and a fixed-width face. Its keys, focus and ARIA states come from `ui`.
## Each control names itself, so a screen reader does not read its numbers and
## marks.
Slab := [].{

	## Tabs, drawn as a numbered side list beside the page they open.
	pages : Tabs.Props(ctx, v), List(Tabs.Tab(v)), (v -> Elem(ctx)) -> Elem(ctx)
		where [v.is_eq : v, v -> Bool]
	pages = |props, tabs, page| Html.div(
		{ class: "slab-split" },
		[
			Tabs.list(
				{ ..props, orientation: Vertical },
				tabs,
				|{ root, items }| root(
					"div",
					[Engine.class("slab-pages")],
					items.map_with_index(
						|item, index| Html.button(
							{ class: item.selected.map(|on| if (on) "slab-entry slab-entry-on" else "slab-entry"), label: Engine.const(item.tab.label), type: Button, attrs: item.attrs },
							[Html.span({ class: "slab-number" }, [Engine.text("0${(index + 1).to_str()}")]), Engine.text(item.tab.label)],
						),
					),
				),
			),
			Html.section({ label: props.label, class: "slab-page", attrs: [] }, [Html.div({ attrs: Tabs.panel(props, tabs) }, [Engine.switch(props.value, tabs.map(|tab| tab.value), page)])]),
		],
	)

	## A radio group, drawn as cards. `detail` fills the body of each.
	cards : RadioGroup.Props(ctx, v), List(RadioGroup.Radio(v)), (v -> Str) -> Elem(ctx)
		where [v.is_eq : v, v -> Bool]
	cards = |props, radios, detail| RadioGroup.view(
		props,
		radios,
		|{ root, items }| root(
			"div",
			[Engine.class("slab-cards")],
			items.map(
				|item| Html.button(
					{ class: "slab-card", label: Engine.const("${item.radio.label}, ${detail(item.radio.value)}"), type: Button, attrs: item.attrs },
					[
						Html.span({ class: "slab-card-title" }, [Engine.text(item.radio.label)]),
						Html.span({}, [Engine.text(detail(item.radio.value))]),
						Html.span({ class: "slab-mark" }, [Engine.text_s(item.checked.map(|on| if (on) "CHOSEN" else ""))]),
					],
				),
			),
		),
	)

	## A menu, drawn as a full-width drawer of numbered orders.
	orders : Menu.Props(ctx), List(Menu.Action(ctx)) -> Elem(ctx)
	orders = |props, actions| Menu.view(
		props,
		actions,
		|{ label, trigger, content, items, open }| Html.div(
			{ class: "slab-orders" },
			[
				Html.button({ class: "slab-order-trigger", label, type: Button, attrs: trigger }, [Engine.text_s(label), Engine.text_s(open.map(|on| if (on) " [-]" else " [+]"))]),
				content(
					[Engine.class("slab-drawer")],
					items.map_with_index(
						|item, index| Html.button(
							{ class: "slab-order", label: Engine.const(item.label), type: Button, attrs: item.attrs },
							[Engine.text(item.label), Html.span({ class: "slab-number" }, [Engine.text("#${(index + 1).to_str()}")])],
						),
					),
				),
			],
		),
	)

	## A toolbar, drawn as one row of joined black buttons.
	tools : Toolbar.Props(ctx), List(Toolbar.Action(ctx)) -> Elem(ctx)
	tools = |props, actions| Toolbar.view(
		props,
		actions,
		|{ root, items }| root(
			"div",
			[Engine.class("slab-tools")],
			items.map(|item| Html.button({ class: "slab-tool", type: Button, attrs: item.attrs }, [Engine.text(item.label)])),
		),
	)

	ButtonProps(ctx) := { label : Signal(ctx, Str), class : Str ?? "", on_click ?: HandlerOf(ctx, Engine.Click), attrs : List(Attr(ctx)) ?? [] }

	## A small square button that shows a sign. `label` says what it does.
	button : ButtonProps(ctx), List(Elem(ctx)) -> Elem(ctx)
	button = |props, children| Html.button(
		{
			class: Engine.const("slab-button ${props.class}"),
			label: props.label,
			type: Button,
			attrs: match props.?on_click {
				Ok(handler) => [Engine.on_click(handler)].concat(props.attrs)
				Err(_) => props.attrs
			},
		},
		children,
	)

	TextBoxProps(ctx) := { label : Signal(ctx, Str), value : Signal(ctx, Str), on_input : Handler(ctx), attrs : List(Attr(ctx)) ?? [] }

	## Text that fills the space it is in.
	text_box : TextBoxProps(ctx) -> Elem(ctx)
	text_box = |props| Html.textarea({ class: "slab-text", label: props.label, value: props.value, on_input: props.on_input, attrs: props.attrs })
}
