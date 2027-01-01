import pf.Engine exposing [Attr, Elem, HandlerOf, Signal]
import pf.Html
import ui.Tabs as Base
import Cn

## Tabs over a value type of the app's own. Arrow keys, Home and End select
## as they move. They reach a disabled tab without selecting it.
Tabs := [].{

	## One tab: its value, its label and the panel it shows. The panel is a
	## function because only the selected one is built.
	Tab(ctx, v) := {
		value : v,
		label : Str,
		disabled : Bool ?? False,
		panel : () -> Elem(ctx),
	}

	Props(ctx, v) := {
		## Unique on the page. In a row of a list, include the row's key.
		id : Signal(ctx, Str),
		label : Signal(ctx, Str),
		value : Signal(ctx, v),
		on_change : HandlerOf(ctx, v),
		variant : [Default, Line] ?? Default,
		class : Signal(ctx, Str) ?? "",
		attrs : List(Attr(ctx)) ?? [],
	}

	## Tabs, as `Tabs.view({ id, label, value, on_change }, [{ value, label, panel }])`.
	view : Props(ctx, v), List(Tab(ctx, v)) -> Elem(ctx)
		where [v.is_eq : v, v -> Bool]
	view = |props, tabs| {
		base = Base.Props.{ id: props.id, label: props.label, value: props.value, on_change: props.on_change }
		bare = tabs.map(|tab| Base.Tab.{ value: tab.value, label: tab.label, disabled: tab.disabled })
		look = match props.variant {
			Default => "kit-tabs-list"
			Line => "kit-tabs-list kit-tabs-list-line"
		}
		Engine.element(
			"div",
			[Cn.class("kit-tabs", props.class)].concat(props.attrs),
			[
				Base.list(
					base,
					bare,
					|{ root, items }| root(
						"div",
						[Engine.class(look)],
						items.map(|item| Html.button({ class: "kit-tabs-trigger", type: Button, attrs: item.attrs }, [Engine.text(item.tab.label)])),
					),
				),
				Html.div(
					{ attrs: Base.panel(base, bare) },
					[
						Engine.switch(
							props.value,
							tabs.map(|tab| tab.value),
							|value| match tabs.find_first(|tab| tab.value == value) {
								Ok(tab) => (tab.panel)()
								Err(_) => ""
							},
						),
					],
				),
			],
		)
	}
}
