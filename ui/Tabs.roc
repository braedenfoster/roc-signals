import engine.Engine exposing [Attr, Elem, HandlerOf, Signal]
import RovingFocus
import SingleSelection

## Tabs without a look: a list of tabs, and one panel for the selected tab.
Tabs := [].{
	Tab(v) := { value : v, label : Str, disabled : Bool ?? False }

	Props(ctx, v) := {
		## Unique on the page. The list has it, and other ids are built from it.
		id : Signal(ctx, Str),
		label : Signal(ctx, Str),
		value : Signal(ctx, v),

		## Can receive the value it already has, when focus lands on a
		## disabled tab.
		on_change : HandlerOf(ctx, v),
		orientation : [Horizontal, Vertical] ?? Horizontal,
	}

	## Put each item's `attrs` on a button.
	Parts(ctx, v) : { root : RovingFocus.Root(ctx), items : List({ tab : Tab(v), selected : Signal(ctx, Bool), attrs : List(Attr(ctx)) }) }

	## Arrow keys select as they move. They reach a disabled tab, so people can
	## find it, and do not select it.
	list : Props(ctx, v), List(Tab(v)), (Parts(RovingFocus.Inside(ctx), v) -> Elem(RovingFocus.Inside(ctx))) -> Elem(ctx)
		where [v.is_eq : v, v -> Bool]
	list = |props, tabs, render| {
		(orientation, direction) = match props.orientation {
			Horizontal => (RovingFocus.Orientation.Horizontal, "horizontal")
			Vertical => (RovingFocus.Orientation.Vertical, "vertical")
		}
		SingleSelection.view(
			{ id: props.id, value: props.value, on_change: props.on_change, orientation, items: tabs.map(|tab| { value: tab.value, focusable: True, disabled: tab.disabled }) },
			|{ root, items }| render({
				root: |tag, attrs, children| root(
					tag,
					[Engine.attr("role", "tablist"), Engine.attr_s("id", RovingFocus.outside(props.id)), Engine.attr_s("aria-label", RovingFocus.outside(props.label)), Engine.attr("aria-orientation", direction)].concat(attrs),
					children,
				),
				items: tabs.map2(
					items,
					|tab, item| {
						tab,
						selected: item.is_value,
						attrs: [Engine.attr("role", "tab"), Engine.attr_s("aria-selected", item.is_value.map(|on| if (on) "true" else "false")), Engine.attr_s("aria-controls", panel_id(RovingFocus.outside(props.id)))]
							.concat(if (tab.disabled) [Engine.attr("aria-disabled", "true")] else [])
							.concat(item.attrs),
					},
				),
			}),
		)
	}

	## The attributes of the panel.
	panel : Props(ctx, v), List(Tab(v)) -> List(Attr(ctx))
		where [v.is_eq : v, v -> Bool]
	panel = |props, tabs| [
		Engine.attr("role", "tabpanel"),
		Engine.attr_s("id", panel_id(props.id)),
		Engine.attr_s("aria-label", props.value.map(|value| tabs.find_first(|tab| tab.value == value).map_ok(|tab| tab.label) ?? "")),
	]

	## Use an outside signal or handler inside `render`.
	outside : a -> b
		where [a.lift : a -> c, c.lift : c -> b]
	outside = |value| RovingFocus.outside(value)
}

panel_id : Signal(ctx, Str) -> Signal(ctx, Str)
panel_id = |id| "${id}-panel"
