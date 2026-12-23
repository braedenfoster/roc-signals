import pf.Engine exposing [Attr, Elem, HandlerOf, Signal]
import pf.Html
import Cn

## Tabs over a value type of the app's own. Arrow keys, Home and End move
## between the enabled tabs and take focus with them.
Tabs := [].{

	## One tab: its value, its label and the panel it shows. The panel is a
	## function because only the chosen one is built.
	Tab(ctx, v) := {
		value : v,
		label : Str,
		disabled : Bool ?? False,
		panel : () -> Elem(ctx),
	}

	Props(ctx, v) := {
		## Unique on the page: focus references and ids are built from it. In a
		## row of a list, include the row's key.
		name : Signal(ctx, Str),
		label : Signal(ctx, Str),
		value : Signal(ctx, v),
		on_change : HandlerOf(ctx, v),
		variant : [Default, Line] ?? Default,
		class : Signal(ctx, Str) ?? "",
		attrs : List(Attr(ctx)) ?? [],
	}

	## Tabs, as `Tabs.view({ name, label, value, on_change }, [{ value, label, panel }])`.
	view : Props(ctx, v), List(Tab(ctx, v)) -> Elem(ctx)
		where [v.is_eq : v, v -> Bool]
	view = |props, tabs| {
		label_of = |value| match tabs.find_first(|tab| tab.value == value) {
			Ok(tab) => tab.label
			Err(_) => ""
		}
		Engine.element(
			"div",
			[Cn.class("kit-tabs", props.class)].concat(props.attrs),
			[
				strip(props, tabs),
				Engine.element(
					"div",
					[Engine.attr_s("id", panel_id(props.name)), Engine.attr("role", "tabpanel"), Html.aria_label(props.value.map(label_of))],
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

	## Where a key moves from the tab at `from`: along the enabled tabs,
	## wrapping at both ends.
	Move := [Next, Previous, First, Last]

	target : { enabled : List(U64), from : U64, move : Move } -> U64
	target = |{ enabled, from, move }| {
		first = enabled.first() ?? from
		last = enabled.last() ?? from
		match move {
			First => first
			Last => last
			Next => enabled.find_first(|index| index > from) ?? first
			Previous => enabled.keep_if(|index| index < from).last() ?? last
		}
	}
}

panel_id : Signal(ctx, Str) -> Signal(ctx, Str)
panel_id = |name| "${name}-panel"

tab_ref : Str, U64 -> Str
tab_ref = |name, index| "${name}-tab-${index.to_str()}"

keymap : Engine.Keymap
keymap = Engine.Keymap.prevent(["ArrowRight", "ArrowLeft", "Home", "End"].map(Engine.Chord.plain))

move_of : Engine.Key -> Tabs.Move
move_of = |key| match key.key {
	"ArrowRight" => Next
	"ArrowLeft" => Previous
	"Home" => First
	_ => Last
}

## The row of triggers. A key handler cannot move focus, so it posts the
## reference to focus in the turn that changes the tab, and `on_post` sends
## it. A tab changed from outside posts nothing and takes no focus.
strip : Tabs.Props(ctx, v), List(Tabs.Tab(ctx, v)) -> Elem(ctx)
	where [v.is_eq : v, v -> Bool]
strip = |props, tabs| {
	enabled = tabs.map_with_index(|tab, index| { tab, index }).keep_if(|held| !held.tab.disabled).map(|held| held.index)
	look = match props.variant {
		Default => "kit-tabs-list"
		Line => "kit-tabs-list kit-tabs-list-line"
	}
	Engine.state(
		Engine.outbox({}),
		|moved| Engine.element(
			"div",
			[Engine.attr("role", "tablist"), Html.aria_label(props.label.lift()), Engine.class(look)],
			tabs.map_with_index(
				|tab, index| {
					chosen = props.value.lift().map(|value| value == tab.value)
					value_at = |at| (tabs.get(at) ?? tab).value
					land = |key| Tabs.target({ enabled, from: index, move: move_of(key) })
					Engine.element(
						"button",
						[
							Engine.attr("type", "button"),
							Engine.attr("role", "tab"),
							Engine.attr_s("aria-controls", panel_id(props.name.lift())),
							Html.flag("aria-selected", chosen),
							Engine.attr_s("tabindex", chosen.map(|on| if (on) "0" else "-1")),
							Engine.class("kit-tabs-trigger"),
							Engine.ref_s(props.name.lift().map(|name| tab_ref(name, index))),
							Engine.on_click(props.on_change.lift().from_payload_by(Engine.const({}), |_, _| tab.value)),
							Engine.on_key(
								{ keymap: Engine.const(keymap) },
								props.on_change.lift().from_payload_by(Engine.const({}), |_, key| value_at(land(key)))
									.also(moved.set_value_by(props.name.lift(), |box, name, key| box.post(tab_ref(name, land(key))))),
							),
						].concat(if (tab.disabled) [Engine.attr("disabled", "")] else []),
						[Engine.text(tab.label)],
					)
				},
			).append(Engine.on_post(moved.signal(), |name| [Engine.command(Focus(name))], Engine.ignore({}))),
		),
	)
}

expect Tabs.target({ enabled: [0, 2, 3], from: 0, move: Next }) == 2
expect Tabs.target({ enabled: [0, 2, 3], from: 3, move: Next }) == 0
expect Tabs.target({ enabled: [0, 2, 3], from: 0, move: Previous }) == 3
expect Tabs.target({ enabled: [0, 2, 3], from: 3, move: Previous }) == 2
expect Tabs.target({ enabled: [0, 2, 3], from: 2, move: Last }) == 3
