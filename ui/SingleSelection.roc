import engine.Engine exposing [Attr, Elem, HandlerOf, Signal]
import RovingFocus

## One value out of a fixed list, where moving focus moves the value too.
SingleSelection := [].{
	Item(v) : { value : v, focusable : Bool, disabled : Bool }

	Props(ctx, v) : {
		id : Signal(ctx, Str),
		value : Signal(ctx, v),
		on_change : HandlerOf(ctx, v),
		orientation : RovingFocus.Orientation,
		items : List(Item(v)),
	}

	Parts(ctx) : { root : RovingFocus.Root(ctx), items : List({ is_value : Signal(ctx, Bool), attrs : List(Attr(ctx)) }) }

	## Focus can land on an item that is disabled; the value then stays.
	view : Props(ctx, v), (Parts(RovingFocus.Inside(ctx)) -> Elem(RovingFocus.Inside(ctx))) -> Elem(ctx)
		where [v.is_eq : v, v -> Bool]
	view = |props, render| {
		at = props.value.map(
			|value| match props.items.map_with_index(|item, index| { item, index }).find_first(|held| held.item.value == value) {
				Ok(held) => At(held.index)
				Err(_) => Nowhere
			},
		)
		on_move = props.on_change.from_payload_by(props.value, |now, index| SingleSelection.landed(props.items, now, index))
		RovingFocus.view(
			{ id: props.id, orientation: props.orientation, focusable: props.items.map(|item| item.focusable), selection: Follows({ at, on_move }) },
			|roving| render({
				root: roving.root,
				items: props.items.map_with_index(
					|item, index| {
						use = if (item.disabled) [] else [Engine.on_click(RovingFocus.outside(props.on_change).from_payload_by(Engine.const({}), |_, _| item.value))]
						{ is_value: RovingFocus.outside(props.value).map(|value| value == item.value), attrs: use.concat(roving.items.get(index) ?? []) }
					},
				),
			}),
		)
	}

	## The value after focus lands on the item at `index`.
	landed : List(Item(v)), v, U64 -> v
	landed = |items, now, index| match items.get(index) {
		Ok(item) => if (item.disabled) now else item.value
		Err(_) => now
	}
}

expect SingleSelection.landed([{ value: "a", focusable: True, disabled: False }, { value: "b", focusable: True, disabled: True }], "a", 1) == "a"
expect SingleSelection.landed([{ value: "a", focusable: True, disabled: False }, { value: "b", focusable: True, disabled: False }], "a", 1) == "b"
