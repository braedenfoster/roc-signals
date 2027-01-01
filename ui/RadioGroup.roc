import engine.Engine exposing [Attr, Elem, HandlerOf, In, Signal]
import RovingFocus
import SingleSelection

## A radio group without a look.
RadioGroup := [].{
	Radio(v) := { value : v, label : Str, disabled : Bool ?? False }

	Props(ctx, v) := {
		## Unique on the page. The root has it.
		id : Signal(ctx, Str),
		label : Signal(ctx, Str),
		value : Signal(ctx, v),

		## Can receive the value it already has, when Enter is pressed.
		on_change : HandlerOf(ctx, v),
	}

	## Put each item's `attrs` on a button.
	Parts(ctx, v) : { root : RovingFocus.Root(ctx), items : List({ radio : Radio(v), checked : Signal(ctx, Bool), attrs : List(Attr(ctx)) }) }

	## Arrow keys check as they move, and skip disabled radios.
	view : Props(ctx, v), List(Radio(v)), (Parts(In(ctx, RovingFocus.Focus), v) -> Elem(In(ctx, RovingFocus.Focus))) -> Elem(ctx)
		where [v.is_eq : v, v -> Bool]
	view = |props, radios, render| SingleSelection.view(
		{ id: props.id, value: props.value, on_change: props.on_change, orientation: Both, items: radios.map(|radio| { value: radio.value, focusable: !radio.disabled, disabled: radio.disabled }) },
		|{ root, items }| render({
			root: |tag, attrs, children| root(
				tag,
				[
					Engine.attr("role", "radiogroup"),
					Engine.attr_s("id", props.id.lift()),
					Engine.attr_s("aria-label", props.label.lift()),
					# A radio is a button here, so Enter would check it. This keeps the value instead.
					Engine.on_key({ keymap: Engine.const(Engine.Keymap.prevent([Engine.Chord.plain("Enter")])) }, props.on_change.lift().from_payload_by(props.value.lift(), |now, _| now)),
				].concat(attrs),
				children,
			),
			items: radios.map2(
				items,
				|radio, item| {
					radio,
					checked: item.is_value,
					attrs: [Engine.attr("role", "radio"), Engine.attr_s("aria-checked", item.is_value.map(|on| if (on) "true" else "false"))]
						.concat(if (radio.disabled) [Engine.attr("disabled", "")] else [])
						.concat(item.attrs),
				},
			),
		}),
	)

	## Use an outside signal or handler inside `render`.
	outside : a -> b
		where [a.lift : a -> b]
	outside = |value| value.lift()
}
