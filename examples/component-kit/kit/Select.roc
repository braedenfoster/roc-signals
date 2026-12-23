import pf.Engine exposing [Attr, Elem, HandlerOf, Signal]
import pf.Html
import Cn
import Field

## A native select inside a `Field`, over a fixed list of typed options.
## An option's `to_str` is both its text and its key, so no two may agree. For
## options that change while the app runs, use `Html.select`.
Select := [].{
	Props(ctx, a) := {
		field : Field.Control(ctx),
		value : Signal(ctx, a),
		options : List(a),
		on_change : HandlerOf(ctx, a),
		class : Signal(ctx, Str) ?? "",
		attrs : List(Attr(ctx)) ?? [],
		disabled ?: Signal(ctx, Bool),
	}

	view : Props(ctx, a) -> Elem(ctx)
		where [a.is_eq : a, a -> Bool, a.to_str : a -> Str]
	view = |props| Html.select({
		label: props.field.label,
		value: props.value,
		choices: Engine.const(Engine.Rows.distinct(props.options, |option| option.to_str())),
		option: { key: |option| option.to_str(), label: |option| option.to_str() },
		# The options never change, so nothing the browser offers is missing
		# from them; a pick from outside the list leaves the value as it was.
		on_change: props.on_change.from_payload_by(
			props.value,
			|current, picked| match picked {
				Chose(option) => option
				NotOffered => current
			},
		),
		attrs: [Cn.class("kit-select", props.class)].concat(props.field.attrs()).concat(Cn.disabled(props.?disabled)).concat(props.attrs),
	})
}
