import pf.Engine exposing [Attr, Elem, Handler, Signal]
import pf.Html
import Cn
import Field

## A one-line text box inside a `Field`.
Input := [].{
	Props(ctx) := {
		field : Field.Control(ctx),
		value : Signal(ctx, Str),
		on_input : Handler(ctx),
		type : Html.InputType ?? Text,
		placeholder : Signal(ctx, Str) ?? "",
		class : Signal(ctx, Str) ?? "",
		attrs : List(Attr(ctx)) ?? [],
		disabled ?: Signal(ctx, Bool),
	}

	view : Props(ctx) -> Elem(ctx)
	view = |props| Html.input({
		label: props.field.label,
		type: props.type,
		value: props.value,
		on_input: props.on_input,
		attrs: [Cn.class("kit-input", props.class), Engine.attr_s("placeholder", props.placeholder)]
			.concat(props.field.attrs())
			.concat(Cn.disabled(props.?disabled))
			.concat(props.attrs),
	})
}
