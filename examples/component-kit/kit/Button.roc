import pf.Engine exposing [Attr, Elem, HandlerOf, Signal]
import pf.Html
import Cn

## A button with a look and a size.
Button := [].{
	Variant := [Default, Destructive, Outline, Secondary, Ghost, Link]

	Size := [Default, Xs, Sm, Lg, Icon]

	Props(ctx) := {
		variant : Variant ?? Default,
		size : Size ?? Default,

		## A button does not submit its form unless it says so.
		type : [Button, Submit, Reset] ?? Button,
		class : Signal(ctx, Str) ?? "",
		attrs : List(Attr(ctx)) ?? [],

		## The accessible name, for a button that shows only an icon.
		label ?: Signal(ctx, Str),
		disabled ?: Signal(ctx, Bool),
		on_click ?: HandlerOf(ctx, Engine.Click),
	}

	## A button, as `Button.view({ variant: Outline, on_click }, ["Reset"])`.
	view : Props(ctx), List(Elem(ctx)) -> Elem(ctx)
	view = |props, children| {
		named = match props.?label {
			Ok(label) => [Html.aria_label(label)]
			Err(MissingField) => []
		}
		clicked = match props.?on_click {
			Ok(handler) => [Engine.on_click(handler)]
			Err(MissingField) => []
		}
		own = [Cn.class(Button.class(props.variant, props.size), props.class)]
		Html.button({ type: props.type, attrs: own.concat(named).concat(Cn.disabled(props.?disabled)).concat(clicked).concat(props.attrs) }, children)
	}

	## The look alone, for a link that should look like a button:
	## `Html.link({ href: "/plans", class: Engine.const(Button.class(Outline, Sm)) }, ["Plans"])`.
	class : Variant, Size -> Str
	class = |variant, size| {
		look = match variant {
			Default => "kit-button-default"
			Destructive => "kit-button-destructive"
			Outline => "kit-button-outline"
			Secondary => "kit-button-secondary"
			Ghost => "kit-button-ghost"
			Link => "kit-button-link"
		}
		scale = match size {
			Default => "kit-button-md"
			Xs => "kit-button-xs"
			Sm => "kit-button-sm"
			Lg => "kit-button-lg"
			Icon => "kit-button-icon"
		}
		"kit-button ${look} ${scale}"
	}
}

expect Button.class(Outline, Sm) == "kit-button kit-button-outline kit-button-sm"
