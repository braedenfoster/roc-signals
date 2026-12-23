import pf.Engine exposing [Attr, Elem, Signal]
import pf.Html
import Cn

## A short status label.
Badge := [].{
	Variant := [Default, Secondary, Destructive, Outline]

	Props(ctx) := {
		variant : Variant ?? Default,
		class : Signal(ctx, Str) ?? "",
		attrs : List(Attr(ctx)) ?? [],
	}

	## A badge, as `Badge.view({ variant: Secondary }, ["Draft"])`.
	view : Props(ctx), List(Elem(ctx)) -> Elem(ctx)
	view = |props, children| {
		look = match props.variant {
			Default => "kit-badge kit-badge-default"
			Secondary => "kit-badge kit-badge-secondary"
			Destructive => "kit-badge kit-badge-destructive"
			Outline => "kit-badge kit-badge-outline"
		}
		Html.span({ attrs: [Cn.class(look, props.class)].concat(props.attrs) }, children)
	}
}
