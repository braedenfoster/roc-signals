import pf.Engine exposing [Attr, Elem, Signal]
import Cn

## A bordered surface and its parts. Each part is an ordinary function, so a
## card is put together by nesting and any part can be left out.
Card := [].{
	Props(ctx) := {
		class : Signal(ctx, Str) ?? "",
		attrs : List(Attr(ctx)) ?? [],
	}

	view : Props(ctx), List(Elem(ctx)) -> Elem(ctx)
	view = |props, children| part("div", "kit-card", props, children)

	header : Props(ctx), List(Elem(ctx)) -> Elem(ctx)
	header = |props, children| part("div", "kit-card-header", props, children)

	## The card's heading, an `h2`.
	title : Props(ctx), List(Elem(ctx)) -> Elem(ctx)
	title = |props, children| part("h2", "kit-card-title", props, children)

	description : Props(ctx), List(Elem(ctx)) -> Elem(ctx)
	description = |props, children| part("p", "kit-card-description", props, children)

	## Sits at the end of the header, beside the title and description.
	action : Props(ctx), List(Elem(ctx)) -> Elem(ctx)
	action = |props, children| part("div", "kit-card-action", props, children)

	content : Props(ctx), List(Elem(ctx)) -> Elem(ctx)
	content = |props, children| part("div", "kit-card-content", props, children)

	footer : Props(ctx), List(Elem(ctx)) -> Elem(ctx)
	footer = |props, children| part("div", "kit-card-footer", props, children)
}

part : Engine.Tag, Str, Card.Props(ctx), List(Elem(ctx)) -> Elem(ctx)
part = |tag, own, props, children| Engine.element(tag, [Cn.class(own, props.class)].concat(props.attrs), children)
