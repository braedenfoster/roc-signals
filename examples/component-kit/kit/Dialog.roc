import pf.Engine exposing [Attr, Elem, HandlerOf, Signal]
import pf.Html
import Button
import Cn

## A modal dialog. The app holds whether it is open; Escape, the corner
## button and any button made with `closing` all go through `on_close`.
Dialog := [].{
	Props(ctx) := {
		## Shown as the heading, and the dialog's accessible name.
		title : Signal(ctx, Str),
		description ?: Signal(ctx, Str),
		open : Signal(ctx, Bool),

		## Receives the state to store: `False` when the user closes it.
		on_close : HandlerOf(ctx, Bool),
		class : Signal(ctx, Str) ?? "",
		attrs : List(Attr(ctx)) ?? [],
	}

	## A dialog, as `Dialog.view({ title, open, on_close }, [Dialog.footer([...])])`.
	view : Props(ctx), List(Elem(ctx)) -> Elem(ctx)
	view = |props, children| {
		help = match props.?description {
			Ok(description) => [Html.p({ class: "kit-dialog-description" }, [Html.text(description)])]
			Err(MissingField) => []
		}
		header = Html.div({ class: "kit-dialog-header" }, [Html.h2({ class: "kit-dialog-title" }, [Html.text(props.title)])].concat(help))
		corner = Button.view({ variant: Ghost, size: Icon, label: "Close", class: "kit-dialog-corner", on_click: Dialog.closing(props.on_close) }, ["×"])
		Html.dialog(
			{ label: props.title, open: props.open, on_close: props.on_close, attrs: [Cn.class("kit-dialog", props.class)].concat(props.attrs) },
			[header].concat(children).append(corner),
		)
	}

	## The row of buttons that ends a dialog.
	footer : List(Elem(ctx)) -> Elem(ctx)
	footer = |children| Html.div({ class: "kit-dialog-footer" }, children)

	## A dialog's `on_close` as a click handler, for its Cancel button.
	closing : HandlerOf(ctx, Bool) -> HandlerOf(ctx, Engine.Click)
	closing = |on_close| on_close.from_payload_by(Engine.const({}), |_, _| False)
}
