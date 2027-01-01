import pf.Engine exposing [Elem]
import pf.Html
import ui.RadioGroup as Base

## One choice from a short list, with every option in view under a caption.
RadioGroup := [].{

	## A radio group, as `RadioGroup.view({ id, label, value, on_change }, [{ value, label }])`.
	view : Base.Props(ctx, v), List(Base.Radio(v)) -> Elem(ctx)
		where [v.is_eq : v, v -> Bool]
	view = |props, radios| Html.div(
		{ class: "kit-radio-field" },
		[
			Html.span({ class: "kit-field-label" }, [Html.text(props.label)]),
			Base.view(
				props,
				radios,
				|{ root, items }| root(
					"div",
					[Engine.class("kit-radio-group")],
					items.map(
						|item| Html.button(
							{ class: "kit-radio", type: Button, attrs: item.attrs },
							[Html.span({ class: "kit-radio-dot" }, []), Engine.text(item.radio.label)],
						),
					),
				),
			),
		],
	)
}
