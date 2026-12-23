import pf.Engine exposing [Attr, Elem, Signal]
import pf.Html
import Cn

## A labelled control with its help text and its error.
Field := [].{
	Validity : [Valid, Invalid(Str)]

	## What a control must know of the field around it. `view` hands it to the
	## function that builds the control, so the label, the messages and the
	## control cannot name different ids.
	Control(ctx) := { id : Signal(ctx, Str), label : Signal(ctx, Str), invalid : Signal(ctx, Bool), described_by : Signal(ctx, Str) }.{

		## The attributes any control in a field carries, for a control of your
		## own beside `Input` and `Select`.
		attrs : Control(ctx) -> List(Attr(ctx))
		attrs = |control| [
			Engine.attr_s("id", control.id),
			Html.aria_describedby(control.described_by),
			Html.aria_invalid(control.invalid),
		]
	}

	Props(ctx) := {
		## Unique on the page. In a row of a list, include the row's key:
		## `"role-${row.key()}"`.
		id : Signal(ctx, Str),
		label : Signal(ctx, Str),
		description ?: Signal(ctx, Str),
		validity : Signal(ctx, Validity) ?? Engine.const(Valid),
		class : Signal(ctx, Str) ?? "",
		attrs : List(Attr(ctx)) ?? [],
	}

	## A field around one control:
	## `Field.view({ id: "name", label: "Name" }, |field| Input.view({ field, value, on_input }))`.
	view : Props(ctx), (Control(ctx) -> Elem(ctx)) -> Elem(ctx)
	view = |props, control| {
		invalid = props.validity.map(|validity| validity != Valid)
		message = props.validity.map(
			|validity| match validity {
				Valid => ""
				Invalid(reason) => reason
			},
		)
		description_id = "${props.id}-description"
		error_id = "${props.id}-error"
		help = match props.?description {
			Ok(description) => [Html.p({ class: "kit-field-description", attrs: [Engine.attr_s("id", description_id)] }, [Html.text(description)])]
			Err(MissingField) => []
		}
		described_by = if (help.is_empty()) error_id else "${description_id} ${error_id}"
		caption = Html.label({ for_id: props.id, class: "kit-field-label" }, [Html.text(props.label)])
		# The error's place in the page is always there, so a screen reader
		# announces a message that appears in it.
		error = Html.p({ class: "kit-field-error", attrs: [Engine.attr_s("id", error_id), Engine.attr("role", "alert")] }, [Html.text(message)])
		Html.div(
			{ attrs: [Cn.class("kit-field", props.class)].concat(props.attrs) },
			[caption, control(Control.{ id: props.id, label: props.label, invalid, described_by })].concat(help).append(error),
		)
	}
}
