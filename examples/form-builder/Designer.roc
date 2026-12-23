import pf.Engine exposing [Cell, Elem, Signal, State, ViewRow]
import pf.Html
import Form
import Schema

## The field designer owns editing and deletion decisions over the cells
## it is handed. Each row keeps its Settings dialog's open state locally.
Designer := [].{

	## A deletion being considered, kept at page lifetime rather than in a row.
	Confirm :: [Idle, Deleting(U64)].{

		## Whether there is no field awaiting confirmation.
		is_idle : Confirm -> Bool
		is_idle = |choice| match choice {
			Idle => True
			Deleting(_) => False
		}
	}

	## No deletion has been requested.
	idle : Confirm
	idle = Idle

	## The schema and the two cells used by the page-level confirmation.
	Props(st) := {
		fields : Cell(st, Schema.Fields),
		confirm : Cell(st, Confirm),
		focus : Cell(st, Engine.Outbox(Str)),
	}

	## Ask before deleting a field; its definition is untouched until confirmed.
	requested : Cell(st, Confirm), U64 -> List(Engine.Write(st))
	requested = |confirm, key| [confirm.set(Deleting(key))]

	## Keep the field and dismiss its confirmation.
	kept : Cell(st, Confirm) -> List(Engine.Write(st))
	kept = |confirm| [confirm.set(Idle)]

	## Delete the chosen row, clear the pending choice and focus the toolbar
	## together, because the element that opened the dialog is about to leave.
	confirmed : Props(st), Confirm -> List(Engine.Write(st))
	confirmed = |props, choice| match choice {
		Idle => []
		Deleting(key) => Schema.deleted(props.fields, key).concat([
			props.confirm.set(Idle),
			props.focus.update(|box| box.post("add-text-field")),
		])
	}

	## One editor per field and a confirmation that survives deleting a row.
	view : Props(st) -> Elem(ctx)
		where [ctx.store : () -> Engine.Reach(ctx, st)]
	view = |props| Html.section(
		{ label: "Field designer", class: "panel" },
		[
			Engine.on_post(props.focus.signal(), |name| [Engine.command(Focus(name))], Engine.ignore({})),
			Html.div({ class: "panel-head" }, [Html.h2({ class: "panel-title" }, ["Field designer"]), Html.p({ class: "hint" }, ["Definition"])]),
			Html.div(
				{ class: "panel-body" },
				[
					Engine.when(
						Schema.has_fields(props.fields),
						|| Schema.each_field(props.fields, |key, field| editor(props, { key, field })),
						|| Html.div({ class: "empty-state" }, [Html.p({}, ["No fields yet. Add a field to start designing."])]),
					),
				],
			),
			Html.dialog(
				{
					label: "Confirm delete",
					open: props.confirm.signal().map(|choice| !choice.is_idle()),
					on_close: Engine.handle(|open| if (open) [] else Designer.kept(props.confirm)),
					class: "panel w-full max-w-md p-5",
					attrs: [Engine.test_id("confirm-delete")],
				},
				[
					Html.div(
						{ class: "grid gap-4" },
						[
							Html.h2({ class: "panel-title" }, ["Delete field?"]),
							Html.p(
								{},
								[
									Html.text(
										props.confirm.signal().map(
											|choice| match choice {
												Idle => ""
												Deleting(key) => "Delete field ${Form.id_of(key)}? Its definition will be removed."
											},
										),
									),
								],
							),
							Html.div(
								{ class: "flex justify-end gap-2" },
								[
									Html.button({ class: "button", attrs: [Engine.attr("autofocus", "true")], on_click: Engine.does(Designer.kept(props.confirm)) }, ["Keep"]),
									Html.button({ class: "button-danger", on_click: Engine.handle_by(props.confirm.signal(), |choice, _event| Designer.confirmed(props, choice)) }, ["Delete"]),
								],
							),
						],
					),
				],
			),
		],
	)
}

## Label editing stays inline; the rule controls live in a row-owned modal.
editor : Designer.Props(st), { key : Signal(ViewRow(ctx, U64), U64), field : State(ViewRow(ctx, U64), Form.Field) } -> Elem(ViewRow(ctx, U64))
	where [ctx.store : () -> Engine.Reach(ctx, st)]
editor = |props, { key, field }| {
	named = |prefix| key.map(|number| "${prefix} ${Form.id_of(number)}")
	defined = field.signal()
	move = |toward| Engine.handle_by(key, |number, _event| Schema.moved(props.fields, { key: number, toward }))
	Html.section(
		{ label: named("Field"), class: "card gap-3" },
		[
			Html.div(
				{ class: "flex flex-wrap items-start justify-between gap-2" },
				[
					Html.div(
						{ class: "grid min-w-0 gap-1" },
						[
							Html.div(
								{ class: "flex items-center gap-2" },
								[
									Html.p({ class: defined.map(|now| Form.kind_badge_class(now.kind)) }, [Html.text(defined.map(|now| Form.kind_title(now.kind)))]),
									Html.p({ class: "card-title truncate" }, [Html.text(defined.map(|now| now.label))]),
								],
							),
							Html.p({ class: defined.map(Form.summary_tone), attrs: [Engine.test_id_s(key.map(|number| "field-${Form.id_of(number)}-summary"))] }, [Html.text(defined.map(Form.summary_text))]),
						],
					),
					Html.div(
						{ class: "flex shrink-0 items-center gap-1" },
						[
							Html.button({ label: named("Move up"), type: Button, class: "button button-sm", attrs: [Engine.attr_s("title", named("Move up"))], on_click: move(Earlier) }, ["↑"]),
							Html.button({ label: named("Move down"), type: Button, class: "button button-sm", attrs: [Engine.attr_s("title", named("Move down"))], on_click: move(Later) }, ["↓"]),
							Html.button({ label: named("Delete"), type: Button, class: "button-danger button-sm", attrs: [Engine.attr_s("title", named("Delete"))], on_click: Engine.handle_by(key, |number, _event| Designer.requested(props.confirm, number)) }, ["✕"]),
						],
					),
				],
			),
			labelled("Label", Html.input({ label: named("Label"), value: defined.map(|now| now.label), on_input: field.set_value(Form.set_label), class: "input", attrs: [Engine.attr("placeholder", "Work email")] })),
			Engine.state(
				False,
				|settings| {
					local_key = key.lift()
					local_field = field.lift()
					local_name = |prefix| local_key.map(|number| "${prefix} ${Form.id_of(number)}")
					local_definition = local_field.signal()
					broken_rule = Html.aria_invalid(local_definition.map(|now| Form.rule_error(now) != ""))
					Html.div(
						{},
						[
							Html.button({ class: "button button-sm", attrs: [Engine.ref_s(local_key.map(|number| "settings-${Form.id_of(number)}"))], on_click: settings.update(|_open| True) }, [Html.text(local_name("Settings"))]),
							Html.dialog(
								{
									label: "Field settings",
									open: settings.signal(),
									on_close: settings.set_value(|_open, showing| showing),
									class: "panel w-full max-w-md p-5",
									attrs: [Engine.test_id_s(local_key.map(|number| "settings-${Form.id_of(number)}"))],
								},
								[
									Html.div(
										{ class: "grid gap-4" },
										[
											Html.p({ class: "panel-title" }, [Html.text(local_name("Settings"))]),
											Html.div(
												{ class: "check-row" },
												[
													Html.checkbox({ label: local_name("Required"), checked: local_definition.map(|now| now.required), on_change: local_field.set_value(|now, checked| Form.set_required(now, checked)), class: "checkbox" }),
													Engine.text("Required"),
												],
											),
											Engine.when(
												local_definition.map(|now| Form.is_select(now.kind)),
												|| labelled("Options", Html.input({ label: local_name("Options"), value: local_definition.map(|now| now.options_text), on_input: local_field.set_value(Form.set_options), class: "input", attrs: [Engine.attr("placeholder", "Small, Medium, Large"), broken_rule] })),
												|| Html.div(
													{ class: "grid gap-3 sm:grid-cols-2" },
													[
														labelled("Minimum", Html.input({ label: local_name("Minimum"), type: Number, value: local_definition.map(|now| now.min_text), on_input: local_field.set_value(Form.set_min), class: "input", attrs: [Engine.attr("placeholder", "2"), broken_rule] })),
														labelled("Maximum", Html.input({ label: local_name("Maximum"), type: Number, value: local_definition.map(|now| now.max_text), on_input: local_field.set_value(Form.set_max), class: "input", attrs: [Engine.attr("placeholder", "40"), broken_rule] })),
													],
												),
											),
											Html.div(
												{ class: "flex justify-end gap-2" },
												[
													Html.button({ label: local_name("Delete from settings"), class: "button-danger", on_click: Engine.handle_by(local_key, |number, _event| Designer.requested(props.confirm, number)) }, ["Delete"]),
													Html.button({ label: local_name("Done"), class: "button", on_click: settings.update(|_open| False) }, ["Done"]),
												],
											),
										],
									),
								],
							),
						],
					)
				},
			),
		],
	)
}

## A control under its caption.
labelled : Str, Elem(ctx) -> Elem(ctx)
labelled = |caption, control| Html.div({ class: "field" }, [Html.p({ class: "field-label" }, [Engine.text(caption)]), control])
