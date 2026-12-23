import pf.Engine exposing [Elem, Signal]
import pf.Html
import AppStore
import Designer
import Form
import Preview
import Schema

## Form Builder: design a form on the left and answer the form it
## generates on the right.
##
## The fields, the answers and the count of submissions are cells of the
## app's store (`AppStore`). The fields are a table: the designer and the
## preview each draw a view of it in the form's order, so an edit of one
## field wakes that field's row in each. The form's totals are counted
## once per write, in one `derive` layer that the figures at the top and
## the preview read. Each part is drawn by its own module
## over the cells this page hands it: the page imports the store, the
## parts do not.
FormApp := [].{

	## The page, over the store.
	view : {} -> Elem(Engine.StoreRoot(_))
	view = |{}| Engine.derive(Preview.totals(preview), |sums| page(sums))

	## The program `main.roc` binds for the browser module and the native spec
	## runner.
	program : Engine.Program
	program = Engine.program_startup_store({ storage_keys: [], max_inflight: 32 }, Engine.entries({ fallback: Some("/") }, [{ path: "/", route: 0.U8 }]), |_| AppStore.store.sending(senders({})), |_| FormApp.view({}))
}

## What sends the store's outboxes: a save or reopen of the definition, the focus after
## a field is deleted, and the first problem of a submission.
senders : {} -> List(Engine.StoreSender(_))
senders = |{}| [
	AppStore.cells.storage_intent.sent_by(Engine.on_post_by(AppStore.cells.storage_status.signal(), AppStore.storage_plan, Engine.react_by({ status: AppStore.cells.storage_status.signal(), next: AppStore.cells.schema.next.signal() }.Engine.Signal, AppStore.storage_answered))),
	AppStore.cells.focus.sent_by(Engine.on_post(|name| [Engine.command(Focus(name))], Engine.ignore({}))),
	AppStore.cells.preview.reveal.sent_by(Engine.on_post(|name| [Engine.command(Engine.scroll_into_view(name, { block: Center, behavior: Smooth })), Engine.command(FocusInPlace(name))], Engine.ignore({}))),
]

## What the preview is drawn over: the fields it reads, and the cells it
## writes.
preview = { fields: AppStore.cells.schema.fields, answers: AppStore.cells.answers, submissions: AppStore.cells.submissions, ui: AppStore.cells.preview }

## The page under the form's totals: the figures, the toolbar, the designer
## and the preview.
page : Signal(ctx, Form.Totals) -> Elem(ctx)
	where [ctx.store : () -> Engine.Reach(ctx, _)]
page = |sums| Html.div(
	{ class: "app-shell app-shell-wide" },
	[
		Html.section(
			{ label: "Form Builder", class: "app-header" },
			[
				Html.h1({ class: "app-title" }, ["Form Builder"]),
				Html.p({ class: "app-subtitle" }, ["Design a form on the left and answer the form it generates on the right. Field definitions and answers are two independent sources; every preview label, every validation message, and submission feedback follow those values. Settings and deletion use native dialogs."]),
			],
		),
		Html.div(
			{ class: "stat-grid" },
			[
				stat({ caption: "Fields", id: "designer-status" }, sums.map(|now| now.fields.to_str())),
				stat({ caption: "Valid answers", id: "valid-answers" }, sums.map(|now| Form.valid_count(now).to_str())),
				stat({ caption: "Problems", id: "preview-status" }, sums.map(|now| now.problems.to_str())),
				stat({ caption: "Submissions", id: "submissions-count" }, AppStore.cells.submissions.signal().map(|count| count.to_str())),
			],
		),
		Html.section(
			{ label: "Field toolbar", class: "panel grid gap-3 p-4" },
			[
				Html.h2({ class: "panel-title" }, ["Add a field"]),
				Html.div(
					{ class: "toolbar" },
					[
						add_button("Add text field", Form.text_kind),
						add_button("Add number field", Form.number_kind),
						add_button("Add email field", Form.email_kind),
						add_button("Add select field", Form.select_kind),
						add_button("Add checkbox field", Form.checkbox_kind),
					],
				),
			],
		),
		definition_controls({}),
		Html.div(
			{ class: "grid gap-5 lg:grid-cols-2" },
			[
				Designer.view({ fields: AppStore.cells.schema.fields, confirm: AppStore.cells.confirm, focus: AppStore.cells.focus }),
				Preview.view(preview, sums),
			],
		),
	],
)

## A button that adds a field of `kind`, under the number the store holds
## for the next field when it is pressed.
add_button : Str, Form.Kind -> Elem(ctx)
	where [ctx.store : () -> Engine.Reach(ctx, _)]
add_button = |label, kind| {
	next = AppStore.cells.schema.next.signal()
	attrs = [Engine.class("button button-sm"), Html.disabled(next.map(Schema.is_exhausted))]
	Html.button({ attrs: attrs.concat(if (kind == Form.text_kind) [Engine.ref("add-text-field")] else []), on_click: Engine.handle_by(next, |number, _| Schema.added(AppStore.cells.schema, { kind, number })) }, [Engine.text(label)])
}

## Save field definitions separately from transient answers and feedback.
definition_controls : {} -> Elem(ctx)
	where [ctx.store : () -> Engine.Reach(ctx, _)]
definition_controls = |_| {
	status = AppStore.cells.storage_status.signal()
	next = AppStore.cells.schema.next.signal()
	definition = { fields: AppStore.cells.schema.fields.signal(), next }.Engine.Signal
	reading = { status, definition }.Engine.Signal
	action = |label, intent| Html.button(
		{
			class: "button button-sm",
			disabled: status.map(AppStore.is_storage_busy),
			on_click: Engine.handle_by(reading, |at, _| AppStore.storage_requested(intent, at)),
		},
		[Engine.text(label)],
	)
	Html.section(
		{ label: "Saved form", class: "panel grid gap-3 p-4" },
		[
			Html.h2({ class: "panel-title" }, ["Saved form"]),
			Html.div(
				{ class: "toolbar" },
				[action("Save definition", Save), action("Reopen saved definition", Reopen)],
			),
			Html.p({ class: "hint", attrs: [Engine.test_id("storage-status"), Engine.attr("aria-live", "polite")] }, [Html.text(status.map(AppStore.storage_caption))]),
		],
	)
}

## One figure, under its caption.
stat : { caption : Str, id : Str }, Signal(ctx, Str) -> Elem(ctx)
stat = |{ caption, id }, value| Html.div({ class: "stat" }, [Html.p({ class: "stat-label" }, [Engine.text(caption)]), Html.p({ class: "stat-value numeric", attrs: [Engine.test_id(id)] }, [Html.text(value)])])
