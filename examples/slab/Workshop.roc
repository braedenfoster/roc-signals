import pf.Engine exposing [Elem, In, Root, State]
import pf.Html exposing [div, h1, p]
import slab/Slab

## One page that uses every part of Slab.
Workshop := [].{
	Page := [Plan, Note, Locked].{
		is_eq : _
	}

	Plan := [Free, Team, Legacy, Scale].{
		is_eq : _
	}

	Model : { page : Page, plan : Plan, note : Str, last : Str }

	Ctx : In(Root, Model)

	initial : Model
	initial = { page: Plan, plan: Team, note: "", last: "nothing" }

	detail : Plan -> Str
	detail = |plan| match plan {
		Free => "$0 for one person"
		Team => "$12 for each person"
		Legacy => "Closed to new teams"
		Scale => "Talk to us"
	}

	## Put `text` on a line of its own at the end of the note.
	with_line : Model, Str -> Model
	with_line = |model, text| { ..model, note: if (model.note.is_empty()) text else "${model.note}\n${text}" }

	program : Engine.Program
	program = Engine.program_startup({}, Engine.entries({ fallback: Some("/") }, [{ path: "/", route: 0.U8 }]), |_route| Engine.state(Workshop.initial, Workshop.view))

	view : State(Ctx, Model) -> Elem(Ctx)
	view = |model| {
		now = model.signal()
		act = |name| model.update(|m| { ..m, last: name })
		Engine.element(
			"main",
			[Engine.test_id("page"), Engine.class("slab app-shell app-shell-narrow")],
			[
				h1({ class: "text-2xl font-semibold" }, ["Workshop"]),
				Slab.pages(
					{ id: "pages", label: "Workshop pages", value: now.map(|m| m.page), on_change: model.set_value(|m, page| { ..m, page }) },
					[
						{ value: Plan, label: "Plan" },
						{ value: Locked, label: "Locked", disabled: True },
						{ value: Note, label: "Note" },
					],
					|page| match page {
						Plan => plan(model)
						Note => note(model)
						Locked => ""
					},
				),
				Slab.orders(
					{ id: "orders", label: "Orders" },
					[
						{ label: "Rename", on_select: act("rename") },
						{ label: "Duplicate", on_select: act("duplicate") },
						{ label: "Share", disabled: True, on_select: act("share") },
						{ label: "Remove", on_select: act("remove") },
					],
				),
				p({ attrs: [Engine.test_id("last")] }, ["Last order: ${now.map(|m| m.last)}"]),
			],
		)
	}
}

expect Workshop.with_line(Workshop.initial, "a").note == "a"

expect Workshop.with_line({ ..Workshop.initial, note: "a" }, "b").note == "a\nb"

plan : State(Workshop.Ctx, Workshop.Model) -> Elem(Workshop.Ctx)
plan = |model| Slab.cards(
	{ id: "plan", label: "Plan", value: model.signal().map(|m| m.plan), on_change: model.set_value(|m, next| { ..m, plan: next }) },
	[
		{ value: Free, label: "Free" },
		{ value: Team, label: "Team" },
		{ value: Legacy, label: "Legacy", disabled: True },
		{ value: Scale, label: "Scale" },
	],
	Workshop.detail,
)

note : State(Workshop.Ctx, Workshop.Model) -> Elem(Workshop.Ctx)
note = |model| {
	add = |text| model.update(|m| Workshop.with_line(m, text))
	div(
		{ class: "grid gap-3" },
		[
			div(
				{ class: "flex items-center justify-between" },
				[
					Slab.tools(
						{ id: "lines", label: "Add a line" },
						[
							{ label: "Task", on_click: add("[ ] ") },
							{ label: "Sketch", disabled: True, on_click: add("") },
							{ label: "Rule", on_click: add("----") },
						],
					),
					Slab.button({ label: "Clear the note", class: "text-2xl", on_click: model.update(|m| { ..m, note: "" }) }, ["×"]),
				],
			),
			div(
				{ class: "h-40 border-2 border-zinc-950" },
				[Slab.text_box({ label: "Note text", value: model.signal().map(|m| m.note), on_input: model.set_value(|m, text| { ..m, note: text }) })],
			),
		],
	)
}
