import pf.Engine exposing [Elem, In, Root, Signal, State]
import pf.Html

## Text literals and constants retain ordinary control initialization, while
## an interpolation over a row selection updates only the old and new rows.
LiteralApp := [].{
	S : { selected : Str, focus : Engine.Outbox(Str) }
	Ctx : In(Root, S)

	controls : Signal(ctx, Str), State(ctx, S) -> Elem(ctx)
	controls = |name, state| Html.div(
		{},
		[
			Html.select({ label: "${name} select", value: "two", choices: Engine.const(Engine.Rows.distinct(["one", "two"], |choice| choice)), option: { key: |choice| choice, label: |choice| if (choice == "one") "One" else "Two" }, on_change: state.update(|held| held), attrs: [Engine.test_id_s("${name}-select")] }),
			Html.checkbox({ label: "${name} checked", checked: Engine.const(True), on_change: state.update(|held| held), attrs: [Engine.test_id_s("${name}-checked")] }),
			Html.input({ label: "${name} input", value: "draft", on_input: state.update(|held| held), attrs: [Engine.ref_s("${name}-input")] }),
			Html.p({ class: "fixed-class", attrs: [Engine.attr_s("title", "fixed title"), Engine.test_id_s("${name}-constant"), Engine.attr_presence("data-empty", Engine.const(Present("")))] }, ["fixed text"]),
		],
	)

	view : State(Ctx, S) -> Elem(Ctx)
	view = |state| {
		selection = Engine.keyed(state.signal().map(|s| s.selected), "yes", "no")
		Html.div(
			{},
			[
				LiteralApp.controls("block", state),
				Engine.element("select", [Engine.attr("aria-label", "static property"), Engine.prop(Engine.Prop.value, "two")], [Engine.element("option", [Engine.prop(Engine.Prop.value, "one")], [Engine.text("One")]), Engine.element("option", [Engine.prop(Engine.Prop.value, "two")], [Engine.text("Two")])]),
				Engine.each(Engine.const(Engine.Rows.distinct(["left", "right"], |key| key)), |row| LiteralApp.controls(row.key(), state.lift_row())),
				Html.button({ on_click: state.update(|s| { ..s, focus: s.focus.post("left-input") }) }, ["Focus left"]),
				Engine.on_post(state.signal().map(|s| s.focus), |name| [Engine.command(Focus(name))], Engine.ignore({})),
				Html.button({ on_click: state.update(|s| { ..s, selected: "row-0" }) }, ["Choose row-0"]),
				Html.button({ on_click: state.update(|s| { ..s, selected: "row-1" }) }, ["Choose row-1"]),
				Html.button({ on_click: state.update(|s| { ..s, selected: "row-2" }) }, ["Choose row-2"]),
				Engine.each(
					Engine.const(Engine.Rows.distinct(["row-0", "row-1", "row-2", "row-3", "row-4", "row-5", "row-6", "row-7"], |key| key)),
					|row| {
						key = row.key()
						selected = row.select(selection)
						Html.p({ attrs: [Engine.test_id_s("choice-${key}"), Engine.attr_s("data-choice", "${selected} ${key}")] }, ["${key}"])
					},
				),
			],
		)
	}

	program : Engine.Program
	program = Engine.program(|| Engine.state({ selected: "row-0", focus: Engine.outbox({}) }, LiteralApp.view))
}
