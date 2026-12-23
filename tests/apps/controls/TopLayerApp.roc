import pf.Engine exposing [Elem, Root]
import pf.Html

## Browser defaults and controlled echoes are exercised without application JavaScript.
TopLayerApp := [].{

	## Independent callback facts commute; neither task source changes the other's count.
	Modal : { open : Bool, closes : U64, toggles : U64 }

	## Accept the state at close delivery, including a close that follows a reopen.
	closed : Modal, Bool -> Modal
	closed = |s, open| { ..s, open, closes: s.closes + 1 }

	## Count the generic toggle independently of the close task source.
	toggled : Modal -> Modal
	toggled = |s| { ..s, toggles: s.toggles + 1 }

	## A dialog beside a page-wide keymap. `blocks` says whether that keymap
	## prevents Escape; each count is one delivery of the keymap's key, the
	## dialog's `cancel` or its `close`.
	Guard : { open : Bool, blocks : Bool, keys : U64, cancels : U64, closes : U64 }

	## The page-wide keymap: it hears Escape while the guarded dialog is open,
	## and prevents it only when the dialog was opened to be guarded.
	guard_keymap : Guard -> Engine.Keymap
	guard_keymap = |g| if (g.blocks) Engine.Keymap.prevent([Engine.Chord.plain("Escape")]) else Engine.Keymap.keep([Engine.Chord.plain("Escape")])

	## The counts in the order the guarded dialog's spec reads them.
	guard_events : Guard -> Str
	guard_events = |g| "${g.keys.to_str()}|${g.cancels.to_str()}|${g.closes.to_str()}"

	view : {} -> Elem(Root)
	view = |_| TopLayerApp.view_with({ script_open: False })

	view_with : { script_open : Bool } -> Elem(Root)
	view_with = |props| Engine.state(
		{ modal: { open: False, closes: 0.U64, toggles: 0.U64 }, inline: False, ignored: False, prevent: props.script_open, pop_a: False, pop_b: False, manual: False, initial: True, rows: ["a", "b"], row_open: False, row_modal: False, dismissable: [], log: "", guard: { open: False, blocks: False, keys: 0.U64, cancels: 0.U64, closes: 0.U64 }, ticked: False, typed: "", dated: "", choice: "one" },
		|outer| Engine.outbox(
			Engine.on_post(
				|request| match request {
					Into => [Engine.command(Engine.scroll_into_view("target", {})), Engine.command(FocusInPlace("target"))]
					To => [Engine.command(ScrollTo("target", { top: End, left: Px(7), behavior: Instant }))]
					Missing => [Engine.command(Engine.scroll_into_view("missing", {}))]
					Focus => [Engine.command(FocusInPlace("target"))]
				},
				Engine.ignore({}),
			),
			|requests| {
				st = outer.lift()
				Engine.element(
					"section",
					[],
					[
						Html.button({ on_click: st.update(|s| { ..s, modal: { ..s.modal, open: True } }), attrs: [Engine.ref("opener")] }, ["Open modal"]),
						Html.button({ on_click: st.update(|s| { ..s, inline: True }) }, ["Open inline"]),
						Html.button({ on_click: st.update(|s| { ..s, ignored: True }) }, ["Open ignored"]),
						Html.button({ on_click: st.update(|s| { ..s, prevent: True }) }, ["Open prevented"]),
						Html.button({ on_click: st.update(|s| { ..s, pop_a: True }) }, ["Open auto A"]),
						Html.button({ on_click: st.update(|s| { ..s, pop_b: True }) }, ["Open auto B"]),
						Html.button({ on_click: st.update(|s| { ..s, manual: True }) }, ["Open manual"]),
						Html.button({ on_click: st.update(|s| { ..s, log: "outside" }) }, ["Outside"]),
						Html.dialog(
							{
								label: "Modal",
								open: st.signal().map(|s| s.modal.open),
								on_close: st.set_value(|s, open| { ..s, modal: TopLayerApp.closed(s.modal, open) }),
								attrs: [Engine.on("toggle", st.update(|s| { ..s, modal: TopLayerApp.toggled(s.modal) }))],
							},
							[
								Html.input({ label: "Modal first", value: "", on_input: Engine.does([]), attrs: [Engine.ref("modal-first")] }),
								Html.button({ on_click: st.update(|s| { ..s, modal: { ..s.modal, open: False } }) }, ["Close modal"]),
								Html.button({ on_click: requests.post(Into) }, ["Scroll modal"]),
							],
						),
						Html.dialog(
							{ label: "Inline", open: st.signal().map(|s| s.inline), on_close: st.set_value(|s, open| { ..s, inline: open }), modal: NonModal },
							[
								Html.input({ label: "Inline first", value: "", on_input: Engine.does([]) }),
								Html.button({ on_click: st.update(|s| { ..s, inline: False }) }, ["Close inline"]),
							],
						),
						Html.dialog(
							{ label: "Ignored", open: st.signal().map(|s| s.ignored), on_close: Engine.does([]) },
							[
								Html.button({ on_click: st.update(|s| { ..s, ignored: False }) }, ["Close ignored"]),
							],
						),
						Html.dialog(
							{
								label: "Prevented",
								open: st.signal().map(|s| s.prevent),
								on_close: st.set_value(|s, open| { ..s, prevent: open }),
								attrs: [Engine.on_with("cancel", { prevent: True }, Engine.does([]))],
							},
							[
								Html.button({ on_click: Engine.does([]) }, ["Prevented inside"]),
								Html.button({ on_click: st.update(|s| { ..s, prevent: False }) }, ["Close prevented"]),
								# One control for each step the user-activation table names, so
								# that a spec can perform it inside this dialog and read whether
								# it granted activation from whether the next Escape is held.
								Html.button({ disabled: Engine.const(True), on_click: Engine.does([]) }, ["Prevented disabled"]),
								Html.checkbox({ label: "Prevented box", checked: st.signal().map(|s| s.ticked), on_change: st.set_value(|s, ticked| { ..s, ticked }) }),
								Html.input({ label: "Prevented text", value: st.signal().map(|s| s.typed), on_input: st.set_value(|s, typed| { ..s, typed }) }),
								Html.input({ label: "Prevented date", value: st.signal().map(|s| s.dated), type: "date", on_input: st.set_value(|s, dated| { ..s, dated }) }),
								Html.select({
									label: "Prevented choice",
									value: st.signal().map(|s| s.choice),
									choices: Engine.const(Engine.Rows.distinct(["one", "two"], |c| c)),
									option: { key: |c| c, label: |c| c },
									on_change: st.set_value(
										|s, chose| match chose {
											Chose(choice) => { ..s, choice }
											NotOffered => s
										},
									),
								}),
								Html.form({ label: "Prevented form", on_submit: Engine.does([]) }, [Html.button({ type: Submit }, ["Prevented submit"])]),
								Html.file_input({ label: "Prevented file", on_files: Engine.does([]) }),
								Engine.element("div", [Html.aria_label("Prevented drop"), Html.on_drop_files(Engine.does([])), Html.on_paste_files(Engine.does([]))], [Engine.text("Drop files")]),
								Engine.element("div", [Html.aria_label("Prevented paste"), Html.on_paste_text(Engine.does([]))], [Engine.text("Paste text")]),
								Engine.element(
									"div",
									[
										Engine.test_id("prevented-zone"),
										Html.zone("prevented"),
										Engine.attr("style", "width:160px;height:60px;touch-action:none;user-select:none"),
										Html.on_pointer_down(Engine.does([])),
										Html.on_pointer_move(Engine.does([])),
										Html.on_pointer_up(Engine.does([])),
										Html.on_pointer_cancel(Engine.does([])),
									],
									[Engine.text("Pointer zone")],
								),
							],
						),
						Html.button({ on_click: st.update(|s| { ..s, guard: { ..s.guard, open: True, blocks: True } }) }, ["Open guarded"]),
						Html.button({ on_click: st.update(|s| { ..s, guard: { ..s.guard, open: True, blocks: False } }) }, ["Open passing"]),
						Html.dialog(
							{
								label: "Guarded",
								open: st.signal().map(|s| s.guard.open),
								on_close: st.set_value(|s, open| { ..s, guard: { ..s.guard, open, closes: s.guard.closes + 1 } }),
								attrs: [Html.on_cancel(st.update(|s| { ..s, guard: { ..s.guard, cancels: s.guard.cancels + 1 } }))],
							},
							[Html.button({ on_click: st.update(|s| { ..s, guard: { ..s.guard, open: False } }) }, ["Close guarded"])],
						),
						Engine.when(
							st.signal().map(|s| s.guard.open),
							|| Engine.element("span", [Engine.on_document_key({ keymap: st.signal().map(|s| TopLayerApp.guard_keymap(s.guard)) }, st.update(|s| { ..s, guard: { ..s.guard, keys: s.guard.keys + 1 } }))], []),
							|| Engine.text(""),
						),
						Html.p({ attrs: [Engine.test_id("guard-events")] }, [Html.text(st.signal().map(|s| TopLayerApp.guard_events(s.guard)))]),
						Html.popover({ label: "Auto A", open: st.signal().map(|s| s.pop_a), on_toggle: st.set_value(|s, open| { ..s, pop_a: open }) }, [Html.button({ on_click: Engine.does([]) }, ["Inside A"]), Html.button({ on_click: st.update(|s| { ..s, pop_b: True }) }, ["Open B from A"])]),
						Html.popover({ label: "Auto B", open: st.signal().map(|s| s.pop_b), on_toggle: st.set_value(|s, open| { ..s, pop_b: open }) }, [Html.button({ on_click: Engine.does([]) }, ["Inside B"]), Html.button({ on_click: st.update(|s| { ..s, modal: { ..s.modal, open: True } }) }, ["Open modal from B"])]),
						Html.popover({ label: "Manual", open: st.signal().map(|s| s.manual), on_toggle: st.set_value(|s, open| { ..s, manual: open }), dismiss: Manual }, [Html.button({ on_click: st.update(|s| { ..s, manual: False }) }, ["Close manual"])]),
						Html.popover({ label: "Initially shown", open: st.signal().map(|s| s.initial), on_toggle: st.set_value(|s, open| { ..s, initial: open }), dismiss: Manual }, [Html.button({ on_click: st.update(|s| { ..s, initial: False }) }, ["Close initially shown"])]),
						Html.button({ on_click: st.update(|s| { ..s, row_open: True }) }, ["Open row dialogs"]),
						Html.button({ on_click: st.update(|s| { ..s, rows: s.rows.fold([], |out, key| [key].concat(out)) }) }, ["Reverse shown rows"]),
						Html.button({ on_click: st.update(|s| { ..s, rows: [], row_open: False }) }, ["Remove shown rows"]),
						Html.button({ on_click: st.update(|s| { ..s, rows: ["a", "b"] }) }, ["Restore shown rows"]),
						Engine.each(
							st.signal().map(|s| Engine.Rows.distinct(s.rows, |key| key)),
							|row| Engine.element(
								"div",
								[],
								[
									Html.dialog(
										{
											label: "Row dialog",
											open: st.lift_row().signal().map(|s| s.row_open),
											on_close: st.lift_row().set_value(|s, open| { ..s, row_open: open }),
											modal: NonModal,
											attrs: [Engine.test_id_s(row.key().map(|key| "dialog-${key}"))],
										},
										[Engine.text_s(row.key())],
									),
								],
							),
						),
						# A row with no nested site whose popover's toggle removes the row
						# itself: dismissing the popover deletes its row in the same turn.
						Html.button({ on_click: st.update(|s| { ..s, dismissable: ["x"] }) }, ["Show dismissable rows"]),
						Engine.each(
							st.signal().map(|s| Engine.Rows.distinct(s.dismissable, |key| key)),
							|row| Engine.element(
								"div",
								[],
								[
									Html.popover(
										{
											label: "Dismissable",
											open: Engine.const(True),
											on_toggle: st.lift_row().set_value_by(row.key(), |s, key, open| if (open) s else { ..s, dismissable: s.dismissable.drop_if(|k| k == key) }),
											attrs: [Engine.test_id_s(row.key().map(|key| "dismissable-${key}"))],
										},
										[],
									),
								],
							),
						),
						Html.button({ on_click: st.update(|s| { ..s, row_modal: True }) }, ["Open row modal"]),
						Engine.each(
							st.signal().map(|s| Engine.Rows.distinct(s.rows, |key| key)),
							|row| Engine.element(
								"div",
								[],
								[
									Html.dialog(
										{
											label: "Row modal",
											open: row.key().map2(st.lift_row().signal(), |key, s| key == "a" and s.row_modal),
											on_close: st.lift_row().set_value(|s, open| { ..s, row_modal: open }),
											attrs: [Engine.test_id_s(row.key().map(|key| "modal-row-${key}"))],
										},
										[
											Html.button({ on_click: st.lift_row().update(|s| { ..s, rows: s.rows.fold([], |out, key| [key].concat(out)) }) }, ["Reverse modal rows"]),
											Html.button({ on_click: st.lift_row().update(|s| { ..s, row_modal: False }) }, ["Close row modal"]),
											Html.button({ on_click: st.lift_row().update(|s| { ..s, rows: [], row_modal: False }) }, ["Dispose modal rows"]),
										],
									),
								],
							),
						),
						Html.button({ on_click: requests.post(Into) }, ["Scroll into target"]),
						Html.button({ on_click: requests.post(To) }, ["Scroll to target"]),
						Html.button({ on_click: requests.post(Missing) }, ["Scroll missing"]),
						Html.button({ on_click: requests.post(Focus) }, ["Focus target in place"]),
						Html.button({ on_click: Engine.does([]), attrs: [Engine.ref("target")] }, ["Target"]),
						Html.p({ attrs: [Engine.test_id("modal-events")] }, [Html.text(st.signal().map(|s| "${s.modal.closes.to_str()}|${s.modal.toggles.to_str()}"))]),
						Html.p({ attrs: [Engine.test_id("top-log")] }, [Html.text(st.signal().map(|s| s.log))]),
					],
				)
			},
		),
	)
}

## Native task sources may arrive in either order; both produce the same app facts.
expect {
	opened = { open: True, closes: 0, toggles: 0 }
	closed_first = TopLayerApp.toggled(TopLayerApp.closed(opened, False))
	toggled_first = TopLayerApp.closed(TopLayerApp.toggled(opened), False)
	closed_first == toggled_first and closed_first == { open: False, closes: 1, toggles: 1 }
}

## A stale close of an already reopened dialog preserves the live open state in either order.
expect {
	reopened = { open: True, closes: 0, toggles: 0 }
	TopLayerApp.toggled(TopLayerApp.closed(reopened, True)) == TopLayerApp.closed(TopLayerApp.toggled(reopened), True)
}
