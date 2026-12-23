import pf.Engine exposing [Elem, Row, RowRef, Signal]
import pf.Html
import AppStore
import Notes
import Time

## Field Notes: an offline-first note capture tool.
##
## Notes are captured while the browser is offline, queued in an outbox, and
## synced one at a time when the connection returns. Local storage is the
## base of truth: the board starts from the notes the boot storage holds and
## writes them back whenever they change.
##
## The page's state is the cells of the app's store (`AppStore`): the board,
## the draft and the "hide synced" filter. Every handler and reaction here
## runs one of the store's decisions, and every panel reads the cells it
## needs where it is drawn.
##
## The rows are one memoised `derive` of the board, so a change that leaves
## them equal does no row work, and typing a draft does not reach them at
## all. They are drawn with `each`: there are at most four, one for each
## sync lane, and what a row shows (its status above all) is derived from
## the whole board, not held in the note.
##
## Each of the four sync lanes is an effect site watching its lane's request
## and generation: a new generation is a new send, and a result settles the
## lane only while its generation is still the latest.
NotesApp := [].{

	## The first frame and its ordinary environment and sync effects.
	view : {} -> Elem(Engine.StoreRoot(_))
	view = |{}| Engine.derive(
		AppStore.cells.board.signal().map(Notes.board_rows),
		|rows| Html.div(
			{ class: Engine.const(page_class) },
			[
				Html.section(
					{ label: "Field Notes", class: "app-header" },
					[
						Engine.element("h1", [Engine.class("app-title")], [Engine.text("Field Notes")]),
						Html.p({ class: "app-subtitle" }, ["Capture notes while offline, queue them in an outbox, and sync them one at a time when the connection returns."]),
					],
				),
				Engine.watch(
					Engine.const({}),
					|_| [Engine.environment({})],
					Engine.react(
						|_, result| match result {
							Ok(facts) => AppStore.restored(facts)
							Err(Refused) => []
						},
					),
				),
				sync_status(rows),
				capture(rows),
				outbox(rows),
				captured_notes(rows),
				sync_lane(0),
				sync_lane(1),
				sync_lane(2),
				sync_lane(3),
				Engine.watch(
					Engine.const({}),
					|_| [Engine.interval(30000)],
					Engine.react(
						|_, result| match result {
							Ok(at_ms) => AppStore.clocked(at_ms)
							_ => []
						},
					),
				),
				Engine.watch(
					Engine.const({}),
					|_| [Engine.visibility_changes({})],
					Engine.react(
						|_, result| match result {
							Ok(visible) => AppStore.visibility_changed(visible)
							_ => []
						},
					),
				),
				# The browser's connectivity, for as long as the app runs.
				Engine.watch(
					Engine.const({}),
					|_| [Engine.online_changes({})],
					Engine.react(
						|_, res| match res {
							Ok(on) => AppStore.connected(on)
							_ => []
						},
					),
				),
				# The notes, written back to local storage whenever they change.
				Engine.when(
					AppStore.cells.ready.signal(),
					|| Engine.watch_changes(AppStore.cells.board.signal().map(|b| Notes.encode_notes(b.notes)), |text| [Engine.command(Engine.storage_set(Local, { key: Notes.notes_key, value: text }))], Engine.ignore({})),
					|| Html.div({ class: "hidden" }, []),
				),
			],
		),
	)

	## The program `main.roc` binds for the browser module and the native spec
	## runner.
	program : Engine.Program
	program = Engine.program_startup_store({ storage_keys: [Notes.notes_key], max_inflight: 32 }, Engine.entries({ fallback: Some("/") }, [{ path: "/", route: 0.U8 }]), |_| AppStore.store.sending(senders({})), |_| NotesApp.view({}))
}

## What sends the store's outboxes: both ask the clock for a fresh time.
senders : {} -> List(Engine.StoreSender(_))
senders = |{}| [
	AppStore.cells.stamps.sent_by(
		Engine.on_post(
			|_| [Engine.timer(0)],
			Engine.react_by(
				AppStore.cells.clock.signal(),
				|clock, id, result| AppStore.capture_answer({ id, clock, result }),
			),
		),
	),
	AppStore.cells.refreshes.sent_by(
		Engine.on_post(
			|_| [Engine.timer(0)],
			Engine.react(
				|_, result| match result {
					Ok(at_ms) => AppStore.clocked(at_ms)
					_ => []
				},
			),
		),
	),
]

page_class = "app-shell"

panel_class = "panel grid gap-4 p-4"

note_class = "card gap-3 p-4"

toolbar_class = "flex flex-wrap items-center gap-2"

## Online/offline is this app's central condition, so it is a banner rather
## than a line of status text. Both the tone and the sentence come off the
## same `online` field.
network_class : Bool -> Str
network_class = |online| if (online) "notice notice-ok" else "notice notice-warn"

auto_class : Bool -> Str
auto_class = |auto| if (auto) "badge badge-ok" else "badge badge-warn"

## Badge tone per note, derived from the same `Notes.Status` tag that
## produces the badge's caption, so the colour can never disagree with the
## word.
status_class : Notes.Status -> Str
status_class = |status|
	match status {
		Draft => "badge badge-neutral"
		Queued => "badge badge-warn"
		Syncing => "badge badge-warn"
		Synced => "badge badge-ok"
		Failed => "badge badge-danger"
	}

## A failed note has to offer its retry where the failure is shown, so the
## retry control is loud exactly while it is the thing to do.
retry_class : Notes.Status -> Str
retry_class = |status|
	match status {
		Failed => "button-danger button-sm"
		_ => "button button-sm"
	}

## One metric tile. A count is a label and a number, not a sentence.
stat : { label : Str, value : Signal(ctx, Str), id : Str } -> Elem(ctx)
stat = |{ label, value, id }| Html.div({ class: "stat" }, [Html.p({ class: "stat-label" }, [Engine.text(label)]), Html.p({ class: "stat-value", attrs: [Engine.test_id(id)] }, [Html.text(value)])])

## A checkbox draws no caption of its own, so the visible label is next to
## it.
check_row : Str, Signal(ctx, Bool), Engine.HandlerOf(ctx, Bool) -> Elem(ctx)
check_row = |label, checked, changed| Html.div({ class: "check-row" }, [Html.checkbox({ label: Engine.const(label), checked, on_change: changed, class: "checkbox" }), Engine.text(label)])

## One note, a row of the list. Its handlers name the note by the row's
## key, read when the event fires, and write the board through the store's
## decisions: a row needs nothing handed to it.
note_card : RowRef(ctx, Notes.Row) -> Elem(Row(ctx, Notes.Row))
	where [ctx.store : () -> Engine.Reach(ctx, _)]
note_card = |row| {
	key = row.key()
	named = |prefix| key.map(|k| "${prefix} ${k}")
	status = row.field(|r| r.status)
	act = |decide| Engine.handle_by(key, |id, _| decide(id))
	Engine.element(
		"section",
		[Engine.attr_s("aria-label", named("Note")), Engine.class(note_class), Engine.attr_s("data-status", status.map(Notes.status_code))],
		[
			Html.div(
				{ class: "flex flex-wrap items-center justify-between gap-2" },
				[
					Html.h2({ class: "card-title" }, [Html.text(named("Note"))]),
					Html.p({ class: status.map(status_class), attrs: [Engine.test_id_s(key.map(|k| "status-${k}"))] }, [Html.text(status.map(Notes.status_title))]),
				],
			),
			Html.div(
				{ class: "field" },
				[
					Html.p({ class: "field-label" }, [Html.text(named("Body"))]),
					Html.input({
						label: named("Body"),
						value: row.field(|r| r.body),
						on_input: Engine.handle_by(key, |id, text| AppStore.edited({ id, text })),
						class: "input",
						attrs: [Engine.attr("placeholder", "Generator hours 128")],
					}),
				],
			),
			Html.p({ class: "hint numeric" }, [Html.text(row.field(|r| r.detail))]),
			Engine.element(
				"time",
				[
					Engine.test_id_s(key.map(|id| "captured-${id}")),
					Engine.class("hint numeric"),
					Engine.attr_presence(
						"datetime",
						row.field(
							|note| match note.captured {
								Unknown => Absent
								Awaiting => Absent
								At(at_ms) => match Time.utc_text(at_ms) {
									Ok(text) => Present(text)
									Err(_) => Absent
								}
							},
						),
					),
				],
				[
					Engine.text_s(
						{ captured: row.field(|note| note.captured), now_ms: AppStore.cells.clock.signal(), locale: AppStore.cells.locale.signal() }.Engine.Signal.map(
							|{ captured, now_ms, locale }| capture_caption({ captured, now_ms, zone: locale.zone, language: locale.language }),
						),
					),
				],
			),
			Html.div(
				{ class: Engine.const(toolbar_class) },
				[
					Html.button({ disabled: row.field(|r| r.queue_disabled), class: "button button-sm", on_click: act(AppStore.queued) }, [Html.text(named("Queue note"))]),
					Html.button({ disabled: row.field(|r| r.retry_disabled), class: status.map(retry_class), on_click: act(AppStore.retried) }, [Html.text(named("Retry note"))]),
					Html.button({ class: "button-ghost button-sm", on_click: act(AppStore.promoted) }, [Html.text(named("Promote note"))]),
					Html.button({ class: "button-ghost button-sm", on_click: act(AppStore.deleted) }, [Html.text(named("Delete note"))]),
				],
			),
		],
	)
}

## Lane `slot`: send its request's token whenever the lane starts a new
## generation; the result settles the lane unless a newer send superseded
## it.
sync_lane : U64 -> Elem(ctx)
	where [ctx.store : () -> Engine.Reach(ctx, _)]
sync_lane = |slot| Engine.watch(
	AppStore.cells.board.signal().map(|b| Notes.issue_at(b, slot)),
	|issue| match issue.request {
		Send(token) => [Engine.http_body({ method: "POST", url: "/api/notes/sync", headers: [], body: token })]
		Idle => []
	},
	Engine.react(
		|issue, res| {
			accepted = match (issue.request, res) {
				(Send(token), Ok(body)) => body == token
				_ => False
			}
			AppStore.answered({ slot, issue, accepted })
		},
	),
)

## The connection, auto-sync and the outbox at a glance, with the two
## switches. The environment snapshot reports whether storage is available.
sync_status : Signal(ctx, List(Notes.Row)) -> Elem(ctx)
	where [ctx.store : () -> Engine.Reach(ctx, _)]
sync_status = |rows| {
	board = AppStore.cells.board.signal()
	online = board.map(|b| b.online)
	auto = board.map(|b| b.auto)
	Html.section(
		{
			label: "Sync status",
			class: Engine.const(panel_class),
			attrs: [Engine.attr_s("data-network", online.map(|on| if (on) "online" else "offline"))],
		},
		[
			Html.p({ class: online.map(network_class), attrs: [Engine.test_id("network")] }, [Html.text(online.map(Notes.network_text))]),
			Html.div(
				{ class: "stat-grid" },
				[
					stat({ label: "Outbox", value: rows.map(|r| Notes.outbox_count(r).to_str()), id: "outbox-count" }),
					stat({ label: "Syncing", value: rows.map(Notes.syncing_text), id: "syncing" }),
					stat({ label: "Failed", value: rows.map(|r| Notes.count_status(r, Failed).to_str()), id: "failed-count" }),
					stat({ label: "Synced", value: rows.map(|r| Notes.count_status(r, Synced).to_str()), id: "synced-count" }),
				],
			),
			Html.div(
				{ class: "toolbar justify-between border-t border-zinc-200 pt-3" },
				[
					Html.div(
						{ class: Engine.const(toolbar_class) },
						[
							check_row("Sync automatically", auto, Engine.handle(|checked| AppStore.auto_set(checked))),
							check_row("Hide synced notes", AppStore.cells.hide_synced.signal(), Engine.handle(|checked| AppStore.synced_hidden(checked))),
						],
					),
					Html.div(
						{ class: Engine.const(toolbar_class) },
						[
							Html.p({ class: auto.map(auto_class), attrs: [Engine.test_id("auto-sync")] }, [Html.text(auto.map(Notes.auto_text))]),
							Html.p({ class: "badge badge-neutral numeric", attrs: [Engine.test_id("capacity")] }, [Html.text(rows.map(Notes.capacity_text))]),
						],
					),
				],
			),
			Html.p({ class: "hint", attrs: [Engine.test_id("storage-notice")] }, [Html.text(AppStore.cells.storage_available.signal().map(Notes.storage_notice))]),
		],
	)
}

## The box a new note is typed in. Saving is one decision over the draft
## as it stands when the button is clicked.
capture : Signal(ctx, List(Notes.Row)) -> Elem(ctx)
	where [ctx.store : () -> Engine.Reach(ctx, _)]
capture = |rows| {
	draft = AppStore.cells.draft.signal()
	Html.section(
		{ label: "Capture", class: Engine.const(panel_class) },
		[
			Html.h2({ class: "panel-title" }, ["New note"]),
			Html.div(
				{ class: "field" },
				[
					Html.p({ class: "field-label" }, ["Note body"]),
					Html.textarea({
						label: "Note body",
						value: draft,
						on_input: Engine.handle(AppStore.drafted),
						class: "input textarea",
						attrs: [Engine.attr("placeholder", "Pump pressure 4.2 bar at the west wellhead")],
					}),
				],
			),
			Html.button(
				{
					disabled: { draft, rows, ready: AppStore.cells.ready.signal() }.Engine.Signal.map(|reading| !reading.ready or Notes.draft_body(reading.draft) == "" or Notes.is_full(reading.rows)),
					class: "button-primary justify-self-start",
					on_click: Engine.handle_by(
						{ draft: draft, id: AppStore.cells.board.signal().map(Notes.next_id), has_room: rows.map2(AppStore.cells.ready.signal(), |all, ready| ready and !Notes.is_full(all)) }.Engine.Signal,
						|reading, _| AppStore.saved(reading),
					),
				},
				["Save note"],
			),
		],
	)
}

## How many notes wait in the outbox.
outbox : Signal(ctx, List(Notes.Row)) -> Elem(ctx)
outbox = |rows| Html.section(
	{ label: "Outbox", class: Engine.const(panel_class) },
	[
		Html.h2({ class: "panel-title" }, ["Outbox"]),
		Engine.when(
			rows.map(|r| Notes.outbox_count(r) == 0),
			|| Html.p({ class: "empty-state" }, ["Outbox is empty"]),
			|| Html.p({ class: "notice notice-info", attrs: [Engine.test_id("outbox-detail")] }, [Html.text(rows.map(Notes.outbox_text))]),
		),
	],
)

## The captured notes, without the synced ones while they are hidden.
captured_notes : Signal(ctx, List(Notes.Row)) -> Elem(ctx)
	where [ctx.store : () -> Engine.Reach(ctx, _)]
captured_notes = |rows| {
	shown = rows.map2(AppStore.cells.hide_synced.signal(), |all, hide| if (hide) all.keep_if(|r| r.status != Synced) else all)
	Html.section(
		{ label: "Notes", class: Engine.const(panel_class) },
		[
			Html.h2({ class: "panel-title" }, ["Captured notes"]),
			Engine.when(
				rows.map(|r| r.is_empty()),
				|| Html.p({ class: "empty-state" }, ["No notes captured yet. Write one above — it will save even while you are offline."]),
				|| Html.div({ class: "grid gap-3" }, [Engine.each(shown.map(|list| Engine.Rows.distinct(list, |r| r.id)), note_card)]),
			),
		],
	)
}

## The app handles an offset outside the saved zone span and a date outside
## its small calendar explicitly, without guessing a current offset.
capture_caption : { captured : Notes.Captured, now_ms : I64, zone : Engine.Zone, language : Str } -> Str
capture_caption = |{ captured, now_ms, zone, language }| match captured {
	Unknown => "Capture time unknown"
	Awaiting => "just now"
	At(at_ms) => {
		age = Time.relative({ now_ms, captured_ms: at_ms })
		match zone.offset_at(at_ms) {
			Err(OutsideZone) => "Captured outside saved time zone · ${age}"
			Ok(offset_minutes) => match Time.clock_text({ at_ms, offset_minutes, language }) {
				Ok(clock) => "Captured ${clock} · ${age}"
				Err(OutsideCalendar) => "Captured outside supported calendar · ${age}"
			}
		}
	}
}

## A missing old sample is honest about its age; only a new pending save
## uses the provisional caption while its timer can still answer.
expect {
	[Unknown, Awaiting].map(|captured| capture_caption({ captured, now_ms: 180000, zone: Engine.utc, language: "en-AU" })) == ["Capture time unknown", "just now"]
}
