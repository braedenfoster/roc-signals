import pf.Engine exposing [Elem, In, Root, State]
import pf.Html

## Current-step delivery without cancellation, including surviving root
## reactions and the skipped writes of a disposed local state.
CurrentApp := [].{
	Question : { text : Str, slots : U64 }
	S : { question : Str, multiple : Bool, shown : Bool, answers : List(Str), progress : Str, local : Bool }

	initial : S
	initial = { question: "", multiple: False, shown: True, answers: [], progress: "none", local: False }

	question_of : S -> Question
	question_of = |s| { text: s.question, slots: if (s.multiple) 2 else 1 }

	requests : Question -> List(Engine.Ask(Str, Engine.HttpError))
	requests = |asked| {
		var $requests = []
		if asked.text == "redirect" {
			$requests = [Engine.command(Engine.replace("/current/next")), Engine.again({}).map_ok(|_| "follow"), Engine.again({}).map_ok(|_| "follow")]
		} else if !asked.text.is_empty() {
			for slot in 0..<asked.slots {
				$requests = $requests.append(Engine.http_body({ url: "/current/${asked.text}/${slot.to_str()}" }).map_ok(|body| "${slot.to_str()}:${body}"))
			}
		}
		$requests
	}

	answered : S, { asked : Question, result : Try(Str, Engine.HttpError) } -> S
	answered = |s, { asked, result }| {
		answer = match result {
			Ok(body) => body
			Err(error) => Str.inspect(error)
		}
		{ ..s, question: if (asked.text == "redirect") "after" else s.question, answers: s.answers.append("${asked.text}:${answer}") }
	}

	## The local count after one of its results: an answer advances it,
	## which asks again; a failure leaves it. Advancing on a failure too
	## would be a feedback loop, since the in-flight cap answers `Refused`
	## in a follow-up turn of the same call: with the table full of the
	## requests this site keeps, each refusal would ask again and be
	## refused again.
	local_answered : U64, U64, Try(Str, Engine.HttpError) -> U64
	local_answered = |value, _, result| match result {
		Ok(_) => value + 1
		Err(_) => value
	}

	local_view : {} -> Elem(ctx)
	local_view = |_| Engine.state(
		1.U64,
		|local| Html.div(
			{},
			[
				Html.button({ on_click: local.update(|n| n + 1) }, ["Advance local"]),
				Html.p({ attrs: [Engine.test_id("local-value")] }, [Html.text(local.signal().map(|n| n.to_str()))]),
				Engine.keep_current(local.signal(), |value| [Engine.http_body({ url: "/current/local/${value.to_str()}" })], local.on_result(CurrentApp.local_answered)),
			],
		),
	)

	view : State(In(Root, S), S) -> Elem(In(Root, S))
	view = |state| {
		value = state.signal()
		Html.div(
			{},
			[
				Html.input({ label: "Question", value: value.map(|s| s.question), on_input: state.set_value(|s, text| { ..s, question: text }) }),
				Html.checkbox({ label: "Shown", checked: value.map(|s| s.shown), on_change: state.set_value(|s, shown| { ..s, shown }) }),
				Html.checkbox({ label: "Two requests", checked: value.map(|s| s.multiple), on_change: state.set_value(|s, multiple| { ..s, multiple }) }),
				Html.button({ on_click: state.update(|s| { ..s, shown: False, question: "B" }) }, ["Hide and choose B"]),
				Html.button({ on_click: state.update(|s| { ..s, local: True }) }, ["Open local"]),
				Html.button({ on_click: state.update(|s| { ..s, local: False }) }, ["Close local"]),
				Html.button({ on_click: state.update(|_| CurrentApp.initial) }, ["Reset"]),
				Html.p({ attrs: [Engine.test_id("site-status")] }, [Html.text(value.map(|s| if (s.shown) "shown" else "hidden"))]),
				Html.p({ attrs: [Engine.test_id("local-status")] }, [Html.text(value.map(|s| if (s.local) "open" else "closed"))]),
				Html.p({ attrs: [Engine.test_id("answers")] }, [Html.text(value.map(|s| if (s.answers.is_empty()) "no results" else Str.join_with(s.answers, "|")))]),
				Html.p({ attrs: [Engine.test_id("progress")] }, [Html.text(value.map(|s| s.progress))]),
				Engine.when(
					value.map(|s| s.shown),
					|| Engine.keep_current(
						value.map(CurrentApp.question_of),
						CurrentApp.requests,
						state.on_result(|s, asked, result| CurrentApp.answered(s, { asked, result })).with_progress({ every_ms: 1 }, state.on_progress(|s, asked, transfer| { ..s, progress: "${asked.text}:${transfer.done.to_str()}" })),
					),
					|| Engine.text(""),
				),
				Engine.when(value.map(|s| s.local), || CurrentApp.local_view({}), || Engine.text("")),
			],
		)
	}

	program : Engine.Program
	program = Engine.program(|| Engine.state(CurrentApp.initial, CurrentApp.view))
}
