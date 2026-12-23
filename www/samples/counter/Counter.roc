# region imports
import pf.Engine exposing [Elem, In, Root, State]
import pf.Html
# endregion imports

## A counter: one piece of state and two buttons that change it.
Counter := [].{
	# region view
	## Inside the counter's state: one local state holding an `I64`.
	Ctx : In(Root, I64)

	## The program both platforms run.
	program : Engine.Program
	program = Engine.program_startup({}, Engine.entries({ fallback: Some("/") }, [{ path: "/", route: 0.U8 }]), |_route| Engine.state(0, Counter.view))

	view : State(Ctx, I64) -> Elem(Ctx)
	view = |count|
		Html.div(
			{ class: "counter" },
			[
				Html.button({ label: "Decrement", on_click: count.update(|n| n - 1) }, ["-"]),
				Html.span({ attrs: [Engine.test_id("count")] }, ["${count.signal()}"]),
				Html.button({ label: "Increment", on_click: count.update(|n| n + 1) }, ["+"]),
			],
		)
	# endregion view
}
