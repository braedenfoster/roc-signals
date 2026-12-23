import engine.Engine exposing [Attr, Elem, HandlerOf, Signal]
import RovingFocus

## A toolbar without a look: a row of actions with one tab stop. Arrow keys
## reach disabled actions too, so people can find them.
Toolbar := [].{
	Action(ctx) := { label : Str, disabled : Bool ?? False, on_click : HandlerOf(ctx, Engine.Click) }

	Props(ctx) := {
		## Unique on the page. The root has it.
		id : Signal(ctx, Str),
		label : Signal(ctx, Str),
	}

	## Put each item's `attrs` on a button.
	Parts(ctx) : { root : RovingFocus.Root(ctx), items : List({ label : Str, attrs : List(Attr(ctx)) }) }

	view : Props(ctx), List(Action(ctx)), (Parts(RovingFocus.Inside(ctx)) -> Elem(RovingFocus.Inside(ctx))) -> Elem(ctx)
	view = |props, actions, render| RovingFocus.view(
		{ id: props.id, orientation: Horizontal, focusable: actions.map(|_| True) },
		|roving| render({
			root: |tag, attrs, children| (roving.root)(tag, [Engine.attr("role", "toolbar"), Engine.attr_s("id", RovingFocus.outside(props.id)), Engine.attr_s("aria-label", RovingFocus.outside(props.label))].concat(attrs), children),
			items: actions.map_with_index(
				|action, index| { label: action.label, attrs: (if (action.disabled) [Engine.attr("aria-disabled", "true")] else [Engine.on_click(RovingFocus.outside(action.on_click))]).concat(roving.items.get(index) ?? []) },
			),
		}),
	)

	## Use an outside signal or handler inside `render`.
	outside : a -> b
		where [a.lift : a -> c, c.lift : c -> b]
	outside = |value| RovingFocus.outside(value)
}
