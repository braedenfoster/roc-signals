import engine.Engine exposing [Attr, Elem, HandlerOf, In, Signal]
import RovingFocus

## A menu of actions without a look, and the trigger that opens it. Built from `RovingFocus` and the
## browser's popover, which closes it on a press outside.
Menu := [].{
	Action(ctx) := { label : Str, disabled : Bool ?? False, on_select : HandlerOf(ctx, Engine.Click) }

	Props(ctx) := {
		## Unique on the page, and usable in a CSS name: letters, digits and `-`.
		## The trigger has it.
		id : Signal(ctx, Str),
		label : Signal(ctx, Str),
	}

	## The context inside a menu: whether it is open, then its focus.
	Inside(ctx) : In(In(ctx, Bool), RovingFocus.Focus)

	Parts(ctx) : {
		## The menu's label, ready to draw.
		label : Signal(ctx, Str),

		## Put these on a button.
		trigger : List(Attr(ctx)),

		## Draws the menu from your attributes and children. Place it with
		## `position-area` in CSS: it is anchored to the trigger.
		content : List(Attr(ctx)), List(Elem(ctx)) -> Elem(ctx),

		## Put each one's `attrs` on a button.
		items : List({ label : Str, attrs : List(Attr(ctx)) }),
		open : Signal(ctx, Bool),
	}

	## Use an outside signal or handler inside `render`.
	outside : a -> c
		where [a.lift : a -> b, b.lift : b -> c]
	outside = |value| value.lift().lift()

	view : Props(ctx), List(Action(ctx)), (Parts(Inside(ctx)) -> Elem(Inside(ctx))) -> Elem(ctx)
	view = |props, actions, render| Engine.state(
		False,
		|shown| RovingFocus.view(
			{ id: props.id.lift(), orientation: Vertical, focusable: actions.map(|_| True), typeahead: actions.map(|action| action.label) },
			|roving| {
				id = Menu.outside(props.id)
				open = shown.lift()
				focus_item = |index| RovingFocus.send(roving.focus, id.map(|at| RovingFocus.item_ref(at, index)))
				trigger_ref = "${id}-trigger"
				last = if (actions.is_empty()) 0 else actions.len() - 1
				# Focus goes back by command, not by the popover: Safari does not
				# focus a button on a click, so the popover would have no place
				# to return to.
				leave_click = open.update(|_| False).also(RovingFocus.send(roving.focus, trigger_ref))
				leave_key = open.update(|_| False).also(RovingFocus.send(roving.focus, trigger_ref))
				render({
					label: Menu.outside(props.label),
					open: open.signal(),
					trigger: [
						Engine.attr_s("id", id),
						Engine.attr("aria-haspopup", "menu"),
						Engine.attr_s("aria-expanded", open.signal().map(|on| if (on) "true" else "false")),
						Engine.attr_s("style", "anchor-name:--${id}"),
						Engine.ref_s(trigger_ref),
						Engine.on_click(open.update(|on| !on).also(focus_item(0))),
						Engine.on_key(
							{ keymap: Engine.const(Engine.Keymap.prevent(["ArrowDown", "ArrowUp"].map(Engine.Chord.plain))) },
							open.update(|_| True).also(roving.focus.set_value_by(id, |held, at, key| { ..held, box: held.box.post(RovingFocus.item_ref(at, if (key.key == "ArrowUp") last else 0)) })),
						),
					],
					content: |attrs, children| Engine.popover_element({
						label: Menu.outside(props.label),
						open: open.signal(),
						on_toggle: open.set_value(|_, now| now),
						dismiss: Auto,
						attrs: [
							Engine.attr("role", "menu"),
							Engine.attr_s("style", "position-anchor:--${id}"),
							Engine.on_key({ keymap: Engine.const(Engine.Keymap.prevent([Engine.Chord.plain("Escape")]).concat(Engine.Keymap.keep([Engine.Chord.plain("Tab")]))) }, leave_key),
						].concat(attrs),
						children: children.append(roving.sender),
					}),
					items: actions.map_with_index(
						|action, index| {
							label: action.label,
							attrs: [
								Engine.attr("role", "menuitem"),
								if (action.disabled) Engine.attr("aria-disabled", "true") else Engine.on_click(Menu.outside(action.on_select).also(leave_click)),
							].concat(roving.items.get(index) ?? []),
						},
					),
				})
			},
		),
	)
}
