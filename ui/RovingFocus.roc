import engine.Engine exposing [Attr, Elem, HandlerOf, In, Outbox, Posts, Signal]

## Arrow-key focus over a fixed list of items, as one stop of the Tab key.
## The base the other behaviors and the primitives are made from.
RovingFocus := [].{
	Orientation := [Horizontal, Vertical, Both]

	Move := [Next, Previous, First, Last]

	Position : [At(U64), Nowhere]

	## The context inside: the focus to send, then the item focus was last on.
	Inside(ctx) : In(In(ctx, Posts(Str)), U64)

	Selection(ctx) := [FocusOnly, Follows({ at : Signal(ctx, Position), on_move : HandlerOf(ctx, U64) })]

	Props(ctx) := {
		## Unique on the page.
		id : Signal(ctx, Str),

		## One entry for each item, in order: whether the arrow keys reach it.
		focusable : List(Bool),
		orientation : Orientation ?? Both,

		## `FocusOnly` for a toolbar; `Follows` where moving also selects.
		selection : Selection(ctx) ?? FocusOnly,

		## Give the items' labels to let a letter or digit move to the next
		## item that starts with it.
		typeahead : List(Str) ?? [],
	}

	## The element around the items: a tag, your attributes and your children.
	Root(ctx) : Engine.Tag, List(Attr(ctx)), List(Elem(ctx)) -> Elem(ctx)

	## `root` draws the container. Post a reference to `focus` to focus its
	## element, in the turn of any event.
	Parts(ctx) : { root : Root(ctx), items : List(List(Attr(ctx))), focus : Outbox(ctx, Str) }

	## Use an outside signal or handler inside `render`.
	outside : a -> c
		where [a.lift : a -> b, b.lift : b -> c]
	outside = |value| value.lift().lift()

	view : Props(ctx), (Parts(Inside(ctx)) -> Elem(Inside(ctx))) -> Elem(ctx)
	view = |props, render| {
		reachable = props.focusable.map_with_index(|on, index| { on, index }).keep_if(|item| item.on).map(|item| item.index)
		first = reachable.first() ?? 0
		Engine.outbox(
			Engine.on_post(|to| [Engine.command(Focus(to))], Engine.ignore({})),
			|sending| Engine.state(
				first,
				|last| {
					focus = sending.lift()
					id = RovingFocus.outside(props.id)
					tab_stop = match props.selection {
						FocusOnly => last.signal()
						Follows({ at, .. }) => RovingFocus.outside(at).map(|position| RovingFocus.stop({ reachable, position }))
					}
					items = props.focusable.map_with_index(
						|_, index| {
							land = |key| if (moves.contains(key.key)) RovingFocus.target({ reachable, from: index, move: move_of(key) }) else RovingFocus.typed({ labels: props.typeahead, reachable, from: index, key: key.key })
							step = focus.post_by(id, |prefix, key| [RovingFocus.item_ref(prefix, land(key))])
							on_key = match props.selection {
								FocusOnly => step
								Follows({ on_move, .. }) => RovingFocus.outside(on_move).from_payload_by(Engine.const({}), |_, key| land(key)).also(step)
							}
							[
								Engine.attr_s("tabindex", tab_stop.map(|at| if (at == index) "0" else "-1")),
								Engine.ref_s(id.map(|prefix| RovingFocus.item_ref(prefix, index))),
								Engine.on_key({ keymap: Engine.const(keymap(props.orientation, !props.typeahead.is_empty())) }, on_key),
								Engine.on("focus", last.update(|_| index)),
							]
						},
					)
					render({ root: Engine.element, items, focus })
				},
			),
		)
	}

	item_ref : Str, U64 -> Str
	item_ref = |id, index| "${id}-item-${index.to_str()}"

	## Where a typed character lands: the next reachable item whose label starts
	## with it, or `from` when there is none.
	typed : { labels : List(Str), reachable : List(U64), from : U64, key : Str } -> U64
	typed = |{ labels, reachable, from, key }| {
		hits = reachable.keep_if(|index| starts(labels.get(index) ?? "", key))
		hits.find_first(|index| index > from) ?? (hits.first() ?? from)
	}

	## Where a move from `from` lands: along the reachable items, wrapping.
	target : { reachable : List(U64), from : U64, move : Move } -> U64
	target = |{ reachable, from, move }| {
		first = reachable.first() ?? from
		last = reachable.last() ?? from
		match move {
			First => first
			Last => last
			Next => reachable.find_first(|index| index > from) ?? first
			Previous => reachable.keep_if(|index| index < from).last() ?? last
		}
	}

	## The item the Tab key reaches: the selected one, or the first reachable
	## one when nothing reachable is selected.
	stop : { reachable : List(U64), position : Position } -> U64
	stop = |{ reachable, position }| match position {
		At(index) => if (reachable.contains(index)) index else reachable.first() ?? 0
		Nowhere => reachable.first() ?? 0
	}
}

## Every key that moves focus, whatever the orientation.
moves : List(Str)
moves = ["ArrowRight", "ArrowLeft", "ArrowDown", "ArrowUp", "Home", "End"]

characters : List(Str)
characters = "a b c d e f g h i j k l m n o p q r s t u v w x y z 0 1 2 3 4 5 6 7 8 9".split_on(" ")

lower : U8 -> U8
lower = |byte| if (byte >= 65 and byte <= 90) byte + 32 else byte

starts : Str, Str -> Bool
starts = |label, key| match (label.to_utf8().first(), key.to_utf8().first()) {
	(Ok(a), Ok(b)) => lower(a) == lower(b)
	_ => False
}

keymap : RovingFocus.Orientation, Bool -> Engine.Keymap
keymap = |orientation, typeahead| {
	arrows = match orientation {
		Horizontal => ["ArrowRight", "ArrowLeft"]
		Vertical => ["ArrowDown", "ArrowUp"]
		Both => ["ArrowRight", "ArrowLeft", "ArrowDown", "ArrowUp"]
	}
	Engine.Keymap.prevent(arrows.concat(["Home", "End"]).concat(if (typeahead) characters else []).map(Engine.Chord.plain))
}

move_of : Engine.Key -> RovingFocus.Move
move_of = |key| match key.key {
	"ArrowRight" => Next
	"ArrowDown" => Next
	"ArrowLeft" => Previous
	"ArrowUp" => Previous
	"Home" => First
	_ => Last
}

expect RovingFocus.target({ reachable: [0, 2, 3], from: 0, move: Next }) == 2
expect RovingFocus.target({ reachable: [0, 2, 3], from: 3, move: Next }) == 0
expect RovingFocus.target({ reachable: [0, 2, 3], from: 0, move: Previous }) == 3
expect RovingFocus.target({ reachable: [0, 2, 3], from: 2, move: First }) == 0
expect RovingFocus.stop({ reachable: [1, 2], position: Nowhere }) == 1
expect RovingFocus.stop({ reachable: [1, 2], position: At(0) }) == 1
expect RovingFocus.stop({ reachable: [1, 2], position: At(2) }) == 2
expect RovingFocus.typed({ labels: ["Rename", "Copy", "Remove"], reachable: [0, 1, 2], from: 0, key: "r" }) == 2
expect RovingFocus.typed({ labels: ["Rename", "Copy", "Remove"], reachable: [0, 1], from: 0, key: "R" }) == 0
expect RovingFocus.typed({ labels: ["Rename", "Copy"], reachable: [0, 1], from: 1, key: "z" }) == 1
