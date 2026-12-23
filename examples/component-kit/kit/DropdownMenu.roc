import pf.Engine exposing [Elem]
import pf.Html
import ui.Menu
import Button

## A button that opens a menu of actions.
DropdownMenu := [].{

	## A menu, as `DropdownMenu.view({ id, label }, [{ label, on_select }])`.
	view : Menu.Props(ctx), List(Menu.Action(ctx)) -> Elem(ctx)
	view = |props, actions| Menu.view(
		props,
		actions,
		|{ label, trigger, content, items, .. }| Html.div(
			{},
			[
				Html.button({ class: Engine.const(Button.class(Outline, Default)), type: Button, attrs: trigger }, [Html.text(label)]),
				content(
					[Engine.class("kit-menu")],
					items.map(|item| Html.button({ class: "kit-menu-item", type: Button, attrs: item.attrs }, [Engine.text(item.label)])),
				),
			],
		),
	)
}
