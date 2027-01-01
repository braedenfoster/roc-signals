import pf.Engine
import pf.Html
import ui.Menu
import ui.RadioGroup
import ui.Tabs
import ui.Toolbar

PrimitivesApp := [].{
	program : Engine.Program
	program = Engine.program(|| Engine.state(start, page))
}

Section := [Profile, Billing, Team].{
	is_eq : _
}

Size := [Small, Medium, Large].{
	is_eq : _
}

Model : { section : Section, size : Size, log : Str }

start : Model
start = { section: Profile, size: Small, log: "" }

page : Engine.State(Engine.In(Engine.Root, Model), Model) -> Engine.Elem(Engine.In(Engine.Root, Model))
page = |model| {
	now = model.signal()
	did = |what| model.update(|held| { ..held, log: "${held.log}${what};" })
	sections : List(Tabs.Tab(Section))
	sections = [{ value: Profile, label: "Profile" }, { value: Billing, label: "Billing", disabled: True }, { value: Team, label: "Team" }]
	tabs : Tabs.Props(Engine.In(Engine.Root, Model), Section)
	tabs = { id: "sections", label: "Sections", value: now.map(|held| held.section), on_change: model.set_value(|held, section| { ..held, section }) }
	Html.div(
		{},
		[
			Html.button({ on_click: did("before") }, ["Before"]),
			Tabs.list(tabs, sections, |{ root, items }| root("div", [], items.map(|item| Html.button({ attrs: item.attrs }, [Engine.text(item.tab.label)])))),
			Html.div({ attrs: Tabs.panel(tabs, sections) }, [Html.text(now.map(|held| section_text(held.section)))]),
			RadioGroup.view(
				{ id: "sizes", label: "Size", value: now.map(|held| held.size), on_change: model.set_value(|held, size| { ..held, size }) },
				[{ value: Small, label: "Small" }, { value: Medium, label: "Medium", disabled: True }, { value: Large, label: "Large" }],
				|{ root, items }| root("div", [], items.map(|item| Html.button({ attrs: item.attrs }, [Engine.text(item.radio.label)]))),
			),
			Toolbar.view(
				{ id: "format", label: "Format" },
				[{ label: "Bold", on_click: did("bold") }, { label: "Undo", disabled: True, on_click: did("undo") }, { label: "Italic", on_click: did("italic") }],
				|{ root, items }| root("div", [], items.map(|item| Html.button({ attrs: item.attrs }, [Engine.text(item.label)]))),
			),
			Menu.view(
				{ id: "file", label: "File" },
				[{ label: "Rename", on_select: did("rename") }, { label: "Archive", disabled: True, on_select: did("archive") }, { label: "Remove", on_select: did("remove") }],
				|{ label, trigger, content, items, .. }| Html.div(
					{},
					[
						Html.button({ attrs: trigger }, [Html.text(label)]),
						content([], items.map(|item| Html.button({ attrs: item.attrs }, [Engine.text(item.label)]))),
						Html.p({ attrs: [Engine.test_id("outside")] }, [Html.text(Menu.outside(now.map(|held| held.log)))]),
					],
				),
			),
			Html.p({ attrs: [Engine.test_id("log")] }, [Html.text(now.map(|held| held.log))]),
		],
	)
}

section_text : Section -> Str
section_text = |section| match section {
	Profile => "Your profile"
	Billing => "Your billing"
	Team => "Your team"
}
