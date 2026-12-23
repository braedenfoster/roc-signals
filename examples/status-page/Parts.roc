import pf.Engine exposing [Elem, Signal]
import pf.Html

## Pieces of markup the page and the live panel both draw.
Parts := [].{

	## The classes of one panel of the page.
	panel_class : Str
	panel_class = "panel grid gap-4 p-5"

	## One label-and-number metric. The `test_id` sits on the value, so a spec
	## reads the number the page shows rather than a sentence built for the
	## spec.
	metric : Str, Str, Signal(ctx, Str) -> Elem(ctx)
	metric = |id, label, value| Html.div({ class: "stat" }, [Html.p({ class: "stat-label" }, [Engine.text(label)]), Html.p({ label: Engine.const(label), class: "stat-value numeric", attrs: [Engine.test_id(id)] }, [Html.text(value)])])

	## Keep the figure's space while the placeholder is replaced and the
	## custom element waits for its renderer.
	chart : { id : Str, label : Str, height : U16, figure : Signal(ctx, Str) } -> Elem(ctx)
	chart = |{ id, label, height, figure }| Html.div(
		{ attrs: [Engine.attr("style", "min-height:${height.to_str()}px")] },
		[
			Html.placeholder(
				{},
				"<div></div>",
				|| Engine.element(
					"plume-chart",
					[
						Engine.class("block"),
						Engine.attr("role", "group"),
						Html.aria_label(Engine.const(label)),
						Engine.test_id(id),
						Engine.attr_s("data-figure", figure),
					],
					[],
				),
			),
		],
	)
}
