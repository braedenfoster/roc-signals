import pf.Engine exposing [Elem, Root]
import pf.Html

## A URL fixture that keeps the raw values an author wrote separate from
## locations received at boot and on history traversal. The browser, or the
## native oracle, performs serialization; this app has no URL encoder.
LocationApp := [].{
	view : Engine.Boot -> Elem(Root)
	view = |boot| Engine.state(
		{ location: boot.url, pushes: 0.U64, replacements: 0.U64, normalizes: 0.U64, empty_pushes: 0.U64, empty_replaces: 0.U64, blanks: 0.U64, pipes: 0.U64, empty_queries: 0.U64, empty_fragments: 0.U64, traversals: 0.U64 },
		|st| Html.div(
			{ class: "locations" },
			[
				Html.p({ attrs: [Engine.test_id("received-location")] }, [Html.text(st.signal().map(|s| s.location))]),
				Html.p({ attrs: [Engine.test_id("url-replacements")] }, [Html.text(st.signal().map(|s| s.replacements.to_str()))]),
				Html.p({ attrs: [Engine.test_id("url-traversals")] }, [Html.text(st.signal().map(|s| s.traversals.to_str()))]),
				Engine.watch(
					Engine.const({}),
					|_| [Engine.popstate({})],
					st.on_result(
						|s, _, result| match result {
							Ok(location) => { ..s, location, traversals: s.traversals + 1 }
							_ => s
						},
					),
				),
				Html.button({ on_click: st.update(|s| { ..s, pushes: s.pushes + 1 }) }, ["Push raw URL"]),
				Engine.watch_changes(st.signal().map(|s| s.pushes), |_| [Engine.command(Engine.push("?p=café au lait\"'`{}#p=\"<>`{}"))], Engine.ignore({})),
				Html.button({ on_click: st.update(|s| { ..s, replacements: s.replacements + 1 }) }, ["Replace raw URL"]),
				Engine.watch_changes(st.signal().map(|s| s.replacements), |_| [Engine.command(Engine.replace("#r=café au lait\"<>`{}'?#"))], Engine.ignore({})),
				Html.button({ on_click: st.update(|s| { ..s, normalizes: s.normalizes + 1 }) }, ["Push preprocessed query"]),
				Engine.watch_changes(st.signal().map(|s| s.normalizes), |_| [Engine.command(Engine.push("\u(0001) \t?clean=ca\tfé au\r lait\n#value=é\u(001f) "))], Engine.ignore({})),
				Html.link({ href: " \u(0001)\t next ca\tfé?word=ça\r va\n#tag=é\u(001f) ", attrs: [Engine.attr("style", "display:block")] }, ["Follow preprocessed relative path"]),
				Html.button({ on_click: st.update(|s| { ..s, empty_pushes: s.empty_pushes + 1 }) }, ["Push empty URL"]),
				Engine.watch_changes(st.signal().map(|s| s.empty_pushes), |_| [Engine.command(Engine.push(""))], Engine.ignore({})),
				Html.button({ on_click: st.update(|s| { ..s, empty_replaces: s.empty_replaces + 1 }) }, ["Replace empty URL"]),
				Engine.watch_changes(st.signal().map(|s| s.empty_replaces), |_| [Engine.command(Engine.replace(""))], Engine.ignore({})),
				Html.button({ on_click: st.update(|s| { ..s, blanks: s.blanks + 1 }) }, ["Push blank URL"]),
				Engine.watch_changes(st.signal().map(|s| s.blanks), |_| [Engine.command(Engine.push(" \t\n\r "))], Engine.ignore({})),
				Html.button({ on_click: st.update(|s| { ..s, pipes: s.pipes + 1 }) }, ["Push pipe path"]),
				Engine.watch_changes(st.signal().map(|s| s.pipes), |_| [Engine.command(Engine.push("/url-probe/a|b^c?q=|^#|^"))], Engine.ignore({})),
				Html.button({ on_click: st.update(|s| { ..s, empty_queries: s.empty_queries + 1 }) }, ["Push empty query"]),
				Engine.watch_changes(st.signal().map(|s| s.empty_queries), |_| [Engine.command(Engine.push("?"))], Engine.ignore({})),
				Html.button({ on_click: st.update(|s| { ..s, empty_fragments: s.empty_fragments + 1 }) }, ["Push empty fragment"]),
				Engine.watch_changes(st.signal().map(|s| s.empty_fragments), |_| [Engine.command(Engine.push("#"))], Engine.ignore({})),
				Html.link({ href: "#", attrs: [Engine.attr("style", "display:block")] }, ["Follow empty fragment"]),
				Html.link({ href: "/url-probe/query#link", attrs: [Engine.attr("style", "display:block")] }, ["Drop empty query"]),
				Html.link({ href: "#l=café au lait\"<>`{}'?#", attrs: [Engine.attr("style", "display:block")] }, ["Follow raw fragment"]),
				Html.link({ href: "mailto:a@b", attrs: [Engine.attr("style", "display:block")] }, ["Write mail"]),
				Html.link({ href: "next café?word=ça va'\"#tag=é \"`", attrs: [Engine.attr("style", "display:block")] }, ["Follow raw relative path"]),
			],
		),
	)
}
