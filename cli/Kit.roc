import cli.Path
import cli.Stdout
import Bundle

## `add [NAME...]`: copy components of the component kit, and what they
## import, into the app's `kit/`. The copies are the author's to change, so
## a file that is already there is kept as it is.
Kit :: [].{

	## The components `add` can copy, by module name. `Cn` is what they
	## share, which comes with any of them.
	names : List(Str)
	names = modules.map(|m| m.name).drop_if(|name| name == "Cn")

	## The files `add` writes for the components asked for: each one's module,
	## every kit module those import, and the stylesheet. A name matches in
	## any case.
	plan : List(Str) -> Try(List(Bundle.File), [UnknownComponent(Str)])
	plan = |asked| {
		var $wanted = []
		for given in asked {
			match Kit.names.find_first(|name| lower(name) == lower(given)) {
				Ok(name) => {
					$wanted = $wanted.append(name)
				}
				Err(_) => return Err(UnknownComponent(given))
			}
		}
		needed = with_imports($wanted, [])
		Ok(Bundle.kit.keep_if(|file| file.path.ends_with(".css") or needed.any(|name| file.path == "kit/${name}.roc")))
	}

	run! : List(Str) => Try({}, _)
	run! = |asked| {
		if asked.is_empty() {
			Stdout.line!("The component kit has ${Str.join_with(Kit.names, ", ")}.\nCopy the ones you want into this app, for example:\n\n  roc signals.roc add button dialog")?
			return Ok({})
		}
		if !(Path.exists!(Path.utf8("main.roc"))?) {
			return Err(NoMainRoc)
		}
		files = Kit.plan(asked)?
		var $added = []
		var $kept = []
		for file in files {
			if Path.exists!(Path.utf8(file.path))? {
				$kept = $kept.append(file.path)
			} else {
				Path.create_all!(Path.utf8("kit"))?
				Path.write_utf8!(Path.utf8(file.path), file.text)?
				$added = $added.append(file.path)
			}
		}
		Stdout.line!(Kit.summary({ added: $added, kept: $kept }))?
		if Kit.needs_ui({ added: $added, main: Path.read_utf8!(Path.utf8("main.roc"))? }) {
			Stdout.line!("\nName the ui package in main.roc's header, beside the platform:\n\n  ui: \"${Bundle.ui_url}\",")?
		}
		Ok({})
	}

	## Whether a file just added imports the `ui` package and `main.roc` does
	## not name it.
	needs_ui : { added : List(Str), main : Str } -> Bool
	needs_ui = |{ added, main }|
		modules.any(|m| m.on_ui and added.contains("kit/${m.name}.roc")) and !main.split_on("\n").any(|line| line.trim().starts_with("ui:") or line.contains(" ui:"))

	## What `add` prints: what it wrote, what it left alone, and the line the
	## page needs the first time.
	summary : { added : List(Str), kept : List(Str) } -> Str
	summary = |{ added, kept }| {
		block = |title, paths| if (paths.is_empty()) [] else ["${title}\n\n${Str.join_with(paths.map(|path| "  ${path}"), "\n")}"]
		link = if (added.contains("kit/kit.css")) ["Load the styles in index.html, before a stylesheet of your own:\n\n  <link rel=\"stylesheet\" href=\"kit/kit.css\">"] else []
		Str.join_with(block("Added:", added).concat(block("Already here, and left as they are:", kept)).concat(link), "\n\n")
	}
}

## The kit's Roc modules: each one's name, the kit modules it imports, and
## whether it needs the `ui` package.
modules : List(Module)
modules = describe(Bundle.kit)

Module : { name : Str, uses : List(Str), on_ui : Bool }

describe : List(Bundle.File) -> List(Module)
describe = |files| {
	named = files.keep_if(|file| file.path.ends_with(".roc")).map(|file| { name: file.path.drop_prefix("kit/").drop_suffix(".roc"), lines: file.text.split_on("\n").map(|line| line.drop_suffix("\r")) })
	named.map(|m| { name: m.name, uses: named.map(|other| other.name).keep_if(|other| m.lines.contains("import ${other}")), on_ui: m.lines.any(|line| line.starts_with("import ui.")) })
}

## `pending` and every kit module they import, directly or not, once each.
with_imports : List(Str), List(Str) -> List(Str)
with_imports = |pending, found| match pending {
	[] => found
	[name, .. as rest] =>
		if found.contains(name) {
			with_imports(rest, found)
		} else {
			uses = modules.find_first(|m| m.name == name).map_ok(|m| m.uses) ?? []
			with_imports(rest.concat(uses), found.append(name))
		}
}

lower : Str -> Str
lower = |text| Str.from_utf8_lossy(text.to_utf8().map(|c| if (c >= 'A' and c <= 'Z') c + 32 else c))

paths_of : List(Str) -> List(Str)
paths_of = |asked| match Kit.plan(asked) {
	Ok(files) => files.map(|file| file.path)
	Err(UnknownComponent(name)) => ["unknown ${name}"]
}

## A component comes with what it imports, at any depth, and the stylesheet.
expect paths_of(["badge"]) == ["kit/Badge.roc", "kit/Cn.roc", "kit/kit.css"]
expect paths_of(["Dialog"]) == ["kit/Button.roc", "kit/Cn.roc", "kit/Dialog.roc", "kit/kit.css"]
expect paths_of(["input", "select"]) == ["kit/Cn.roc", "kit/Field.roc", "kit/Input.roc", "kit/Select.roc", "kit/kit.css"]

## A Windows checkout ends the kit's lines with CRLF.
expect describe([{ path: "kit/A.roc", text: "import B\r\nimport ui.Tabs\r\n" }, { path: "kit/B.roc", text: "" }]) == [{ name: "A", uses: ["B"], on_ui: True }, { name: "B", uses: [], on_ui: False }]

## An unknown component is refused before anything is written, and the shared
## module is not offered as one.
expect paths_of(["badge", "carousel"]) == ["unknown carousel"]
expect paths_of(["cn"]) == ["unknown cn"]

## The package's line is given for a component that needs it, until
## `main.roc` names the package.
expect Kit.needs_ui({ added: ["kit/Tabs.roc"], main: "app [main] { pf: platform \"x\" }" })
expect !Kit.needs_ui({ added: ["kit/Tabs.roc"], main: "app [main] {\n\tpf: platform \"x\",\n\tui: \"y\",\n}" })
expect !Kit.needs_ui({ added: ["kit/Badge.roc"], main: "" })

## The page's line is given when the stylesheet is new, and only then.
expect Kit.summary({ added: ["kit/kit.css"], kept: [] }).contains("<link rel=\"stylesheet\" href=\"kit/kit.css\">")
expect !Kit.summary({ added: ["kit/Card.roc"], kept: ["kit/kit.css"] }).contains("<link")
