import pf.Engine exposing [Elem, In, Root, Signal, State]
import pf.Html exposing [div, h1, p]
import kit/Badge
import kit/Button
import kit/Card
import kit/Dialog
import kit/DropdownMenu
import kit/Field
import kit/Input
import kit/RadioGroup
import kit/Select
import kit/Tabs

## An account settings page: a profile form, a theme, a team list and a
## confirmed deletion, drawn with the component kit.
Settings := [].{
	Section := [Profile, Appearance, Team, Billing, Danger].{
		is_eq : _
	}

	Theme := [Light, Dark].{
		is_eq : _

		to_str : Theme -> Str
		to_str = |theme| match theme {
			Light => "Light"
			Dark => "Dark"
		}
	}

	Notices := [All, Mentions, Digest, Off].{
		is_eq : _
	}

	Role := [Owner, Editor, Viewer].{
		is_eq : _

		to_str : Role -> Str
		to_str = |role| match role {
			Owner => "Owner"
			Editor => "Editor"
			Viewer => "Viewer"
		}
	}

	Member : { id : Str, name : Str, role : Role }

	Model : {
		section : Section,
		name : Str,
		email : Str,
		saves : U64,
		theme : Theme,
		notices : Notices,
		members : List(Member),
		confirming : Bool,
		deleted : Bool,
	}

	Ctx : In(Root, Model)

	initial : Model
	initial = {
		section: Profile,
		name: "Ada Lovelace",
		email: "ada@example.com",
		saves: 0,
		theme: Light,
		notices: All,
		members: [
			{ id: "ada", name: "Ada Lovelace", role: Owner },
			{ id: "grace", name: "Grace Hopper", role: Editor },
			{ id: "alan", name: "Alan Turing", role: Viewer },
		],
		confirming: False,
		deleted: False,
	}

	name_validity : Str -> Field.Validity
	name_validity = |name| if (name.trim().is_empty()) Invalid("Enter a name.") else Valid

	email_validity : Str -> Field.Validity
	email_validity = |email|
		if email.trim().is_empty() {
			Invalid("Enter an email address.")
		} else if !email.contains("@") {
			Invalid("An email address contains an @.")
		} else {
			Valid
		}

	can_save : Model -> Bool
	can_save = |model| Settings.name_validity(model.name) == Valid and Settings.email_validity(model.email) == Valid

	## Give the member `id` a role; an unknown id changes nothing.
	with_role : Model, Str, Role -> Model
	with_role = |model, id, role| { ..model, members: model.members.map(|member| if (member.id == id) { ..member, role } else member) }

	without_member : Model, Str -> Model
	without_member = |model, id| { ..model, members: model.members.drop_if(|member| member.id == id) }

	program : Engine.Program
	program = Engine.program_startup({}, Engine.entries({ fallback: Some("/") }, [{ path: "/", route: 0.U8 }]), |_route| Engine.state(Settings.initial, Settings.view))

	view : State(Ctx, Model) -> Elem(Ctx)
	view = |model| {
		now = model.signal()
		Engine.element(
			"main",
			[Engine.test_id("page"), Engine.class_s(now.map(|m| if (m.theme == Dark) "kit-page dark app-shell app-shell-narrow" else "kit-page app-shell app-shell-narrow"))],
			[
				h1({ class: "text-2xl font-semibold" }, ["Settings"]),
				Tabs.view(
					{ id: "settings", label: "Settings sections", value: now.map(|m| m.section), on_change: model.set_value(|m, section| { ..m, section }) },
					[
						{ value: Profile, label: "Profile", panel: || profile(model) },
						{ value: Appearance, label: "Appearance", panel: || appearance(model) },
						{ value: Team, label: "Team", panel: || team(model) },
						{ value: Billing, label: "Billing", disabled: True, panel: || "" },
						{ value: Danger, label: "Danger zone", panel: || danger(model) },
					],
				),
				confirm(model),
			],
		)
	}
}

profile : State(Settings.Ctx, Settings.Model) -> Elem(Settings.Ctx)
profile = |model| {
	now = model.signal()
	Card.view(
		{},
		[
			Card.header(
				{},
				[
					Card.title({}, ["Profile"]),
					Card.description({}, ["Shown to people you invite."]),
					Card.action({}, [Badge.view({ variant: Secondary, attrs: [Engine.test_id("saves")] }, ["Saved ${now.map(|m| m.saves)} times"])]),
				],
			),
			Card.content(
				{ class: "grid gap-6" },
				[
					Field.view(
						{ id: "name", label: "Name", validity: now.map(|m| Settings.name_validity(m.name)) },
						|field| Input.view({ field, value: now.map(|m| m.name), on_input: model.set_value(|m, name| { ..m, name }) }),
					),
					Field.view(
						{ id: "email", label: "Email", description: "We send receipts here.", validity: now.map(|m| Settings.email_validity(m.email)) },
						|field| Input.view({ field, type: Email, placeholder: "you@example.com", value: now.map(|m| m.email), on_input: model.set_value(|m, email| { ..m, email }) }),
					),
					RadioGroup.view(
						{ id: "notices", label: "Email me about", value: now.map(|m| m.notices), on_change: model.set_value(|m, notices| { ..m, notices }) },
						[
							{ value: All, label: "Everything" },
							{ value: Mentions, label: "Mentions only" },
							{ value: Digest, label: "A weekly digest (coming soon)", disabled: True },
							{ value: Off, label: "Nothing" },
						],
					),
				],
			),
			Card.footer(
				{},
				[
					Button.view({ disabled: now.map(|m| !Settings.can_save(m)), on_click: model.update(|m| { ..m, saves: m.saves + 1 }) }, ["Save changes"]),
					Button.view({ variant: Outline, on_click: model.update(|m| { ..m, name: Settings.initial.name, email: Settings.initial.email }) }, ["Reset"]),
				],
			),
		],
	)
}

appearance : State(Settings.Ctx, Settings.Model) -> Elem(Settings.Ctx)
appearance = |model| Card.view(
	{},
	[
		Card.header({}, [Card.title({}, ["Appearance"]), Card.description({}, ["Choose how this page looks."])]),
		Card.content(
			{ class: "grid gap-6" },
			[
				Field.view(
					{ id: "theme", label: "Theme", description: "Applies at once." },
					|field| Select.view({ field, value: model.signal().map(|m| m.theme), options: [Light, Dark], on_change: model.set_value(|m, theme| { ..m, theme }) }),
				),
				div(
					{ class: "flex flex-wrap items-center gap-2" },
					[
						Button.view({}, ["Default"]),
						Button.view({ variant: Secondary }, ["Secondary"]),
						Button.view({ variant: Outline }, ["Outline"]),
						Button.view({ variant: Ghost }, ["Ghost"]),
						Button.view({ variant: Link }, ["Link"]),
						Button.view({ variant: Destructive }, ["Destructive"]),
					],
				),
				div(
					{ class: "flex flex-wrap items-center gap-2" },
					[
						Button.view({ size: Xs }, ["Extra small"]),
						Button.view({ size: Sm }, ["Small"]),
						Button.view({ size: Lg }, ["Large"]),
						Button.view({ size: Icon, variant: Outline, label: "Add" }, ["+"]),
						Badge.view({}, ["Default"]),
						Badge.view({ variant: Secondary }, ["Secondary"]),
						Badge.view({ variant: Outline }, ["Outline"]),
						Badge.view({ variant: Destructive }, ["Destructive"]),
					],
				),
			],
		),
	],
)

team : State(Settings.Ctx, Settings.Model) -> Elem(Settings.Ctx)
team = |model| Card.view(
	{},
	[
		Card.header({}, [Card.title({}, ["Team"]), Card.description({}, ["${model.signal().map(|m| m.members.len())} people can open this account."])]),
		Card.content(
			{ class: "grid gap-6" },
			[Engine.each(model.signal().map(|m| Engine.Rows.distinct(m.members, |member| member.id)), |row| member_row(model, row))],
		),
	],
)

## A field's id is unique on the page, so a row's holds its member's key.
member_row : State(Settings.Ctx, Settings.Model), Engine.RowRef(Settings.Ctx, Settings.Member) -> Elem(Engine.Row(Settings.Ctx, Settings.Member))
member_row = |model, row| {
	name = row.field(|member| member.name)
	div(
		{ class: "flex items-end gap-3" },
		[
			Field.view(
				{ id: "role-${row.key()}", label: "Role of ${name}", class: "grow" },
				|field| Select.view({ field, value: row.field(|member| member.role), options: [Owner, Editor, Viewer], on_change: model.lift_row().set_value_by(row.key(), |m, id, role| Settings.with_role(m, id, role)) }),
			),
			DropdownMenu.view(
				{ id: "actions-${row.key()}", label: "Actions for ${name}" },
				[
					{ label: "Make owner", on_select: model.lift_row().update_by(row.key(), |m, id| Settings.with_role(m, id, Owner)) },
					{ label: "Send a message", disabled: True, on_select: model.lift_row().update(|m| m) },
					{ label: "Remove", on_select: model.lift_row().update_by(row.key(), Settings.without_member) },
				],
			),
		],
	)
}

danger : State(Settings.Ctx, Settings.Model) -> Elem(Settings.Ctx)
danger = |model| {
	deleted = model.signal().map(|m| m.deleted)
	Card.view(
		{},
		[
			Card.header(
				{},
				[
					Card.title({}, ["Delete account"]),
					Card.description({}, [Html.text(deleted.map(|gone| if (gone) "The account is deleted." else "This cannot be undone."))]),
				],
			),
			Card.footer({}, [Button.view({ variant: Destructive, disabled: deleted, on_click: model.update(|m| { ..m, confirming: True }) }, ["Delete account"])]),
		],
	)
}

confirm : State(Settings.Ctx, Settings.Model) -> Elem(Settings.Ctx)
confirm = |model| {
	now = model.signal()
	on_close = model.set_value(|m, open| { ..m, confirming: open })
	Dialog.view(
		{ title: "Delete account?", description: "This removes ${now.map(|m| m.name)} and all saved settings.", open: now.map(|m| m.confirming), on_close },
		[
			Dialog.footer([
				Button.view({ variant: Outline, on_click: Dialog.closing(on_close) }, ["Cancel"]),
				Button.view({ variant: Destructive, on_click: model.update(|m| { ..m, confirming: False, deleted: True }) }, ["Delete"]),
			]),
		],
	)
}

expect Settings.email_validity("") == Invalid("Enter an email address.")
expect Settings.email_validity("ada") == Invalid("An email address contains an @.")
expect Settings.email_validity("ada@example.com") == Valid
expect !Settings.can_save({ ..Settings.initial, name: " " })
expect Settings.with_role(Settings.initial, "alan", Editor).members.map(|member| member.role) == [Owner, Editor, Editor]
expect Settings.without_member(Settings.initial, "grace").members.map(|member| member.id) == ["ada", "alan"]
