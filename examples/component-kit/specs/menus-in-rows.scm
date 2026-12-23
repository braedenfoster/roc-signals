(test "Component Kit — each row's menu acts on its own row and gives focus back"
  (steps
    (click (role tab :name "Team"))
    (click (role button :name "Actions for Alan Turing"))
    (expect-attr (role button :name "Actions for Alan Turing") "aria-expanded" "true")
    (expect-attr (role button :name "Actions for Grace Hopper") "aria-expanded" "false")
    ; The items of every row's menu share their names, so keys reach them here.
    ; The disabled second action does nothing.
    (press "ArrowDown")
    (press "Enter")
    (expect-attr (role button :name "Actions for Alan Turing") "aria-expanded" "true")
    (press "Escape")
    (expect-focused (role button :name "Actions for Alan Turing"))
    (press "ArrowDown")
    (press "Enter")
    (expect-value (label "Role of Alan Turing") "Owner")
    (expect-value (label "Role of Grace Hopper") "Editor")
    (expect-attr (role button :name "Actions for Alan Turing") "aria-expanded" "false")
    (expect-focused (role button :name "Actions for Alan Turing"))
  )
)
