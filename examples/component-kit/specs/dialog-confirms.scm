(test "Component Kit — a dialog's own action runs once and closes it"
  (steps
    (click (role tab :name "Danger zone"))
    (click (role button :name "Delete account"))
    (click (role button :name "Delete"))
    (expect-shown (label "Delete account?") hidden)
    (expect-visible (text "The account is deleted."))
    (expect-disabled (role button :name "Delete account") true)
  )
)
