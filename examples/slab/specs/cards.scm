(test "Slab — the cards check one plan and skip a disabled one"
  (steps
    (expect-attr (role radio :name "Team, $12 for each person") "aria-checked" "true")
    (focus (role radio :name "Team, $12 for each person"))
    (press "ArrowDown")
    (expect-focused (role radio :name "Scale, Talk to us"))
    (expect-attr (role radio :name "Scale, Talk to us") "aria-checked" "true")
    (expect-attr (role radio :name "Team, $12 for each person") "aria-checked" "false")
    (click (role radio :name "Free, $0 for one person"))
    (expect-attr (role radio :name "Free, $0 for one person") "aria-checked" "true")
  )
)
