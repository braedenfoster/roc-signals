(test "Component Kit — a radio group checks as it moves and skips a disabled option"
  (steps
    (expect-attr (role radio :name "Everything") "aria-checked" "true")
    (click (role radio :name "Mentions only"))
    (expect-attr (role radio :name "Mentions only") "aria-checked" "true")
    (focus (role radio :name "Mentions only"))
    (press "ArrowDown")
    (expect-focused (role radio :name "Nothing"))
    (expect-attr (role radio :name "Nothing") "aria-checked" "true")
    (expect-attr (role radio :name "Everything") "aria-checked" "false")
  )
)
