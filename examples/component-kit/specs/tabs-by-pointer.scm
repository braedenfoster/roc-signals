(test "Component Kit — a tab shows its panel and only its panel"
  (steps
    (expect-attr (role tab :name "Profile") "aria-selected" "true")
    (expect-attr (role tab :name "Profile") "tabindex" "0")
    (expect-attr (role tab :name "Appearance") "tabindex" "-1")
    (expect-disabled (role tab :name "Billing") true)
    (expect-visible (label "Email"))
    (click (role tab :name "Appearance"))
    (expect-attr (role tab :name "Appearance") "aria-selected" "true")
    (expect-attr (role tab :name "Profile") "aria-selected" "false")
    (expect-visible (label "Theme"))
    (expect-absent (label "Email"))
  )
)
