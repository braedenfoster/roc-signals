(test "Component Kit — a select gives the app its typed option"
  (steps
    (click (role tab :name "Appearance"))
    (expect-value (label "Theme") "Light")
    (select-option (label "Theme") "Dark")
    (expect-value (label "Theme") "Dark")
    (expect-attr (test-id "page") "class" "kit-page dark app-shell app-shell-narrow")
    (expect-visible (role button :name "Add"))
  )
)
