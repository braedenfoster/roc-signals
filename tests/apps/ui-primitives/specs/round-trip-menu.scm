(test "Opening and closing the menu returns to the same page"
  (steps
    (click (role button :name "File"))
    (expect-focused (role menuitem :name "Rename"))
    (press "Escape")
    (expect-focused (role button :name "File"))
    (expect-attr (role button :name "File") aria-expanded "false")))
