(test "A toolbar is one tab stop, and its disabled action does nothing"
  (steps
    (focus (role button :name "Bold"))
    (press "ArrowRight")
    (expect-focused (role button :name "Undo"))
    (expect-attr (role button :name "Undo") tabindex "0")
    (expect-attr (role button :name "Bold") tabindex "-1")
    (click (role button :name "Undo"))
    (expect-text (test-id "log") "")
    (press "ArrowRight")
    (expect-focused (role button :name "Italic"))
    (click (role button :name "Italic"))
    (expect-text (test-id "log") "italic;")))
