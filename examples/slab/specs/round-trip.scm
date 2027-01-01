; The soak (`--soak`) repeats the steps after `mark-metrics` and requires
; them to leave nothing allocated.
(test "Slab — round trip: a note written and cleared, and the drawer opened and closed"
  (steps
    (mark-metrics)
    (click (role tab :name "Note"))
    (fill (label "Note text") "Cut")
    (click (role button :name "Clear the note"))
    (click (role tab :name "Plan"))
    (click (role button :name "Orders"))
    (press "Escape")
  )
)
