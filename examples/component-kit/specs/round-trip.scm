; The soak (`--soak`) repeats the steps after `mark-metrics` and requires
; them to leave nothing allocated.
(test "Component Kit — round trip: an error, two tabs and a dialog opened and dismissed"
  (steps
    (mark-metrics)
    (fill (label "Name") "")
    (fill (label "Name") "Ada Lovelace")
    (click (role tab :name "Team"))
    (click (role tab :name "Danger zone"))
    (click (role button :name "Delete account"))
    (click (role button :name "Cancel"))
    (click (role tab :name "Profile"))
  )
)
