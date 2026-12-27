`(,(if (> (room-count (player) 'beam-gun) 0) ;; Two beam guns is pretty overpowered, zone 2 is too soon.
       '(annihilator . 1)
     '(beam-gun . 1))
  (manufactory . 1)
  (mirror-hull . 4)
  (bronze-hull . 4))
