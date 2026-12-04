(vl-load-com)

(defun C:JUSTPOSITION
(
 / ss p1
)

  (princ "\nJUSTPOSITION - Justiernummern verschieben")

  ;; ------------------------------------------------------------
  ;; JUSTSHOW-Elemente auswählen
  ;; Es werden ausschließlich Objekte auf TEMP_JUSTNR akzeptiert.
  ;; ------------------------------------------------------------

  (princ "\nGewünschte Justiernummern mit Fenster auswählen: ")

  (setq ss
    (ssget
      '(
        (8 . "TEMP_JUSTNR")
       )
    )
  )

  ;; ------------------------------------------------------------
  ;; Auswahl vorhanden?
  ;; ------------------------------------------------------------

  (if ss

    (progn

      (princ
        (strcat
          "\n"
          (itoa (sslength ss))
          " Elemente erkannt."
        )
      )

      ;; --------------------------------------------------------
      ;; Basispunkt wählen
      ;; --------------------------------------------------------

      (setq p1
        (getpoint
          "\nBasispunkt für Verschiebung wählen: "
        )
      )

      (if p1

        (progn

          ;; ----------------------------------------------------
          ;; AutoCAD MOVE verwenden
          ;;
          ;; Dadurch werden die ausgewählten JUSTSHOW-Elemente
          ;; während der Bewegung direkt am Mauszeiger angezeigt.
          ;; ----------------------------------------------------

          (command
            "_.MOVE"
            ss
            ""
            p1
            pause
          )

          ;; ----------------------------------------------------
          ;; Fertigmeldung
          ;; ----------------------------------------------------

          (princ
            "\nJustiernummern verschoben."
          )

        )

        (princ
          "\nVerschiebung abgebrochen."
        )

      )

    )

    (princ
      "\nKeine JUSTSHOW-Anzeigen auf TEMP_JUSTNR ausgewählt."
    )

  )

  (princ)

)