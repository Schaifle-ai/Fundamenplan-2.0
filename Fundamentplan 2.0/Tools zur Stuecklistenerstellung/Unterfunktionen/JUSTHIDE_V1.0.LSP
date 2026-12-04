(vl-load-com)

(defun C:JUSTHIDE
(
 / p1 p2 ss
)

  (princ "\nJUSTHIDE - Justiernummern im Bereich ausblenden")

  ;; ----------------------------------------------------------
  ;; Erste Ecke wählen
  ;; ----------------------------------------------------------

  (setq p1
    (getpoint
      "\nErste Ecke: "
    )
  )

  (if p1

    (progn

      ;; ------------------------------------------------------
      ;; Gegenecke wählen
      ;; ------------------------------------------------------

      (setq p2
        (getcorner
          p1
          "\nGegenecke: "
        )
      )

      (if p2

        (progn

          ;; --------------------------------------------------
          ;; Nur JUSTSHOW-Elemente auf TEMP_JUSTNR
          ;; innerhalb des gewählten Bereichs suchen
          ;; --------------------------------------------------

          (setq ss
            (ssget
              "_C"
              p1
              p2
              '(
                (8 . "TEMP_JUSTNR")
               )
            )
          )

          ;; --------------------------------------------------
          ;; Gefundene Anzeigen löschen
          ;; --------------------------------------------------

          (if ss

            (progn

              (command
                "_.ERASE"
                ss
                ""
              )

              (princ
                "\nJustiernummern im gewählten Bereich ausgeblendet."
              )

            )

            (princ
              "\nKeine Justiernummern im gewählten Bereich gefunden."
            )

          )

        )

      )

    )

  )

  (princ)

)