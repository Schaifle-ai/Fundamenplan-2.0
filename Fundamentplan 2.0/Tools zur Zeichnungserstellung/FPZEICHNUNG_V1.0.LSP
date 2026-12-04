(vl-load-com)

;; ============================================================
;; FPZEICHNUNG
;;
;; Zentraler Starter fuer Zeichnungs- und Layoutfunktionen
;;
;; 1 = Layouts aus Master erstellen
;;     -> FPLAYOUT
;;
;; 2 = Lokale Layouts kopieren
;;     -> FPLAYOUTCOPY
;;
;; 3 = PDF exportieren
;;     -> PDFEXPORT
;;
;; WICHTIG:
;; - Robuste Zahlenauswahl
;; - Kein getkword
;; - Bestehende Einzelbefehle bleiben unveraendert
;; - Alle Einzelbefehle bleiben separat aufrufbar
;; ============================================================


(defun c:FPZEICHNUNG
  (
    /
    wahl
  )

  (vl-load-com)

  (setq wahl nil)


  ;; ----------------------------------------------------------
  ;; Kopf
  ;; ----------------------------------------------------------

  (princ "\n")
  (princ "\n====================================")
  (princ "\n            FPZEICHNUNG")
  (princ "\n====================================")

  (princ "\n")
  (princ "\n1 = Layouts aus Master erstellen")
  (princ "\n2 = Lokale Layouts kopieren")
  (princ "\n3 = PDF exportieren")
  (princ "\n")


  ;; ----------------------------------------------------------
  ;; Robuste Zahlenauswahl
  ;; ----------------------------------------------------------

  (while
    (not
      (member
        wahl
        '(1 2 3)
      )
    )

    (setq wahl
      (getint
        "\nFunktion waehlen [1-3]: "
      )
    )


    ;; ENTER beendet FPZEICHNUNG

    (if
      (null wahl)

      (progn

        (princ
          "\nFPZEICHNUNG beendet."
        )

        (princ)

        (exit)
      )
    )


    ;; Ungueltige Auswahl

    (if
      (and
        wahl

        (not
          (member
            wahl
            '(1 2 3)
          )
        )
      )

      (princ
        "\nUngueltige Auswahl. Bitte 1, 2 oder 3 eingeben."
      )
    )
  )


  ;; ==========================================================
  ;; FUNKTION STARTEN
  ;; ==========================================================

  (cond


    ;; --------------------------------------------------------
    ;; 1 = FPLAYOUT
    ;; --------------------------------------------------------

    ((= wahl 1)

     (princ "\n")
     (princ
       "\nLayouts aus Master erstellen wird gestartet ..."
     )

     (c:FPLAYOUT)
    )


    ;; --------------------------------------------------------
    ;; 2 = FPLAYOUTCOPY
    ;; --------------------------------------------------------

    ((= wahl 2)

     (princ "\n")
     (princ
       "\nLokale Layouts kopieren wird gestartet ..."
     )

     (c:FPLAYOUTCOPY)
    )


    ;; --------------------------------------------------------
    ;; 3 = PDFEXPORT
    ;; --------------------------------------------------------

    ((= wahl 3)

     (princ "\n")
     (princ
       "\nPDF-Export wird gestartet ..."
     )

     (c:PDFEXPORT)
    )
  )

  (princ)
)


;; ============================================================
;; LADEMELDUNG
;; ============================================================

(princ "\nBefehl geladen: FPZEICHNUNG")
(princ)