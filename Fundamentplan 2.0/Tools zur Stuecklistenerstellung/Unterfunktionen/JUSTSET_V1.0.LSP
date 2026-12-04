(vl-load-com)

;; ============================================================
;; JUSTSET
;;
;; Legt die Standardgroesse fuer JUSTSHOW dauerhaft fest.
;;
;; Speicherung ueber setenv / getenv.
;; Die Einstellung bleibt auch nach einem
;; AutoCAD-Neustart erhalten.
;;
;; Standard:
;; Texthoehe = 20 mm
;; Quadrat   = 30 x 30 mm
;;
;; Verhaeltnis:
;; Quadrat = Texthoehe * 1.5
;;
;; Beispiel:
;; Text 20 -> Quadrat 30 x 30
;; Text 15 -> Quadrat 22.5 x 22.5
;; Text 10 -> Quadrat 15 x 15
;; ============================================================


;; ------------------------------------------------------------
;; Gespeicherte JUST-Groesse laden
;; ------------------------------------------------------------

(defun JUST-LOADSET (/ wert)

  ;; Gespeicherte Texthoehe lesen
  (setq wert
    (getenv "FP_JUST_TXTH")
  )

  ;; Wenn ein Wert vorhanden ist -> verwenden
  ;; Sonst Standard 20 mm
  (if wert

    (setq *JUST-TXTH*
      (atof wert)
    )

    (setq *JUST-TXTH* 20.0)

  )

  ;; Quadratgroesse automatisch berechnen
  ;; half = halbe Quadratbreite

  (setq *JUST-HALF*
    (* *JUST-TXTH* 0.75)
  )

)


;; ============================================================
;; JUSTSET
;; ============================================================

(defun C:JUSTSET
(
 / neueH quadrat
)

  ;; ----------------------------------------------------------
  ;; Aktuell gespeicherte Einstellung laden
  ;; ----------------------------------------------------------

  (JUST-LOADSET)

  ;; ----------------------------------------------------------
  ;; Ueberschrift
  ;; ----------------------------------------------------------

  (princ "\n")
  (princ "\n==============================")
  (princ "\n           JUSTSET")
  (princ "\n==============================")

  ;; ----------------------------------------------------------
  ;; Aktuelle Werte anzeigen
  ;; ----------------------------------------------------------

  (setq quadrat
    (* *JUST-HALF* 2.0)
  )

  (princ
    (strcat
      "\nAktuelle Texthoehe: "
      (rtos *JUST-TXTH* 2 1)
      " mm"
    )
  )

  (princ
    (strcat
      "\nAktuelles Quadrat: "
      (rtos quadrat 2 1)
      " x "
      (rtos quadrat 2 1)
      " mm"
    )
  )

  ;; ----------------------------------------------------------
  ;; Neue Texthoehe abfragen
  ;; Nur positive Werte erlauben
  ;; ----------------------------------------------------------

  (initget 6)

  (setq neueH
    (getreal
      (strcat
        "\nNeue Texthoehe <"
        (rtos *JUST-TXTH* 2 1)
        ">: "
      )
    )
  )

  ;; ----------------------------------------------------------
  ;; Wenn ein neuer Wert eingegeben wurde
  ;; ----------------------------------------------------------

  (if neueH

    (progn

      ;; Globale Variable setzen

      (setq *JUST-TXTH* neueH)

      ;; Quadrat proportional berechnen

      (setq *JUST-HALF*
        (* *JUST-TXTH* 0.75)
      )

      ;; ------------------------------------------------------
      ;; Wert DAUERHAFT speichern
      ;; ------------------------------------------------------

      (setenv
        "FP_JUST_TXTH"
        (rtos *JUST-TXTH* 2 6)
      )

    )

  )

  ;; ----------------------------------------------------------
  ;; Ergebnis berechnen
  ;; ----------------------------------------------------------

  (setq quadrat
    (* *JUST-HALF* 2.0)
  )

  ;; ----------------------------------------------------------
  ;; Ergebnis anzeigen
  ;; ----------------------------------------------------------

  (princ "\n")
  (princ "\nJUSTSHOW-Standard gespeichert:")

  (princ
    (strcat
      "\nTexthoehe: "
      (rtos *JUST-TXTH* 2 1)
      " mm"
    )
  )

  (princ
    (strcat
      "\nQuadrat: "
      (rtos quadrat 2 1)
      " x "
      (rtos quadrat 2 1)
      " mm"
    )
  )

  (princ "\nDie Einstellung bleibt nach AutoCAD-Neustart erhalten.")

  (princ)

)