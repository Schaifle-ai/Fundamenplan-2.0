(vl-load-com)

;; ============================================================
;; FPSTUECKLISTE
;;
;; Zentraler Starter fuer die Justiereinrichtungen
;; im Fundamentplan.
;;
;; 1 = Nummerieren      -> JUSTNUM
;; 2 = Aktualisieren    -> JUSTSYNC
;; 3 = Exportieren      -> JUSTEXPORT
;; 4 = Einblenden       -> JUSTSHOW
;; 5 = Verschieben      -> JUSTPOSITION
;; 6 = Groesse          -> JUSTGROESSE
;; 7 = Standardgroesse  -> JUSTSET
;; 8 = Ausblenden       -> JUSTHIDE
;; 9 = Bereinigen       -> JUSTCLEAN
;;
;; JEATTSYNC ist bewusst NICHT enthalten.
;; ============================================================

(defun c:FPSTUECKLISTE (/ auswahl)

  ;; ----------------------------------------------------------
  ;; Kopf
  ;; ----------------------------------------------------------

  (princ "\n")
  (princ "\n==============================")
  (princ "\n        FPSTUECKLISTE")
  (princ "\n==============================")

  ;; ----------------------------------------------------------
  ;; Menue
  ;; ----------------------------------------------------------

  (princ "\n")
  (princ "\n1 = Nummerieren")
  (princ "\n2 = Aktualisieren")
  (princ "\n3 = Exportieren")
  (princ "\n4 = Einblenden")
  (princ "\n5 = Verschieben")
  (princ "\n6 = Groesse")
  (princ "\n7 = Standardgroesse")
  (princ "\n8 = Ausblenden")
  (princ "\n9 = Bereinigen")

  ;; ----------------------------------------------------------
  ;; Auswahl
  ;; ----------------------------------------------------------

  (setq auswahl nil)

  (while
    (not
      (and
        (numberp auswahl)
        (>= auswahl 1)
        (<= auswahl 9)
      )
    )

    (setq auswahl
      (getint "\n\nFunktion waehlen [1-9]: ")
    )

    (if
      (and
        auswahl
        (or
          (< auswahl 1)
          (> auswahl 9)
        )
      )
      (princ "\nBitte eine Zahl zwischen 1 und 9 eingeben.")
    )
  )

  ;; ----------------------------------------------------------
  ;; Eindeutige Befehlszuordnung
  ;; ----------------------------------------------------------

  (cond

    ;; 1 = Nummerieren
    ((= auswahl 1)
     (c:JUSTNUM)
    )

    ;; 2 = Aktualisieren
    ((= auswahl 2)
     (c:JUSTSYNC)
    )

    ;; 3 = Exportieren
    ((= auswahl 3)
     (c:JUSTEXPORT)
    )

    ;; 4 = Einblenden
    ((= auswahl 4)
     (c:JUSTSHOW)
    )

    ;; 5 = Verschieben
    ((= auswahl 5)
     (c:JUSTPOSITION)
    )

    ;; 6 = Groesse
    ((= auswahl 6)
     (c:JUSTGROESSE)
    )

    ;; 7 = Standardgroesse
    ((= auswahl 7)
     (c:JUSTSET)
    )

    ;; 8 = Ausblenden
    ((= auswahl 8)
     (c:JUSTHIDE)
    )

    ;; 9 = Bereinigen
    ((= auswahl 9)
     (c:JUSTCLEAN)
    )
  )

  (princ)
)