;; ============================================================
;; BOHRTABELLE V1.3
;; Zentraler Starter fuer Bohrpunktfunktionen
;; 1 = Auswahlfilter       -> BEZFILTERALL
;; 2 = Exportieren         -> BOHREXPORT
;; 3 = Zeichnungstabelle   -> BOHRTABELLENINSERT
;; 4 = Nummerieren         -> BOHRNUMADD
;; 5 = Nummern loeschen    -> BOHRNUMDEL
;; 6 = Station zuweisen    -> STATIONSYNC
;; 7 = POS-Groesse         -> POSGROESSE
;; 8 = POS positionieren   -> BOHRPOSITION
;; 9 = POS freistellen     -> POSMASK
;; 10 = Bohrpunkt suchen   -> BOHRSUCHE
;; Robuste Zahlenauswahl. Kein getkword.
;; Punkte 1-9 gegenueber V1.2 unveraendert.
;; Neu in V1.3: Punkt 10 = BOHRSUCHE V0.1.
;; BOHRSUCHE_V0.1.lsp muss separat geladen sein.
;; ============================================================

(defun c:BOHRTABELLE (/ wahl)
  (vl-load-com)
  (setq wahl nil)

  (princ "\n")
  (princ "\n====================================")
  (princ "\n          BOHRTABELLE V1.3")
  (princ "\n====================================")
  (princ "\n")
  (princ "\n1 = Auswahlfilter")
  (princ "\n2 = Exportieren")
  (princ "\n3 = Zeichnungstabelle")
  (princ "\n4 = Nummerieren")
  (princ "\n5 = Nummern loeschen")
  (princ "\n6 = Station zuweisen")
  (princ "\n7 = POS-Groesse")
  (princ "\n8 = POS positionieren")
  (princ "\n9 = POS freistellen")
  (princ "\n10 = Bohrpunkt suchen")
  (princ "\n")

  (while (not (member wahl '(1 2 3 4 5 6 7 8 9 10)))
    (setq wahl (getint "\nFunktion waehlen [1-10]: "))

    (if (null wahl)
      (progn
        (princ "\nBOHRTABELLE beendet.")
        (princ)
        (exit)))

    (if (and wahl (not (member wahl '(1 2 3 4 5 6 7 8 9 10))))
      (princ "\nUngueltige Auswahl. Bitte eine Zahl von 1 bis 10 eingeben.")))

  (cond
    ((= wahl 1)
     (princ "\n\nAuswahlfilter wird gestartet ...")
     (c:BEZFILTERALL))

    ((= wahl 2)
     (princ "\n\nBohrdatenexport wird gestartet ...")
     (c:BOHREXPORT))

    ((= wahl 3)
     (princ "\n\nZeichnungstabelle wird gestartet ...")
     (c:BOHRTABELLENINSERT))

    ((= wahl 4)
     (princ "\n\nNummerierung wird gestartet ...")
     (c:BOHRNUMADD))

    ((= wahl 5)
     (princ "\n\nNummern loeschen wird gestartet ...")
     (c:BOHRNUMDEL))

    ((= wahl 6)
     (princ "\n\nStationszuweisung wird gestartet ...")
     (c:STATIONSYNC))

    ((= wahl 7)
     (princ "\n\nPOS-Groesse wird gestartet ...")
     (c:POSGROESSE))

    ((= wahl 8)
     (princ "\n\nPOS-Positionierung wird gestartet ...")
     (c:BOHRPOSITION))

    ((= wahl 9)
     (princ "\n\nPOS-Freistellung wird gestartet ...")
     (c:POSMASK))

    ((= wahl 10)
     (if (member "C:BOHRSUCHE" (atoms-family 1))
       (progn
         (princ "\n\nBohrpunktsuche wird gestartet ...")
         (c:BOHRSUCHE))
       (princ "\nBOHRSUCHE nicht geladen. Bitte BOHRSUCHE_V0.1.lsp laden."))))

  (princ))

(princ "\nBefehl geladen: BOHRTABELLE V1.3")
(princ)
