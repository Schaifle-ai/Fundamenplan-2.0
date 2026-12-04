;;; FPALT V0.6 - AutoCAD Mechanical
;;; Starter fuer Bestandspflege alter Fundamentplaene.
;;; Einzelbefehle werden durch FUPSTART bzw. separat geladen.
;;; FPALT V0.5 bleibt unveraendert.
(vl-load-com)

(defun fpalt6:run (cmd / sym result)
  (setq sym (read (strcat "C:" cmd)))
  (if (not (member (strcase (vl-princ-to-string sym))
                   (mapcar 'strcase (atoms-family 1))))
    (princ (strcat "\n[FPALT] FEHLER: " cmd
                   " ist nicht geladen. Bitte FUPSTART/FUPCHECK pruefen."))
    (progn
      (setq result (vl-catch-all-apply 'eval (list (list sym))))
      (if (vl-catch-all-error-p result)
        (princ (strcat "\n[FPALT] FEHLER bei " cmd ": "
                       (vl-catch-all-error-message result))))))
  (princ))

(defun c:FPALT (/ choice)
  (princ "\n========================================")
  (princ "\nFPALT V0.6 - Bestandspflege")
  (princ "\n========================================")
  (princ "\n1 = LG65-Layer filtern")
  (princ "\n2 = LG65-Bloecke erzeugen")
  (princ "\n3 = Alte POS entfernen")
  (princ "\n4 = Justiertypen synchronisieren")
  (princ "\n5 = Alte Stuecklistenpositionen uebernehmen")
  (princ "\n6 = FP_ umbenennen")
  (princ "\n========================================")
  (initget 1 "1 2 3 4 5 6")
  (setq choice (getkword "\nAuswahl [1/2/3/4/5/6]: "))
  (cond
    ((= choice "1") (fpalt6:run "LGFILTER"))
    ((= choice "2") (fpalt6:run "LGBLOCK"))
    ((= choice "3") (fpalt6:run "POSITIONSNUMMERDEL"))
    ((= choice "4") (fpalt6:run "JUSTALTSYNC"))
    ((= choice "5") (fpalt6:run "JUSTNUMALT"))
    ((= choice "6") (fpalt6:run "FPBLOCKRENAME")))
  (princ))
(princ "\nFPALT V0.6 geladen. Befehl: FPALT")
(princ)
