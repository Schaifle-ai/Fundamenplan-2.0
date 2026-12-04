;;; ================================================================
;;; FPAUFBEREITEN V1.2 - Sammelmenue
;;; FPFLAT is no longer embedded. Existing FPFLAT code is unchanged.
;;; Requires separate FPDETECT, FPVK, FPKONTUR and FPFLAT modules.
;;; ================================================================
(vl-load-com)
(defun FPA:StartExisting (commandName / fn)
  (setq fn (read (strcat "C:" commandName)))
  (if (member (strcase (strcat "C:" commandName)) (atoms-family 1))
    (eval (list fn))
    (prompt (strcat "\n" commandName
                    " ist nicht geladen. Bitte die bestehende Einzel-LISP laden."))))

(defun c:FPAUFBEREITEN (/ choice)
  (prompt "\n\nFPAUFBEREITEN V1.2 TEST")
  (prompt "\n1 = Justierfuesse erkennen  [FPDETECT]")
  (prompt "\n2 = Verkettung erzeugen    [FPVK]")
  (prompt "\n3 = Kontur erzeugen       [FPKONTUR]")
  (prompt "\n4 = Flat-Kontur erzeugen  [FPFLAT]")
  (initget 1 "1 2 3 4")
  (setq choice (getkword "\nAuswahl [1/2/3/4]: "))
  (cond
    ((equal choice "1") (FPA:StartExisting "FPDETECT"))
    ((equal choice "2") (FPA:StartExisting "FPVK"))
    ((equal choice "3") (FPA:StartExisting "FPKONTUR"))
    ((equal choice "4") (FPA:StartExisting "FPFLAT")))
  (princ))

(prompt "\nFPAUFBEREITEN V1.2 TEST geladen. Befehl: FPAUFBEREITEN")
(princ)
