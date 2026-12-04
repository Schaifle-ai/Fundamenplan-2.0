;;; BOHRNUMADD V1.9 - eigenstaendige Rekonstruktion
;;; Grundlage: vom Anwender bereitgestellte alte Nummerierung + V1.8 Reset/Timer
;;; Keine V1.5 erforderlich.
;;; Revisionshistorie FP_BOHRREV_HISTORY wird NICHT geaendert.
;;; WKS/WCS vor Fensterauswahl aktivieren.
(vl-load-com)

(defun BNA19-AttrCache (obj / a out)
  (setq out nil)
  (if (= (vla-get-HasAttributes obj) :vlax-true)
    (foreach a (vlax-invoke obj 'GetAttributes)
      (setq out (cons (cons (strcase (vla-get-TagString a)) a) out))))
  out)

(defun BNA19-AttrText (cache tag / pair)
  (setq pair (assoc (strcase tag) cache))
  (if pair (vla-get-TextString (cdr pair)) nil))

(defun BNA19-SetPos (cache value / pair)
  (setq pair (assoc "POS" cache))
  (if pair
    (not (vl-catch-all-error-p
      (vl-catch-all-apply 'vla-put-TextString (list (cdr pair) value))))
    nil))

(defun BNA19-Horizontal (cache / pair a)
  (foreach pair cache
    (setq a (cdr pair))
    (if (vlax-property-available-p a 'Rotation T)
      (vl-catch-all-apply 'vla-put-Rotation (list a 0.0)))
    (vl-catch-all-apply 'vla-Update (list a))))

(defun BNA19-ValidPos (s / i ok)
  (setq ok (and (= (type s) 'STR) (> (strlen s) 0)) i 1)
  (if ok
    (while (and ok (<= i (strlen s)))
      (if (not (<= 48 (ascii (substr s i 1)) 57)) (setq ok nil))
      (setq i (1+ i))))
  (if ok (atoi s) nil))

(defun BNA19-ReadCounter (/ rec en data val)
  (setq rec (dictsearch (namedobjdict) "FP_BOHRNUM_MAX")
        en (if rec (cdr (assoc -1 rec)))
        data (if en (entget en))
        val (if data (cdr (assoc 1 data))))
  (BNA19-ValidPos val))

(defun BNA19-WriteCounter (n / nod rec en obj types vals result newen)
  (if (not (and (numberp n) (>= n 0)))
    nil
    (progn
      (setq nod (namedobjdict)
            rec (dictsearch nod "FP_BOHRNUM_MAX")
            en (if rec (cdr (assoc -1 rec))))
      (if en
        (progn
          ;; XRECORD mit ActiveX aktualisieren; entmod ist hier unzuverlaessig.
          (setq obj (vlax-ename->vla-object en)
                types (vlax-make-safearray vlax-vbInteger '(0 . 0))
                vals (vlax-make-safearray vlax-vbVariant '(0 . 0)))
          (vlax-safearray-put-element types 0 1)
          (vlax-safearray-put-element vals 0
            (vlax-make-variant (itoa n) vlax-vbString))
          (setq result
            (vl-catch-all-apply 'vla-SetXRecordData
              (list obj (vlax-make-variant types)
                        (vlax-make-variant vals))))
          (if (vl-catch-all-error-p result)
            (progn
              (princ (strcat "\n[BOHRNUMADD] XRecord-Schreibfehler: "
                (vl-catch-all-error-message result)))
              nil)
            (and (numberp (BNA19-ReadCounter))
                 (= (BNA19-ReadCounter) n))))
        (progn
          (setq newen (entmakex
            (list '(0 . "XRECORD") '(100 . "AcDbXrecord")
                  '(280 . 1) (cons 1 (itoa n)))))
          (and newen (dictadd nod "FP_BOHRNUM_MAX" newen)
               (numberp (BNA19-ReadCounter))
               (= (BNA19-ReadCounter) n)))))))

(defun BNA19-GetInt (msg lo hi / x)
  (setq x nil)
  (while (null x)
    (initget 1)
    (setq x (getint msg))
    (if (or (< x lo) (> x hi))
      (progn
        (princ (strcat "\nBitte Zahl " (itoa lo) " bis " (itoa hi) " eingeben."))
        (setq x nil))))
  x)

(defun BNA19-ScanMax (/ ss i obj cache p n mx)
  (setq mx 0 ss (ssget "_X" '((0 . "INSERT"))))
  (if ss
    (progn
      (setq i 0)
      (repeat (sslength ss)
        (setq obj (vlax-ename->vla-object (ssname ss i))
              cache (BNA19-AttrCache obj)
              p (BNA19-AttrText cache "POS")
              n (BNA19-ValidPos p))
        (if (and n (> n mx)) (setq mx n))
        (setq i (1+ i)))))
  mx)

(defun BNA19-Reset (/ actual historical answer)
  (setq actual (BNA19-ScanMax)
        historical (BNA19-ReadCounter))
  (princ (strcat "\nHistorischer Nummernzaehler: "
                 (if historical (itoa historical) "nicht vorhanden")))
  (princ (strcat "\nHoechste aktuell vorhandene POS: " (itoa actual)))
  (princ "\nZaehler bewusst auf hoechste vorhandene POS setzen?")
  (princ "\n1 = Ja\n2 = Nein")
  (setq answer (BNA19-GetInt "\nAuswahl [1-2]: " 1 2))
  (if (= answer 1)
    (if (BNA19-WriteCounter actual)
      (princ (strcat "\n[BOHRNUMADD] RESET ERFOLGREICH. Naechste POS: "
                     (itoa (1+ actual))))
      (princ "\n[BOHRNUMADD] RESET FEHLGESCHLAGEN. Bitte DWG pruefen."))
    (princ "\nReset abgebrochen.")))

(defun BNA19-StringLess (a b / i la lb ca cb result)
  (setq i 1 la (strlen a) lb (strlen b) result nil)
  (while (and (null result) (<= i la) (<= i lb))
    (setq ca (ascii (substr a i 1)) cb (ascii (substr b i 1)))
    (cond ((< ca cb) (setq result 'less))
          ((> ca cb) (setq result 'greater)))
    (setq i (1+ i)))
  (if result (= result 'less) (< la lb)))

(defun BNA19-Less (a b / ba bb)
  (setq ba (strcase (cadr a)) bb (strcase (cadr b)))
  (if (= ba bb)
    (< (cadddr a) (cadddr b))
    (BNA19-StringLess ba bb)))

(defun BNA19-Number (doc / actual hist maxpos p1 p2 ss i obj cache pos bez
                          items labels choice target candidates item assigned failed
                          old n handle timer0 stop)
  (setq timer0 (getvar "DATE")
        actual (BNA19-ScanMax)
        hist (BNA19-ReadCounter)
        maxpos (max actual (if hist hist 0)))
  (princ (strcat "\nHoechste aktuelle POS: " (itoa actual)))
  (princ (strcat "\nHistorischer Zaehler: " (if hist (itoa hist) "nicht vorhanden")))
  (princ (strcat "\nNummerierung startet oberhalb von: " (itoa maxpos)))
  (setq p1 (getpoint "\nErste Ecke des Bereichs waehlen: "))
  (if p1
    (progn
      (setq p2 (getcorner p1 "\nGegenueberliegende Ecke waehlen: "))
      (if p2
        (progn
          (setq ss (ssget "_W" p1 p2 '((0 . "INSERT"))))
          (if ss
            (progn
              (setq items nil labels nil i 0)
              (repeat (sslength ss)
                (setq obj (vlax-ename->vla-object (ssname ss i))
                      cache (BNA19-AttrCache obj)
                      pos (BNA19-AttrText cache "POS")
                      bez (BNA19-AttrText cache "BEZEICHNUNG"))
                (if (and pos bez (/= bez ""))
                  (progn
                    (setq labels (cons bez labels))
                    (if (= pos "")
                      (setq items
                        (cons (list obj bez cache i) items)))))
                (setq i (1+ i)))
              (setq labels (acad_strlsort labels))
              (setq labels (vl-remove-if 'null labels))
              (setq old nil)
              (foreach bez labels
                (if (not (member bez old)) (setq old (cons bez old))))
              (setq labels (reverse old))
              (if labels
                (progn
                  (princ "\nGefundene Bezeichnungen:\n0 - ALLE")
                  (setq i 1)
                  (foreach bez labels
                    (princ (strcat "\n" (itoa i) " - " bez))
                    (setq i (1+ i)))
                  (setq choice (BNA19-GetInt
                    (strcat "\nNummer waehlen [0-" (itoa (length labels)) "]: ")
                    0 (length labels)))
                  (setq target (if (= choice 0) nil (nth (1- choice) labels)))
                  (setq candidates
                    (vl-remove-if-not
                      '(lambda (x) (or (null target) (= (cadr x) target))) items))
                  (setq candidates (vl-sort candidates 'BNA19-Less)
                        assigned 0 failed 0)
                  ;; Historischen Zaehler vor erster Aenderung initialisieren.
                  (if (and candidates (not (BNA19-WriteCounter maxpos)))
                    (princ "\n[BOHRNUMADD] ABBRUCH: Zaehler konnte nicht gespeichert werden.")
                    (progn
                      (setq stop nil)
                      (while (and candidates (not stop))
                        (setq item (car candidates)
                              candidates (cdr candidates)
                              n (1+ maxpos))
                        ;; Erst Zaehler sichern: auch bei Schreibfehler keine Wiederverwendung.
                        (if (BNA19-WriteCounter n)
                          (progn
                            (setq maxpos n)
                            (if (BNA19-SetPos (caddr item) (itoa n))
                              (progn
                                (BNA19-Horizontal (caddr item))
                                (setq assigned (1+ assigned)))
                              (setq failed (1+ failed))))
                          (progn
                            (setq failed (1+ failed))
                            (princ "\n[BOHRNUMADD] Zaehler-Schreibfehler; Nummerierung gestoppt.")
                            (setq stop T))))
                      (vla-Regen doc acAllViewports)
                      (princ (strcat "\nNeu nummerierte Bohrpunkte: " (itoa assigned)))
                      (princ (strcat "\nFehlgeschlagene Zuweisungen: " (itoa failed)))
                      (princ (strcat "\nLetzter historischer Zaehler: "
                                     (itoa (if (numberp (BNA19-ReadCounter))
                                             (BNA19-ReadCounter) maxpos)))))))
                (princ "\nKeine Bohrpunktbloecke mit POS und BEZEICHNUNG gefunden.")))
            (princ "\nKeine Blockreferenzen im Auswahlfenster.")))
        (princ "\nBereichsauswahl abgebrochen.")))
    (princ "\nBOHRNUMADD abgebrochen."))
  (princ (strcat "\n[BOHRNUMADD] Laufzeit gesamt (inkl. Auswahl): "
                 (rtos (max 0.0 (* 86400.0 (- (getvar "DATE") timer0))) 2 1)
                 " Sekunden.")))

(defun c:BOHRNUMADD (/ *error* doc mode)
  (defun *error* (msg)
    (if (and msg (not (member (strcase msg)
                             '("FUNCTION CANCELLED" "QUIT / EXIT ABORT"))))
      (princ (strcat "\nFehler in BOHRNUMADD: " msg)))
    (princ))
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)))
  (princ "\n====================================")
  (princ "\n          BOHRNUMADD V1.9 ")
  (princ "\n====================================")
  (princ "\nEinmal vergebene POS werden nicht automatisch wiederverwendet.")
  (princ "\nNummernluecken bleiben bis zum bewussten Reset erhalten.")
  (princ "\n1 = Nummerieren\n2 = Nummernzaehler zuruecksetzen")
  (setq mode (BNA19-GetInt "\nAuswahl [1-2]: " 1 2))
  (cond ((= mode 1) (BNA19-Number doc))
        ((= mode 2) (BNA19-Reset)))
  (princ))

(princ "\nBOHRNUMADD V1.9 geladen. Befehl: BOHRNUMADD")
(princ)
