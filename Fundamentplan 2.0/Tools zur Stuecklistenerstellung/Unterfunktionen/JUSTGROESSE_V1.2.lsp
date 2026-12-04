;;; JUSTGROESSE V1.2 TEST
;;; Optimiert fuer JUSTSHOW V1.4 und aeltere geschlossene Rechteck-Polylinien.
;;; Kein quadratisches Durchsuchen aller Objekte pro Text.
;;; Exakte Zentrenzuordnung statt BoundingBox des Textes.
;;; Nicht zuordenbare Quadrate bleiben unveraendert.
(vl-load-com)

(defun JG11-Pt (v)
  (cond ((= (type v) 'VARIANT) (vlax-safearray->list (vlax-variant-value v)))
        ((= (type v) 'SAFEARRAY) (vlax-safearray->list v))
        (T v)))

(defun JG11-TextCenter (e / d a)
  (setq d (entget e) a (assoc 11 d))
  (if (and a (/= (cdr a) '(0.0 0.0 0.0))
           (or (/= (cdr (assoc 72 d)) 0) (/= (cdr (assoc 73 d)) 0)))
    (cdr a)
    (cdr (assoc 10 d))))

(defun JG11-PolyCenter (e / d pts p xs ys)
  (setq d (entget e))
  (if (and (= (cdr (assoc 0 d)) "LWPOLYLINE")
           (= 4 (cdr (assoc 90 d)))
           (= 1 (logand 1 (cdr (assoc 70 d)))))
    (progn
      (foreach p d
        (if (= (car p) 10)
          (setq xs (cons (car (cdr p)) xs)
                ys (cons (cadr (cdr p)) ys))))
      (if (= (length xs) 4)
        (list (/ (+ (apply 'min xs) (apply 'max xs)) 2.0)
              (/ (+ (apply 'min ys) (apply 'max ys)) 2.0)
              (if (assoc 38 d) (cdr (assoc 38 d)) 0.0))))))

(defun JG11-XLess (a b)
  (if (= (car a) (car b))
    (< (cadr a) (cadr b))
    (< (car a) (car b))))

(defun JG11-Collect (ss / i e d typ p texts squares)
  (setq i 0)
  (while (< i (sslength ss))
    (setq e (ssname ss i) d (entget e) typ (cdr (assoc 0 d)))
    (cond
      ((= typ "TEXT")
       (setq p (JG11-TextCenter e))
       (if p (setq texts (cons (list (car p) (cadr p) e) texts))))
      ((= typ "LWPOLYLINE")
       (setq p (JG11-PolyCenter e))
       (if p (setq squares (cons (list (car p) (cadr p) e) squares)))) )
    (setq i (1+ i)))
  (list (vl-sort texts 'JG11-XLess) (vl-sort squares 'JG11-XLess)))

(defun JG11-Seconds (start) (* 86400.0 (- (getvar "DATE") start)))

(defun JG11-Progress (phase done total start / elapsed remaining)
  (setq elapsed (JG11-Seconds start)
        remaining (if (> done 0) (* (/ elapsed done) (- total done)) 0.0))
  (princ (strcat "\n[JUSTGROESSE] " phase ": " (itoa done) "/" (itoa total)
                 " | " (rtos elapsed 2 1) " s | Rest ca. "
                 (rtos remaining 2 0) " s"))
  (princ))

(defun JG11-Run (texts squares newH / tol active remaining titem q best bestD d pairs
                                      unmatched tcount qcount failCount h obj result
                                      phaseStart done total)
  (setq tol 1.0 active nil remaining squares pairs nil unmatched 0
        tcount 0 qcount 0 failCount 0)
  (setq phaseStart (getvar "DATE") done 0 total (length texts))
  (princ (strcat "\n[JUSTGROESSE] Zuordnung gestartet: " (itoa total) " Texte."))
  ;; Sweep-Line: jedes Quadrat wird nur einmal in die Kandidatenliste aufgenommen.
  (foreach titem texts
    ;; Kandidaten links des Suchfensters verwerfen.
    (setq active (vl-remove-if
      '(lambda (q) (< (car q) (- (car titem) tol))) active))
    ;; Kandidaten rechts bis einschliesslich Suchfenster hinzufuegen.
    (while (and remaining (<= (caar remaining) (+ (car titem) tol)))
      (setq active (cons (car remaining) active)
            remaining (cdr remaining)))
    (setq best nil bestD nil)
    (foreach q active
      (setq d (+ (expt (- (car q) (car titem)) 2.0)
                 (expt (- (cadr q) (cadr titem)) 2.0)))
      (if (and (<= d (* tol tol)) (or (null bestD) (< d bestD)))
        (setq best q bestD d)))
    (if best
      (progn
        (setq pairs (cons (list (caddr titem) (caddr best)) pairs))
        (setq active (vl-remove best active)))
      (setq unmatched (1+ unmatched)))
    (setq done (1+ done))
    (if (= 0 (rem done 100))
      (JG11-Progress "Zuordnung" done total phaseStart)))
  (JG11-Progress "Zuordnung abgeschlossen" done total phaseStart)
  (setq phaseStart (getvar "DATE") done 0 total (length pairs))
  (princ (strcat "\n[JUSTGROESSE] Skalierung gestartet: " (itoa total) " Paare."))
  ;; Nur vollstaendige Paare bearbeiten, um falsche Groessen zu vermeiden.
  (foreach pair pairs
    (setq obj (vlax-ename->vla-object (car pair))
          h (vla-get-Height obj))
    (if (> h 0.0)
      (progn
        (setq result
          (vl-catch-all-apply 'vla-ScaleEntity
            (list (vlax-ename->vla-object (cadr pair))
                  (vlax-3d-point (JG11-TextCenter (car pair)))
                  (/ newH h))))
        (if (vl-catch-all-error-p result)
          (setq failCount (1+ failCount))
          (progn
            (setq qcount (1+ qcount))
            (setq result (vl-catch-all-apply 'vla-put-Height (list obj newH)))
            (if (vl-catch-all-error-p result)
              (setq failCount (1+ failCount))
              (setq tcount (1+ tcount))))))
      (setq failCount (1+ failCount)))
    (setq done (1+ done))
    (if (= 0 (rem done 100))
      (JG11-Progress "Skalierung" done total phaseStart)))
  (JG11-Progress "Skalierung abgeschlossen" done total phaseStart)
  (list tcount qcount unmatched failCount))

(defun C:JUSTGROESSE (/ *error* doc undo ss newH data counts started oldRegen)
  (vl-load-com)
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)) undo nil)
  (defun *error* (msg)
    (if undo (vla-EndUndoMark doc))
    (if oldRegen (setvar "REGENMODE" oldRegen))
    (if (and msg (not (member msg '("Function cancelled" "quit / exit abort"))))
      (princ (strcat "\nJUSTGROESSE Fehler: " msg)))
    (princ))
  (princ "\n[JUSTGROESSE V1.2 TEST] TEMP_JUSTNR-Anzeigen waehlen: ")
  (setq ss (ssget '((8 . "TEMP_JUSTNR") (0 . "TEXT,LWPOLYLINE"))))
  (if ss
    (progn
      (initget 6)
      (setq newH (getreal "\nNeue Texthoehe <20>: "))
      (if (null newH) (setq newH 20.0))
      (setq started (getvar "DATE"))
      (princ (strcat "\n[JUSTGROESSE] Auswahl: " (itoa (sslength ss))
                     " Objekte. Erfasse und sortiere ..."))
      (setq data (JG11-Collect ss))
      (princ (strcat "\n[JUSTGROESSE] Erfassung fertig nach "
                     (rtos (JG11-Seconds started) 2 1) " s."))
      (if (car data)
        (progn
          (setq oldRegen (getvar "REGENMODE"))
          (setvar "REGENMODE" 0)
          (vla-StartUndoMark doc)
          (setq undo T)
          (setq counts (JG11-Run (car data) (cadr data) newH))
          (vla-EndUndoMark doc)
          (setq undo nil)
          (setvar "REGENMODE" oldRegen oldRegen nil)
          (princ "\n[JUSTGROESSE] Abschliessende Regeneration ...")
          (vla-Regen doc acAllViewports)
          (princ (strcat
            "\n[JUSTGROESSE] Texte geaendert: " (itoa (nth 0 counts))
            " / Quadrate skaliert: " (itoa (nth 1 counts))
            "\n[JUSTGROESSE] Texte ohne zugeordnetes Quadrat: " (itoa (nth 2 counts))
            " / Fehler: " (itoa (nth 3 counts))
            "\n[JUSTGROESSE] Laufzeit: "
            (rtos (* 86400.0 (- (getvar "DATE") started)) 2 1) " Sekunden.")))
        (princ "\nKeine TEXT-Objekte ausgewaehlt.")))
    (princ "\nKeine TEMP_JUSTNR-Anzeigen ausgewaehlt."))
  (princ))

(princ "\nJUSTGROESSE V1.2 TEST geladen. Befehl: JUSTGROESSE")
(princ)
