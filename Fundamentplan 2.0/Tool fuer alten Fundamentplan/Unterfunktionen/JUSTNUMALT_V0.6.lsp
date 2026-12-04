;;; JUSTNUMALT V0.6 TEST
;;; Reads type/position pairs from all drawing-wide type plates in model space.
;;; Writes the matching position into JUSTNR for selected direct blocks and
;;; blocks on the first level inside selected FP- or FP_ block references.
;;; Test only on a backup drawing.
(vl-load-com)

(setq *JNA6-LabelNames*
  '("TYPENSCHILD_JUSTIERTYPEN"
    "TYPENSCHILD_JUSTIERTYPEN_OHNE_NUMMER"))

(setq *JNA6-PositionTags* '("TP"))
(setq *JNA6-TypeTags* '("BEZ.DEUTSCH"))
(setq *JNA6-TargetTags* '("TYP"))

(defun JNA6-Name (obj)
  (if (vlax-property-available-p obj 'EffectiveName)
    (vla-get-EffectiveName obj)
    (vla-get-Name obj)))

(defun JNA6-Starts (text prefix)
  (and text
       (>= (strlen text) (strlen prefix))
       (= (strcase (substr text 1 (strlen prefix))) (strcase prefix))))

(defun JNA6-FP-P (name)
  (or (JNA6-Starts name "FP-")
      (JNA6-Starts name "FP_")))

(defun JNA6-Label-P (name)
  (if (member (strcase name) *JNA6-LabelNames*) T nil))

(defun JNA6-Trim (text)
  (if text (vl-string-trim " " text) ""))

(defun JNA6-Attributes (blockRef / result att)
  (setq result nil)
  (if (= :vlax-true (vla-get-HasAttributes blockRef))
    (foreach att (vlax-invoke blockRef 'GetAttributes)
      (setq result
        (cons
          (cons (strcase (vla-get-TagString att))
                (JNA6-Trim (vla-get-TextString att)))
          result))))
  result)

(defun JNA6-ValueByTags (attributes tags / value item tag)
  (setq value nil)
  (foreach tag tags
    (if (and (not value)
             (setq item (assoc tag attributes))
             (/= (cdr item) ""))
      (setq value (cdr item))))
  value)

(defun JNA6-NumericFallback (attributes / count value item)
  (setq count 0 value nil)
  (foreach item attributes
    (if (and (/= (cdr item) "") (distof (cdr item) 2))
      (progn
        (setq count (1+ count))
        (setq value (cdr item)))))
  (if (= count 1) value nil))

(defun JNA6-TextFallback (attributes / count value item)
  (setq count 0 value nil)
  (foreach item attributes
    (if (and (/= (cdr item) "")
             (not (distof (cdr item) 2))
             (not (member (car item) *JNA6-PositionTags*)))
      (progn
        (setq count (1+ count))
        (setq value (cdr item)))))
  (if (= count 1) value nil))

(defun JNA6-ReadLabel (label / attributes position typeValue)
  (setq attributes (JNA6-Attributes label))
  (setq position (JNA6-ValueByTags attributes *JNA6-PositionTags*))

  (setq typeValue (JNA6-ValueByTags attributes *JNA6-TypeTags*))

  (if (and position typeValue)
    (list (strcase typeValue) position)
    nil))

(defun JNA6-BuildMap (doc / result model obj data old conflict)
  (setq result nil model (vla-get-ModelSpace doc))
  (vlax-for obj model
    (if (and (= (vla-get-ObjectName obj) "AcDbBlockReference")
             (JNA6-Label-P (JNA6-Name obj)))
      (progn
        (setq data (JNA6-ReadLabel obj))
        (if data
          (progn
            (setq old (assoc (car data) result))
            (cond
              ((not old) (setq result (cons (cons (car data) (cadr data)) result)))
              ((/= (cdr old) (cadr data))
               (princ (strcat "\n[JUSTNUMALT] WARNUNG: Typ " (car data)
                              " hat mehrere Positionen: " (cdr old)
                              " und " (cadr data) ". Typ wird gesperrt."))
               (setq result (subst (cons (car data) nil) old result)))))))))
  result)

(defun JNA6-TargetType (blockRef / attributes value)
  (setq attributes (JNA6-Attributes blockRef))
  (setq value (JNA6-ValueByTags attributes *JNA6-TargetTags*))
  (if value (strcase value) nil))

(defun JNA6-SetJustnr (blockRef position / changed att)
  (setq changed nil)
  (if (= :vlax-true (vla-get-HasAttributes blockRef))
    (foreach att (vlax-invoke blockRef 'GetAttributes)
      (if (= (strcase (vla-get-TagString att)) "JUSTNR")
        (progn
          (vla-put-TextString att position)
          (setq changed T)))))
  (if changed (vla-Update blockRef))
  changed)

(defun JNA6-ProcessTarget (blockRef positionMap / name typeValue pair result)
  (setq name (strcase (JNA6-Name blockRef)))
  (cond
    ((or (JNA6-FP-P name) (JNA6-Label-P name)) 0)
    (T
      (setq typeValue (JNA6-TargetType blockRef))
      (if (not typeValue)
        (setq result 2)
        (progn
          (setq pair (assoc typeValue positionMap))
          (cond
            ((or (not pair) (not (cdr pair))) (setq result 3))
            ((JNA6-SetJustnr blockRef (cdr pair)) (setq result 1))
            (T (setq result 4)))))
      result)))

(defun JNA6-Run (/ doc positionMap selection index ref name definition nested code
                   updated noType noMatch noJustnr oldEcho undoOpen)
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object))
        oldEcho (getvar "CMDECHO")
        undoOpen nil
        updated 0 noType 0 noMatch 0 noJustnr 0)

  (princ "\n[JUSTNUMALT] Suche Typenschilder zeichnungsweit im Modellbereich ...")
  (setq positionMap (JNA6-BuildMap doc))

  (if (not positionMap)
    (princ "\n[JUSTNUMALT] Keine auswertbaren Typenschilder gefunden. Keine Aenderung.")
    (progn
      (princ (strcat "\n[JUSTNUMALT] Auswertbare Typen gefunden: "
                     (itoa (length positionMap))))
      (princ "\n[JUSTNUMALT] Bereich mit den zu nummerierenden FP-/FP_-Bloecken markieren: ")
      (setq selection (ssget '((0 . "INSERT"))))
      (if (not selection)
        (princ "\n[JUSTNUMALT] Keine Blockreferenzen ausgewaehlt.")
        (progn
          (setvar "CMDECHO" 0)
          (vla-StartUndoMark doc)
          (setq undoOpen T index 0)
          (princ "\n[JUSTNUMALT] START: Positionen werden uebernommen. Bitte warten ...")
          (while (< index (sslength selection))
            (setq ref (vlax-ename->vla-object (ssname selection index))
                  name (strcase (JNA6-Name ref)))
            (if (JNA6-FP-P name)
              (progn
                (setq definition
                  (vl-catch-all-apply 'vla-Item
                    (list (vla-get-Blocks doc) name)))
                (if (not (vl-catch-all-error-p definition))
                  (vlax-for nested definition
                    (if (= (vla-get-ObjectName nested) "AcDbBlockReference")
                      (progn
                        (setq code (JNA6-ProcessTarget nested positionMap))
                        (cond
                          ((= code 1) (setq updated (1+ updated)))
                          ((= code 2) (setq noType (1+ noType)))
                          ((= code 3) (setq noMatch (1+ noMatch)))
                          ((= code 4) (setq noJustnr (1+ noJustnr)))))))))
              (progn
                (setq code (JNA6-ProcessTarget ref positionMap))
                (cond
                  ((= code 1) (setq updated (1+ updated)))
                  ((= code 2) (setq noType (1+ noType)))
                  ((= code 3) (setq noMatch (1+ noMatch)))
                  ((= code 4) (setq noJustnr (1+ noJustnr))))))
            (setq index (1+ index)))
          (vla-Regen doc acAllViewports)
          (vla-EndUndoMark doc)
          (setq undoOpen nil)
          (setvar "CMDECHO" oldEcho)
          (princ "\n[JUSTNUMALT] DURCHLAUF ABGESCHLOSSEN. Ergebnis pruefen.")
          (princ (strcat "\n[JUSTNUMALT] JUSTNR aktualisiert: " (itoa updated)))
          (princ (strcat "\n[JUSTNUMALT] Ziel ohne erkennbaren Typ: " (itoa noType)))
          (princ (strcat "\n[JUSTNUMALT] Kein passendes Typenschild: " (itoa noMatch)))
          (princ (strcat "\n[JUSTNUMALT] Ziel ohne JUSTNR-Attribut: " (itoa noJustnr)))))))
  (princ))

(defun c:JUSTNUMALT ()
  (JNA6-Run)
  (princ))

(princ "\nJUSTNUMALT V0.6 TEST geladen. Befehl: JUSTNUMALT")
(princ)
