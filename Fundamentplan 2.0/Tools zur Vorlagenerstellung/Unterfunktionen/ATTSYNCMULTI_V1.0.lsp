;;; ============================================================
;;; ATTSYNCMULTI V1.0 TEST - AutoCAD Mechanical 2025
;;; Mehrere Blockreferenzen waehlen, ATTSYNC je Blockname einmal.
;;; Eigenstaendiger Befehl, ueberschreibt NICHT AutoCAD ATTSYNC.
;;; ACHTUNG: ATTSYNC kann bestehende Attributreferenzen entfernen,
;;; wenn ihre Tags in der Blockdefinition nicht vorhanden sind.
;;; Vorher eine Sicherungskopie der DWG anlegen.
;;; ============================================================
(vl-load-com)

(defun ASM:BlockName (obj / value)
  (setq value
    (if (vlax-property-available-p obj 'EffectiveName)
      (vl-catch-all-apply 'vla-get-EffectiveName (list obj))
      nil))
  (if (or (null value) (vl-catch-all-error-p value) (= value ""))
    (setq value (vl-catch-all-apply 'vla-get-Name (list obj))))
  (if (vl-catch-all-error-p value) nil value)
)

(defun ASM:HasDefinitions (doc name / def found item)
  (setq def (vl-catch-all-apply 'vla-Item
              (list (vla-get-Blocks doc) name)))
  (if (vl-catch-all-error-p def)
    nil
    (progn
      (vlax-for item def
        (if (= (vla-get-ObjectName item) "AcDbAttributeDefinition")
          (setq found T)))
      found))
)

(defun c:ATTSYNCMULTI
  (/ *error* doc ss idx obj name names seen result ok skipped undo)
  (vl-load-com)
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object))
        undo nil)
  (defun *error* (msg)
    (if undo
      (progn (vl-catch-all-apply 'vla-EndUndoMark (list doc))
             (setq undo nil)))
    (if (and msg
             (/= msg "Function cancelled")
             (/= msg "quit / exit abort"))
      (prompt (strcat "\nATTSYNCMULTI Fehler: " msg)))
    (princ))

  (prompt "\nATTSYNCMULTI V1.0 TEST")
  (prompt "\nWARNUNG: ATTSYNC entfernt Referenzattribute ohne ATTDEF!")
  (prompt "\nBlockreferenzen mehrerer Typen markieren: ")
  (setq ss (ssget '((0 . "INSERT"))))
  (if (null ss)
    (prompt "\nKeine Bloecke ausgewaehlt.")
    (progn
      (setq idx 0)
      (while (< idx (sslength ss))
        (setq obj (vlax-ename->vla-object (ssname ss idx))
              name (ASM:BlockName obj))
        (if (and name
                 (not (wcmatch name "`**"))
                 (not (member (strcase name) seen)))
          (progn
            (setq seen (cons (strcase name) seen))
            (setq names (cons name names))))
        (setq idx (1+ idx)))
      (setq names (reverse names))
      (if (null names)
        (prompt "\nKeine geeigneten Blocktypen gefunden.")
        (progn
          (prompt (strcat "\nUnterschiedliche Blocktypen: "
                          (itoa (length names))))
          (initget "Ja Nein")
          (if (= (getkword "\nATTSYNC fuer diese Typen ausfuehren? [Ja/Nein] <Nein>: ") "Ja")
            (progn
              (vla-StartUndoMark doc)
              (setq undo T ok 0 skipped 0)
              (foreach name names
                (if (ASM:HasDefinitions doc name)
                  (progn
                    (prompt (strcat "\nSynchronisiere: " name))
                    ;; Die Bestatigungsfrage von ATTSYNC wird mit Ja beantwortet.
                    ;; Bei abweichendem Mechanical-Prompt wird ein Fehler gemeldet.
                    (setq result (vl-catch-all-apply 'vl-cmdf
                                   (list "_.ATTSYNC" "_Name" name "_Yes")))
                    (if (vl-catch-all-error-p result)
                      (prompt (strcat "\nFEHLER bei: " name))
                      (setq ok (1+ ok))))
                  (progn
                    (setq skipped (1+ skipped))
                    (prompt (strcat "\nUebersprungen, keine ATTDEF: " name)))))
              (vla-Regen doc 1)
              (vla-EndUndoMark doc)
              (setq undo nil)
              (prompt (strcat "\nFertig. Synchronisiert: " (itoa ok)
                              " | Ohne ATTDEF uebersprungen: " (itoa skipped))))
            (prompt "\nAbgebrochen. Keine Aenderung."))))))
  (princ))

(prompt "\nATTSYNCMULTI V1.0 TEST geladen. Befehl: ATTSYNCMULTI")
(princ)
