;;; ================================================================
;;; POSITIONSNUMMERDEL V0.1 TEST
;;; Loescht Blockreferenzen mit exakt dem Namen "Positionsnummer"
;;; - direkt im Modellbereich
;;; - innerhalb FP-GM*-Blockdefinitionen, erste Ebene
;;; Kein rekursives Durchsuchen, keine XRefs, kein PURGE.
;;; Die Blockdefinition "Positionsnummer" bleibt erhalten.
;;; VORHER DWG SICHERN. Nur in einer Testkopie ausfuehren.
;;; ================================================================
(vl-load-com)

(defun PND:Try (fn args / r)
  (setq r (vl-catch-all-apply fn args))
  (if (vl-catch-all-error-p r) nil r)
)

(defun PND:Name (obj / n)
  (setq n (if (vlax-property-available-p obj 'EffectiveName)
            (PND:Try 'vla-get-EffectiveName (list obj))))
  (if (or (null n) (= n ""))
    (setq n (PND:Try 'vla-get-Name (list obj))))
  n
)

(defun PND:Match (obj)
  (and (= (vla-get-ObjectName obj) "AcDbBlockReference")
       (= (strcase (PND:Name obj)) "POSITIONSNUMMER"))
)

(defun PND:Collect (doc / targets direct nested model blocks b obj)
  (setq direct 0 nested 0)
  ;; Ausschliesslich ModelSpace, keine Papierlayouts.
  (setq model (vla-get-ModelSpace doc))
  (vlax-for obj model
    (if (PND:Match obj)
      (progn (setq targets (cons obj targets))
             (setq direct (1+ direct)))))
  ;; Ausschliesslich erste Ebene der FP-GM*-Blockdefinitionen.
  (setq blocks (vla-get-Blocks doc))
  (vlax-for b blocks
    (if (and (= (vla-get-IsXRef b) :vlax-false)
             (= (vla-get-IsLayout b) :vlax-false)
             (wcmatch (strcase (vla-get-Name b)) "FP-GM*"))
      (vlax-for obj b
        (if (PND:Match obj)
          (progn (setq targets (cons obj targets))
                 (setq nested (1+ nested)))))))
  (list (reverse targets) direct nested)
)

(defun c:POSITIONSNUMMERDEL
  (/ *error* doc undo info targets direct nested choice obj result deleted failed)
  (vl-load-com)
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object))
        undo nil deleted 0 failed 0)
  (defun *error* (msg)
    (if undo
      (progn (PND:Try 'vla-EndUndoMark (list doc))
             (setq undo nil)))
    (if (and msg (/= msg "Function cancelled")
             (/= msg "quit / exit abort"))
      (prompt (strcat "\nPOSITIONSNUMMERDEL Fehler: " msg)))
    (princ))

  (prompt "\nPOSITIONSNUMMERDEL V0.1 TEST")
  (setq info (PND:Collect doc)
        targets (car info)
        direct (cadr info)
        nested (caddr info))
  (prompt (strcat "\nPositionsnummer im Modellbereich: " (itoa direct)))
  (prompt (strcat "\nPositionsnummer innerhalb FP-GM*: " (itoa nested)))
  (cond
    ((null targets) (prompt "\nKeine passenden Blockreferenzen gefunden."))
    (T
      (prompt "\nACHTUNG: Die gefundenen Blockreferenzen werden geloescht.")
      (prompt "\nDie Blockdefinition bleibt erhalten.")
      (initget "Ja Nein")
      (setq choice
        (getkword "\nAlle gefundenen Positionsnummer-Bloecke loeschen? [Ja/Nein] <Nein>: "))
      (if (/= choice "Ja")
        (prompt "\nAbgebrochen, keine Aenderung.")
        (progn
          (vla-StartUndoMark doc)
          (setq undo T)
          (foreach obj targets
            (setq result (vl-catch-all-apply 'vla-Delete (list obj)))
            (if (vl-catch-all-error-p result)
              (setq failed (1+ failed))
              (setq deleted (1+ deleted))))
          (vla-Regen doc 1)
          (vla-EndUndoMark doc)
          (setq undo nil)
          (prompt (strcat "\nGeloeschte Blockreferenzen: " (itoa deleted)))
          (prompt (strcat "\nNicht geloescht / Fehler: " (itoa failed)))
          (prompt "\nFertig. Rueckgaengig ueber UNDO moeglich."))))
  (princ)
))

(prompt "\nPOSITIONSNUMMERDEL V0.1 TEST geladen. Befehl: POSITIONSNUMMERDEL")
(princ)
