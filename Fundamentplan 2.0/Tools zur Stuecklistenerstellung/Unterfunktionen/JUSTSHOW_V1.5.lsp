;;; JUSTSHOW V1.5
;;; Bereichsfilter verwendet jetzt dasselbe BKS wie die Fensterauswahl.
;;; Grundlage: JUSTSHOW V1.5
;;; Einzige funktionale Aenderung: Quadrat per entmake als WKS-LWPOLYLINE
;;; statt RECTANG (BKS-abhaengig). Zweistufige Transformation unveraendert.
(vl-load-com)

(defun JS13-Name (obj)
  (if (vlax-property-available-p obj 'EffectiveName)
    (vla-get-EffectiveName obj)
    (vla-get-Name obj)))

(defun JS13-FP-P (name / upper)
  (setq upper (strcase name))
  (or (wcmatch upper "FP-*") (wcmatch upper "FP_*")))

(defun JS13-Point (variantPoint)
  (vlax-safearray->list (vlax-variant-value variantPoint)))

(defun JS13-Origin (blockDef)
  (if (vlax-property-available-p blockDef 'Origin)
    (JS13-Point (vla-get-Origin blockDef))
    '(0.0 0.0 0.0)))

(defun JS13-Transform (point blockRef blockOrigin / ins ang sx sy sz ox oy oz dx dy dz)
  (setq ins (JS13-Point (vla-get-InsertionPoint blockRef))
        ang (vla-get-Rotation blockRef)
        sx  (vla-get-XScaleFactor blockRef)
        sy  (vla-get-YScaleFactor blockRef)
        sz  (if (vlax-property-available-p blockRef 'ZScaleFactor)
              (vla-get-ZScaleFactor blockRef) 1.0)
        ox  (if blockOrigin (car blockOrigin) 0.0)
        oy  (if blockOrigin (cadr blockOrigin) 0.0)
        oz  (if (and blockOrigin (caddr blockOrigin)) (caddr blockOrigin) 0.0)
        dx  (* sx (- (car point) ox))
        dy  (* sy (- (cadr point) oy))
        dz  (* sz (- (if (caddr point) (caddr point) 0.0) oz)))
  (list
    (+ (car ins) (- (* dx (cos ang)) (* dy (sin ang))))
    (+ (cadr ins) (+ (* dx (sin ang)) (* dy (cos ang))))
    (+ (if (caddr ins) (caddr ins) 0.0) dz)))

(defun JS13-JustnrValue (blockRef / value att)
  (setq value nil)
  (if (= :vlax-true (vla-get-HasAttributes blockRef))
    (foreach att (vlax-invoke blockRef 'GetAttributes)
      (if (= (strcase (vla-get-TagString att)) "JUSTNR")
        (setq value (vla-get-TextString att)))))
  value)

(defun JS13-JustnrDefPoint (blocks blockRef / def obj point)
  (setq point nil
        def (vl-catch-all-apply 'vla-Item (list blocks (JS13-Name blockRef))))
  (if (not (vl-catch-all-error-p def))
    (vlax-for obj def
      (if (and (not point)
               (= (vla-get-ObjectName obj) "AcDbAttributeDefinition")
               (= (strcase (vla-get-TagString obj)) "JUSTNR"))
        (setq point (JS13-Point (vla-get-InsertionPoint obj))))))
  (if point (list point def) nil))

(defun JS13-Inside (pt p1 p2)
  (and (>= (car pt) (min (car p1) (car p2)))
       (<= (car pt) (max (car p1) (car p2)))
       (>= (cadr pt) (min (cadr p1) (cadr p2)))
       (<= (cadr pt) (max (cadr p1) (cadr p2)))))

(defun JS13-Draw (pt value txtH half / x y z)
  ;; pt ist bereits im WKS. Rechteck und Text werden nun beide per
  ;; entmake im WKS erzeugt, unabhaengig vom aktuellen BKS.
  (setq x (car pt)
        y (cadr pt)
        z (if (caddr pt) (caddr pt) 0.0))
  (entmake
    (list
      '(0 . "LWPOLYLINE")
      '(100 . "AcDbEntity")
      '(8 . "TEMP_JUSTNR")
      '(100 . "AcDbPolyline")
      '(90 . 4)
      '(70 . 1)
      (cons 38 z)
      (cons 10 (list (- x half) (- y half)))
      (cons 10 (list (+ x half) (- y half)))
      (cons 10 (list (+ x half) (+ y half)))
      (cons 10 (list (- x half) (+ y half)))))
  (entmake
    (list
      '(0 . "TEXT")
      '(100 . "AcDbEntity")
      '(8 . "TEMP_JUSTNR")
      '(100 . "AcDbText")
      (cons 10 pt)
      (cons 11 pt)
      (cons 40 txtH)
      (cons 1 value)
      '(50 . 0.0)
      '(72 . 1)
      '(73 . 2))))

(defun C:JUSTSHOW
  (/ p1 p2 ss ssTemp doc blocks i obj fpName fpDef fpOrigin
     subEnt nr defData localPt justDef justOrigin pointInFP worldPt
     txtH half shown missing startTime elapsedSeconds)

  (if (not *JUST-TXTH*) (setq *JUST-TXTH* 20.0))
  (if (not *JUST-HALF*) (setq *JUST-HALF* 15.0))
  (setq txtH *JUST-TXTH* half *JUST-HALF* shown 0 missing 0)

  (if (not (tblsearch "LAYER" "TEMP_JUSTNR"))
    (entmake
      '((0 . "LAYER")
        (100 . "AcDbSymbolTableRecord")
        (100 . "AcDbLayerTableRecord")
        (2 . "TEMP_JUSTNR")
        (70 . 0)
        (62 . 2))))

  (setq p1 (getpoint "\nErste Ecke: "))
  (if p1
    (progn
      (setq p2 (getcorner p1 "\nGegenecke: "))
      (if p2
        (progn
          (setq startTime (getvar "DATE"))
          (princ "\n[JUSTSHOW] Erzeugung gestartet. Bitte warten ...")
          (setq ssTemp (ssget "_C" p1 p2 '((8 . "TEMP_JUSTNR"))))
          (if ssTemp (command "_.ERASE" ssTemp ""))
          ;; ssget _C interpretiert die Fensterpunkte im aktuellen BKS.
          ;; Der spaetere Punktfilter arbeitet deshalb ebenfalls im BKS.
          (setq ss (ssget "_C" p1 p2 '((0 . "INSERT"))))
          (if ss
            (progn
              (setq doc (vla-get-ActiveDocument (vlax-get-acad-object))
                    blocks (vla-get-Blocks doc)
                    i 0)
              (while (< i (sslength ss))
                (setq obj (vlax-ename->vla-object (ssname ss i))
                      fpName (JS13-Name obj))
                (if (JS13-FP-P fpName)
                  (progn
                    (setq fpDef (vl-catch-all-apply 'vla-Item (list blocks fpName)))
                    (if (not (vl-catch-all-error-p fpDef))
                      (progn
                        (setq fpOrigin (JS13-Origin fpDef))
                        (vlax-for subEnt fpDef
                          (if (and (= (vla-get-ObjectName subEnt) "AcDbBlockReference")
                                   (= :vlax-true (vla-get-HasAttributes subEnt)))
                            (progn
                              (setq nr (JS13-JustnrValue subEnt))
                              (if (and nr (/= nr "") (/= nr "00"))
                                (progn
                                  (setq defData (JS13-JustnrDefPoint blocks subEnt))
                                  (if defData
                                    (progn
                                      (setq localPt (car defData)
                                            justDef (cadr defData)
                                            justOrigin (JS13-Origin justDef)
                                            pointInFP (JS13-Transform localPt subEnt justOrigin)
                                            worldPt (JS13-Transform pointInFP obj fpOrigin))
                                      (if (JS13-Inside (trans worldPt 0 1) p1 p2)
                                        (progn
                                          (JS13-Draw worldPt nr txtH half)
                                          (setq shown (1+ shown)))))
                                    (setq missing (1+ missing))))))))))))
                (setq i (1+ i)))
              (setq elapsedSeconds (* 86400.0 (- (getvar "DATE") startTime)))
              (princ
                (strcat "\n[JUSTSHOW] ERFOLGREICH ABGESCHLOSSEN."
                        "\n[JUSTSHOW] Erzeugte Nummernanzeigen: " (itoa shown)
                        "\n[JUSTSHOW] Laufzeit: " (rtos elapsedSeconds 2 1) " Sekunden."
                        "\n[JUSTSHOW] JUSTNR-Definition nicht gefunden: " (itoa missing)
                        "\n[JUSTSHOW] Texthoehe: " (rtos txtH 2 1)
                        " mm / Quadrat: " (rtos (* half 2.0) 2 1) " mm.")))
            (princ "\nKeine FP-/FP_-Bloecke im gewaehlten Bereich gefunden."))))))
  (princ))

(princ "\nJUSTSHOW V1.5 TEST geladen. Befehl: JUSTSHOW")
(princ)
