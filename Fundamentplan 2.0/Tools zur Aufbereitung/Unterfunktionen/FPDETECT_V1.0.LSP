;=========================================================
; FPDETECTSF.LSP
;
; Erkennt Kreise eines bestimmten Durchmessers
; innerhalb eines gewählten Blocks und erzeugt
; entsprechende Kreise im Modellbereich auf AM_4.
;
; Befehl:
; FPDETECTSF
;=========================================================

(vl-load-com)

;---------------------------------------------------------
; Layer anlegen falls nicht vorhanden
;---------------------------------------------------------
(defun FPDSF-MakeLayer (layname color)

  (if (not (tblsearch "LAYER" layname))
    (entmake
      (list
        '(0 . "LAYER")
        '(100 . "AcDbSymbolTableRecord")
        '(100 . "AcDbLayerTableRecord")
        (cons 2 layname)
        (cons 62 color)
        (cons 70 0)
      )
    )
  )
)

;---------------------------------------------------------
; Hauptbefehl
;---------------------------------------------------------
(defun c:FPDETECT
(
 /
 ent
 ed
 blkname
 blkobj
 blkins
 dia
 tol

 inspt
 rot
 sx
 sy

 obj

 cen
 rad

 x
 y

 wcspt

 cnt
)

  (setq tol 0.01)

  (FPDSF-MakeLayer "AM_4" 3)

  ;-------------------------------------
  ; Block wählen
  ;-------------------------------------
  (setq ent (car (entsel "\nReferenzblock wählen: ")))

  (if
    (and ent
         (= (cdr (assoc 0 (entget ent))) "INSERT")
    )

    (progn

      (setq ed (entget ent))
      (setq blkname (cdr (assoc 2 ed)))

      ;---------------------------------
      ; Durchmesser abfragen
      ;---------------------------------
      (setq dia
        (getreal
          "\nZu suchender Kreisdurchmesser: "
        )
      )

      (if dia

        (progn

          (setq blkins (vlax-ename->vla-object ent))

          (setq inspt
            (vlax-get blkins 'InsertionPoint)
          )

          (setq rot
            (vlax-get blkins 'Rotation)
          )

          (setq sx
            (vlax-get blkins 'XScaleFactor)
          )

          (setq sy
            (vlax-get blkins 'YScaleFactor)
          )

          (setq blkobj
            (vla-item
              (vla-get-Blocks
                (vla-get-ActiveDocument
                  (vlax-get-acad-object)
                )
              )
              blkname
            )
          )

          (setq cnt 0)

          ;---------------------------------
          ; Blockdefinition durchsuchen
          ;---------------------------------
          (vlax-for obj blkobj

            (if
              (= (vla-get-ObjectName obj) "AcDbCircle")

              (progn

                (setq rad
                  (vla-get-Radius obj)
                )

                (if
                  (<
                    (abs
                      (- (* rad 2.0) dia)
                    )
                    tol
                  )

                  (progn

                    (setq cen
                      (vlax-get obj 'Center)
                    )

                    ;-------------------
                    ; Transformieren
                    ;-------------------
                    (setq x
                      (+ (car inspt)
                         (- (* (nth 0 cen) sx (cos rot))
                            (* (nth 1 cen) sy (sin rot))
                         )
                      )
                    )

                    (setq y
                      (+ (cadr inspt)
                         (+ (* (nth 0 cen) sx (sin rot))
                            (* (nth 1 cen) sy (cos rot))
                         )
                      )
                    )

                    (setq wcspt
                      (list x y 0.0)
                    )

                    ;-------------------
                    ; Kreis erzeugen
                    ;-------------------
                    (entmakex
                      (list
                        '(0 . "CIRCLE")
                        '(100 . "AcDbEntity")
                        '(8 . "AM_4")
                        '(100 . "AcDbCircle")
                        (cons 10 wcspt)
                        (cons 40 (/ dia 2.0))
                      )
                    )

                    (setq cnt (1+ cnt))

                  )
                )
              )
            )
          )

          (prompt
            (strcat
              "\n"
              (itoa cnt)
              " Kreis(e) erzeugt."
            )
          )
        )
      )
    )

    (prompt "\nKein Block gewählt.")
  )

  (princ)
)

(prompt "\nFPDETECTSF geladen.")
(princ)