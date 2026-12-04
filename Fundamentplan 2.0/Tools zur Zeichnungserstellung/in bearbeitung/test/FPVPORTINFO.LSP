(vl-load-com)

;; ============================================================
;; FPVPORTINFO
;;
;; Diagnose fuer einen von AutoCAD Mechanical erzeugten
;; Papierbereichs-Viewport.
;;
;; Ziel:
;;
;; Herausfinden, wie der von AMSCAREA / AMVPORTAUTO erzeugte
;; Viewport mit dem Mechanical-Skalierbereich verknuepft ist.
;;
;; Gesucht werden insbesondere:
;;
;; - Handle des Skalierbereichs
;; - GENIUS-XData
;; - Mechanical-Reactor-Daten
;; - Layout-Zuordnung
;; - Viewport-Massstab
;; - Owner / Extension Dictionary
;;
;; Bekannter Skalierbereich aus dem ersten Test:
;;
;; Handle: 1DD6
;; XData:
;; GENIUS_GENSCREG_15
;;   1040 = 20.0
;;   1040 = 1.0
;;   1070 = 2
;;
;; FPVPORTINFO veraendert NICHTS.
;; ============================================================


;; ============================================================
;; TRENNLINIE
;; ============================================================

(defun FPVPORTINFO-LINIE ()

  (princ
    "\n------------------------------------------------------------"
  )
)


;; ============================================================
;; WERT ALS TEXT
;; ============================================================

(defun FPVPORTINFO-WERT-TEXT
  (
    wert
  )

  (cond

    ((null wert)
     "<NIL>"
    )

    ((= (type wert) 'STR)
     wert
    )

    ((= (type wert) 'INT)
     (itoa wert)
    )

    ((= (type wert) 'REAL)
     (rtos wert 2 8)
    )

    ((= (type wert) 'ENAME)

     (strcat
       "<ENAME "
       (if
         (cdr
           (assoc
             5
             (entget wert)
           )
         )

         (cdr
           (assoc
             5
             (entget wert)
           )
         )

         "?"
       )
       ">"
     )
    )

    (T
     (vl-princ-to-string wert)
    )
  )
)


;; ============================================================
;; GRUNDINFORMATIONEN
;; ============================================================

(defun FPVPORTINFO-GRUNDINFO
  (
    entity
    objekt
    /
    dxf
    typ
    handle
    layer
    layout
  )

  (setq dxf
    (entget entity)
  )

  (setq typ
    (cdr
      (assoc 0 dxf)
    )
  )

  (setq handle
    (cdr
      (assoc 5 dxf)
    )
  )

  (setq layer
    (cdr
      (assoc 8 dxf)
    )
  )

  (setq layout
    (cdr
      (assoc 410 dxf)
    )
  )

  (FPVPORTINFO-LINIE)

  (princ
    "\nGRUNDINFORMATIONEN"
  )

  (FPVPORTINFO-LINIE)

  (princ
    (strcat
      "\nDXF-Typ: "
      (if typ typ "<unbekannt>")
    )
  )

  (princ
    (strcat
      "\nObjectName: "
      (vla-get-ObjectName objekt)
    )
  )

  (princ
    (strcat
      "\nHandle: "
      (if handle handle "<kein Handle>")
    )
  )

  (princ
    (strcat
      "\nLayer: "
      (if layer layer "<kein Layer>")
    )
  )

  (princ
    (strcat
      "\nLayout laut DXF 410: "
      (if layout layout "<nicht vorhanden>")
    )
  )

  T
)


;; ============================================================
;; DXF-DATEN
;;
;; "*" fordert alle XData mit an.
;; ============================================================

(defun FPVPORTINFO-DXF-AUSGEBEN
  (
    entity
    /
    daten
    eintrag
  )

  (FPVPORTINFO-LINIE)

  (princ
    "\nDXF-DATEN: ENTGET"
  )

  (FPVPORTINFO-LINIE)

  (setq daten
    (entget
      entity
      '("*")
    )
  )

  (if daten

    (foreach eintrag
      daten

      (princ
        (strcat
          "\n"
          (vl-princ-to-string eintrag)
        )
      )
    )

    (princ
      "\nKeine DXF-Daten vorhanden."
    )
  )

  T
)


;; ============================================================
;; ACTIVE-X-EIGENSCHAFTEN
;; ============================================================

(defun FPVPORTINFO-PROPERTIES-AUSGEBEN
  (
    objekt
    /
    eigenschaften
    eigenschaft
    wert
  )

  (FPVPORTINFO-LINIE)

  (princ
    "\nACTIVE-X-EIGENSCHAFTEN"
  )

  (FPVPORTINFO-LINIE)

  (setq eigenschaften

    '(
      "ObjectName"
      "EntityName"

      "Handle"
      "ObjectID"
      "OwnerID"

      "Layer"
      "Linetype"
      "LinetypeScale"
      "Lineweight"
      "Color"

      "Visible"

      "Center"
      "Width"
      "Height"

      "CustomScale"
      "StandardScale"

      "ViewHeight"
      "ViewCenter"
      "ViewTarget"
      "ViewDirection"
      "TwistAngle"

      "LensLength"

      "DisplayLocked"
      "ViewportOn"

      "Clipped"
      "HasSheetView"

      "AnnotationScale"

      "Application"
      "Database"
      "Document"
    )
  )

  (foreach eigenschaft
    eigenschaften

    (if
      (vlax-property-available-p
        objekt
        eigenschaft
      )

      (progn

        (setq wert
          (vl-catch-all-apply
            'vlax-get-property
            (list
              objekt
              eigenschaft
            )
          )
        )

        (if
          (vl-catch-all-error-p wert)

          (princ
            (strcat
              "\n"
              eigenschaft
              " = <FEHLER>"
            )
          )

          (princ
            (strcat
              "\n"
              eigenschaft
              " = "
              (FPVPORTINFO-WERT-TEXT
                wert
              )
            )
          )
        )
      )
    )
  )

  T
)


;; ============================================================
;; XDATA ALLER REGISTRIERTEN APPIDs
;; ============================================================

(defun FPVPORTINFO-XDATA-AUSGEBEN
  (
    objekt
    /
    app
    appName
    typArray
    wertArray
    ergebnis
    typen
    werte
    index
    etwasGefunden
  )

  (FPVPORTINFO-LINIE)

  (princ
    "\nXDATA NACH REGISTRIERTER APPLIKATION"
  )

  (FPVPORTINFO-LINIE)

  (setq etwasGefunden nil)

  (setq app
    (tblnext
      "APPID"
      T
    )
  )

  (while app

    (setq appName
      (cdr
        (assoc
          2
          app
        )
      )
    )

    (if appName

      (progn

        (setq typArray nil)
        (setq wertArray nil)

        (setq ergebnis
          (vl-catch-all-apply
            'vla-GetXData
            (list
              objekt
              appName
              'typArray
              'wertArray
            )
          )
        )

        (if
          (not
            (vl-catch-all-error-p ergebnis)
          )

          (if
            (and
              typArray
              wertArray
            )

            (progn

              (setq typen
                (vl-catch-all-apply
                  'vlax-safearray->list
                  (list typArray)
                )
              )

              (setq werte
                (vl-catch-all-apply
                  'vlax-safearray->list
                  (list wertArray)
                )
              )

              (if
                (and
                  (not
                    (vl-catch-all-error-p typen)
                  )

                  (not
                    (vl-catch-all-error-p werte)
                  )

                  typen
                  werte
                )

                (progn

                  (setq etwasGefunden T)

                  (princ
                    (strcat
                      "\nAPPID: "
                      appName
                    )
                  )

                  (setq index 0)

                  (while
                    (and
                      (< index (length typen))
                      (< index (length werte))
                    )

                    (princ
                      (strcat
                        "\n  "
                        (itoa
                          (nth index typen)
                        )
                        " = "
                        (FPVPORTINFO-WERT-TEXT
                          (nth index werte)
                        )
                      )
                    )

                    (setq index
                      (1+ index)
                    )
                  )
                )
              )
            )
          )
        )
      )
    )

    (setq app
      (tblnext
        "APPID"
      )
    )
  )

  (if
    (not etwasGefunden)

    (princ
      "\nKeine XData auf dem Viewport gefunden."
    )
  )

  T
)


;; ============================================================
;; OWNER AUSGEBEN
;; ============================================================

(defun FPVPORTINFO-OWNER-AUSGEBEN
  (
    entity
    /
    daten
    owner
    ownerData
    eintrag
  )

  (FPVPORTINFO-LINIE)

  (princ
    "\nOWNER"
  )

  (FPVPORTINFO-LINIE)

  (setq daten
    (entget entity)
  )

  (setq owner
    (cdr
      (assoc
        330
        daten
      )
    )
  )

  (if
    (not owner)

    (princ
      "\nKein Owner per DXF 330 gefunden."
    )

    (progn

      (princ
        (strcat
          "\nOwner ENAME: "
          (vl-princ-to-string owner)
        )
      )

      (setq ownerData
        (entget
          owner
          '("*")
        )
      )

      (if ownerData

        (foreach eintrag
          ownerData

          (princ
            (strcat
              "\n"
              (vl-princ-to-string
                eintrag
              )
            )
          )
        )

        (princ
          "\nOwner konnte nicht gelesen werden."
        )
      )
    )
  )

  T
)


;; ============================================================
;; EXTENSION DICTIONARY DES VIEWPORTS
;; ============================================================

(defun FPVPORTINFO-EXTDICT-AUSGEBEN
  (
    entity
    /
    daten
    dictRef
    dictEntity
    dictData
    eintrag
  )

  (FPVPORTINFO-LINIE)

  (princ
    "\nEXTENSION DICTIONARY"
  )

  (FPVPORTINFO-LINIE)

  (setq daten
    (entget
      entity
      '("*")
    )
  )

  (setq dictRef
    (assoc
      360
      daten
    )
  )

  (if
    (not dictRef)

    (princ
      "\nKein direktes Extension Dictionary per DXF 360 gefunden."
    )

    (progn

      (setq dictEntity
        (cdr dictRef)
      )

      (princ
        (strcat
          "\nDictionary ENAME: "
          (vl-princ-to-string dictEntity)
        )
      )

      (setq dictData
        (entget
          dictEntity
          '("*")
        )
      )

      (if dictData

        (foreach eintrag
          dictData

          (princ
            (strcat
              "\n"
              (vl-princ-to-string
                eintrag
              )
            )
          )
        )

        (princ
          "\nDictionary konnte nicht gelesen werden."
        )
      )
    )
  )

  T
)


;; ============================================================
;; HANDLE-TREFFER IN ENTITY-DATEN SUCHEN
;;
;; Für den ersten Test kennen wir das Handle:
;;
;; 1DD6
;;
;; Du kannst beim Aufruf ein beliebiges Handle eingeben.
;; ============================================================

(defun FPVPORTINFO-HANDLE-SUCHEN
  (
    entity
    suchHandle
    /
    daten
    datenText
  )

  (if
    (and
      suchHandle
      (/= suchHandle "")
    )

    (progn

      (FPSCALEINFO-LINIE)

      (princ
        (strcat
          "\nSUCHE NACH SKALIERBEREICH-HANDLE "
          suchHandle
        )
      )

      (FPSCALEINFO-LINIE)

      (setq daten
        (entget
          entity
          '("*")
        )
      )

      (setq datenText
        (strcase
          (vl-princ-to-string
            daten
          )
        )
      )

      (if
        (vl-string-search
          (strcase suchHandle)
          datenText
        )

        (princ
          "\nTREFFER: Handle wurde in den Viewport-Daten gefunden."
        )

        (princ
          "\nKein direkter Handle-Treffer in den Viewport-Daten."
        )
      )
    )
  )

  T
)


;; ============================================================
;; DXF-REFERENZEN AUSGEBEN
;;
;; Besonders interessant:
;;
;; 330 Owner
;; 331...
;; 340...
;; 341...
;; 360 Dictionary
;; ============================================================

(defun FPVPORTINFO-REFERENZEN-AUSGEBEN
  (
    entity
    /
    daten
    eintrag
    code
  )

  (FPSCALEINFO-LINIE)

  (princ
    "\nDXF-OBJEKTREFERENZEN"
  )

  (FPSCALEINFO-LINIE)

  (setq daten
    (entget
      entity
      '("*")
    )
  )

  (foreach eintrag
    daten

    (setq code
      (car eintrag)
    )

    (if
      (or
        (= code 330)
        (= code 331)
        (= code 332)
        (= code 333)
        (= code 334)
        (= code 335)
        (= code 340)
        (= code 341)
        (= code 342)
        (= code 343)
        (= code 344)
        (= code 345)
        (= code 346)
        (= code 347)
        (= code 348)
        (= code 349)
        (= code 350)
        (= code 351)
        (= code 352)
        (= code 353)
        (= code 354)
        (= code 355)
        (= code 356)
        (= code 357)
        (= code 358)
        (= code 359)
        (= code 360)
      )

      (princ
        (strcat
          "\n"
          (vl-princ-to-string
            eintrag
          )
        )
      )
    )
  )

  T
)


;; ============================================================
;; HAUPTBEFEHL FPVPORTINFO
;; ============================================================

(defun c:FPVPORTINFO
  (
    /
    *error*
    auswahl
    entity
    objekt
    suchHandle
  )

  (vl-load-com)

  ;; Fehlerbehandlung

  (defun *error*
    (
      meldung
    )

    (if
      (and
        meldung
        (/= meldung "Function cancelled")
        (/= meldung "quit / exit abort")
        (/= meldung "console break")
      )

      (princ
        (strcat
          "\nFehler in FPVPORTINFO: "
          meldung
        )
      )
    )

    (princ)
  )

  ;; Kopf

  (princ "\n")
  (princ "\n============================================================")
  (princ "\n                    FPVPORTINFO")
  (princ "\n============================================================")

  (princ
    "\nMechanical-Viewport im Papierbereich auswaehlen."
  )

  ;; Optional nach dem bekannten Scale-Area-Handle suchen.

  (setq suchHandle
    (getstring
      T
      "\nHandle des Skalierbereichs fuer Vergleich <1DD6>: "
    )
  )

  (if
    (= suchHandle "")

    (setq suchHandle
      "1DD6"
    )
  )

  ;; Viewport wählen.

  (setq auswahl
    (entsel
      "\nViewport-Rahmen waehlen: "
    )
  )

  (if
    (not auswahl)

    (princ
      "\nKeine Auswahl."
    )

    (progn

      (setq entity
        (car auswahl)
      )

      (setq objekt
        (vlax-ename->vla-object
          entity
        )
      )

      ;; Warnung, falls kein Viewport gewählt wurde.

      (if
        (/=
          (vla-get-ObjectName objekt)
          "AcDbViewport"
        )

        (progn

          (princ "\n")
          (princ
            "\nWARNUNG: Das ausgewaehlte Objekt ist kein AcDbViewport."
          )

          (princ
            "\nDie Diagnose wird trotzdem ausgefuehrt."
          )
        )
      )

      ;; Diagnose

      (FPVPORTINFO-GRUNDINFO
        entity
        objekt
      )

      (FPVPORTINFO-PROPERTIES-AUSGEBEN
        objekt
      )

      (FPVPORTINFO-DXF-AUSGEBEN
        entity
      )

      (FPVPORTINFO-XDATA-AUSGEBEN
        objekt
      )

      (FPVPORTINFO-REFERENZEN-AUSGEBEN
        entity
      )

      (FPVPORTINFO-EXTDICT-AUSGEBEN
        entity
      )

      (FPVPORTINFO-OWNER-AUSGEBEN
        entity
      )

      (FPVPORTINFO-HANDLE-SUCHEN
        entity
        suchHandle
      )

      (FPVPORTINFO-LINIE)

      (princ
        "\nFPVPORTINFO abgeschlossen."
      )

      (FPVPORTINFO-LINIE)
    )
  )

  (princ)
)


;; ============================================================
;; LADEMELDUNG
;; ============================================================

(princ
  "\nFPVPORTINFO wurde geladen."
)

(princ)