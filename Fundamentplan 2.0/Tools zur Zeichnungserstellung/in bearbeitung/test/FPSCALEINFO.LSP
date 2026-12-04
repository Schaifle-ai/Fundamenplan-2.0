(vl-load-com)

;; ============================================================
;; FPSCALEINFO
;;
;; Diagnosewerkzeug fuer AutoCAD Mechanical Skalierbereiche.
;;
;; Zweck:
;; Einen manuell mit AMSCAREA erzeugten Skalierbereich
;; untersuchen, um herauszufinden, wo Mechanical Informationen
;; wie:
;;
;; - Massstab 1:20
;; - Textskalierung 20.0
;; - Layout2
;; - Viewport-Zuordnung
;;
;; intern speichert.
;;
;; FPSCALEINFO veraendert NICHTS an der Zeichnung.
;;
;; Anwendung:
;;
;; 1. Mit AMSCAREA einen Skalierbereich manuell erzeugen.
;; 2. Zum Beispiel:
;;      Massstab 1:20
;;      Textskalierung 20
;;      Ansichtsfenster erzeugen in Layout2
;; 3. FPSCALEINFO starten.
;; 4. Rahmen / Skalierbereich anklicken.
;; 5. Gesamte Befehlszeilenausgabe kopieren.
;;
;; Fuer einen A/B-Test:
;;
;; Bereich A:
;;   1:20 / Layout2
;;
;; Bereich B:
;;   1:50 / Layout3
;;
;; Beide mit FPSCALEINFO untersuchen.
;; ============================================================


;; ============================================================
;; TRENNLINIE
;; ============================================================

(defun FPSCALEINFO-LINIE ()

  (princ
    "\n------------------------------------------------------------"
  )
)


;; ============================================================
;; WERT SICHER IN TEXT UMWANDELN
;; ============================================================

(defun FPSCALEINFO-WERT-TEXT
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
;; DXF-DATEN AUSGEBEN
;; ============================================================

(defun FPSCALEINFO-DXF-AUSGEBEN
  (
    entity
    /
    daten
    eintrag
  )

  (FPSCALEINFO-LINIE)

  (princ
    "\nDXF-DATEN: ENTGET"
  )

  (FPSCALEINFO-LINIE)

  ;; "*" fordert alle registrierten XData-Bereiche mit an.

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
;; VLA-EIGENSCHAFT SICHER AUSLESEN
;; ============================================================

(defun FPSCALEINFO-PROPERTY
  (
    objekt
    eigenschaft
    /
    ergebnis
  )

  (if
    (vlax-property-available-p
      objekt
      eigenschaft
    )

    (progn

      (setq ergebnis
        (vl-catch-all-apply
          'vlax-get-property
          (list
            objekt
            eigenschaft
          )
        )
      )

      (if
        (vl-catch-all-error-p ergebnis)

        nil

        ergebnis
      )
    )

    nil
  )
)


;; ============================================================
;; AUSGEWAEHLTE ACTIVE-X-EIGENSCHAFTEN AUSGEBEN
;;
;; Wir fragen bewusst viele typische Eigenschaften ab.
;; Nicht verfuegbare Eigenschaften werden übersprungen.
;; ============================================================

(defun FPSCALEINFO-PROPERTIES-AUSGEBEN
  (
    objekt
    /
    eigenschaften
    eigenschaft
    wert
  )

  (FPSCALEINFO-LINIE)

  (princ
    "\nACTIVE-X-EIGENSCHAFTEN"
  )

  (FPSCALEINFO-LINIE)

  (setq eigenschaften

    '(
      "ObjectName"
      "EntityName"
      "Name"
      "EffectiveName"

      "Handle"
      "ObjectID"
      "OwnerID"

      "Layer"
      "Linetype"
      "LinetypeScale"
      "Lineweight"
      "Color"
      "TrueColor"

      "Visible"

      "ScaleFactor"
      "XScaleFactor"
      "YScaleFactor"
      "ZScaleFactor"

      "CustomScale"
      "StandardScale"

      "TextString"
      "TextHeight"
      "Height"
      "Width"

      "InsertionPoint"
      "Position"
      "Center"

      "Rotation"

      "HasAttributes"
      "IsDynamicBlock"

      "Application"
      "Database"
      "Document"

      "Hyperlinks"

      "Area"
      "Length"

      "Closed"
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
              (FPSCALEINFO-WERT-TEXT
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
;; OBJECTNAME / HANDLE / LAYER KOMPAKT
;; ============================================================

(defun FPSCALEINFO-GRUNDINFO
  (
    entity
    objekt
    /
    dxf
    typ
    handle
    layer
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

  (FPSCALEINFO-LINIE)

  (princ
    "\nGRUNDINFORMATIONEN"
  )

  (FPSCALEINFO-LINIE)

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

  T
)


;; ============================================================
;; BLOCKINFORMATIONEN
;; ============================================================

(defun FPSCALEINFO-BLOCKINFO
  (
    objekt
    /
    name
    effectiveName
    attribut
  )

  (if
    (=
      (vla-get-ObjectName objekt)
      "AcDbBlockReference"
    )

    (progn

      (FPSCALEINFO-LINIE)

      (princ
        "\nBLOCKINFORMATIONEN"
      )

      (FPSCALEINFO-LINIE)

      (setq name
        (vl-catch-all-apply
          'vla-get-Name
          (list objekt)
        )
      )

      (if
        (not
          (vl-catch-all-error-p name)
        )

        (princ
          (strcat
            "\nBlockname: "
            name
          )
        )
      )

      (if
        (vlax-property-available-p
          objekt
          'EffectiveName
        )

        (progn

          (setq effectiveName
            (vl-catch-all-apply
              'vla-get-EffectiveName
              (list objekt)
            )
          )

          (if
            (not
              (vl-catch-all-error-p effectiveName)
            )

            (princ
              (strcat
                "\nEffectiveName: "
                effectiveName
              )
            )
          )
        )
      )

      ;; Attribute

      (if
        (= :vlax-true
           (vla-get-HasAttributes objekt)
        )

        (progn

          (princ
            "\nAttribute:"
          )

          (foreach attribut
            (vlax-invoke
              objekt
              'GetAttributes
            )

            (princ
              (strcat
                "\n  TAG="
                (vla-get-TagString attribut)
                " | WERT="
                (vla-get-TextString attribut)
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
;; BOUNDINGBOX
;; ============================================================

(defun FPSCALEINFO-BOUNDINGBOX
  (
    objekt
    /
    minVar
    maxVar
    ergebnis
    minP
    maxP
  )

  (FPSCALEINFO-LINIE)

  (princ
    "\nBOUNDING BOX"
  )

  (FPSCALEINFO-LINIE)

  (setq ergebnis
    (vl-catch-all-apply
      'vla-GetBoundingBox
      (list
        objekt
        'minVar
        'maxVar
      )
    )
  )

  (if
    (vl-catch-all-error-p ergebnis)

    (princ
      "\nBoundingBox nicht verfügbar."
    )

    (progn

      (setq minP
        (vlax-safearray->list
          minVar
        )
      )

      (setq maxP
        (vlax-safearray->list
          maxVar
        )
      )

      (princ
        (strcat
          "\nMIN = "
          (vl-princ-to-string minP)
        )
      )

      (princ
        (strcat
          "\nMAX = "
          (vl-princ-to-string maxP)
        )
      )
    )
  )

  T
)


;; ============================================================
;; XDATA FUER BEKANNTE / REGISTRIERTE APPLIKATIONEN
;;
;; entget mit "*" wird bereits oben ausgegeben.
;; Hier versuchen wir zusätzlich die registrierten Apps aus
;; der APPID-Tabelle einzeln per GetXData auszulesen.
;; ============================================================

(defun FPSCALEINFO-XDATA-AUSGEBEN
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
  )

  (FPSCALEINFO-LINIE)

  (princ
    "\nXDATA NACH REGISTRIERTER APPLIKATION"
  )

  (FPSCALEINFO-LINIE)

  (setq app
    (tblnext
      "APPID"
      T
    )
  )

  (if
    (not app)

    (princ
      "\nKeine registrierten APPIDs gefunden."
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
                        (FPSCALEINFO-WERT-TEXT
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

  T
)


;; ============================================================
;; EXTENSION DICTIONARY
;;
;; Gibt Dictionary-Objekt und seine direkten Einträge aus,
;; soweit diese mit normalem AutoLISP zugänglich sind.
;; ============================================================

(defun FPSCALEINFO-EXTDICT-AUSGEBEN
  (
    entity
    /
    daten
    eintrag
    dictHandle
    dictEntity
    dictData
    dictEintrag
  )

  (FPSCALEINFO-LINIE)

  (princ
    "\nEXTENSION DICTIONARY"
  )

  (FPSCALEINFO-LINIE)

  (setq daten
    (entget entity)
  )

  ;; Extension Dictionaries sind in der Entity-Liste häufig
  ;; über 360 referenziert.

  (setq eintrag
    (assoc
      360
      daten
    )
  )

  (if
    (not eintrag)

    (princ
      "\nKein direktes Extension Dictionary per DXF 360 gefunden."
    )

    (progn

      (setq dictEntity
        (cdr eintrag)
      )

      (princ
        (strcat
          "\nDictionary ENAME: "
          (vl-princ-to-string dictEntity)
        )
      )

      (if
        dictEntity

        (progn

          (setq dictData
            (entget
              dictEntity
              '("*")
            )
          )

          (if dictData

            (foreach dictEintrag
              dictData

              (princ
                (strcat
                  "\n"
                  (vl-princ-to-string
                    dictEintrag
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
    )
  )

  T
)


;; ============================================================
;; OWNER-OBJEKT UNTERSUCHEN
;;
;; Bei proprietären Mechanical-Objekten kann relevante
;; Information auch über Besitzerbeziehungen erreichbar sein.
;; ============================================================

(defun FPSCALEINFO-OWNER-AUSGEBEN
  (
    entity
    /
    daten
    owner
    ownerData
    eintrag
  )

  (FPSCALEINFO-LINIE)

  (princ
    "\nOWNER"
  )

  (FPSCALEINFO-LINIE)

  (setq daten
    (entget
      entity
    )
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
;; NACH VERDAECHTIGEN WERTEN SUCHEN
;;
;; Hilft beim schnellen A/B-Vergleich.
;;
;; Gesucht werden insbesondere:
;;
;; Layout
;; 20
;; 50
;; SCALE
;; VIEW
;; VPORT
;; ============================================================

(defun FPSCALEINFO-HINWEISE
  (
    entity
    /
    daten
    text
  )

  (FPSCALEINFO-LINIE)

  (princ
    "\nHINWEISE FUER DEN A/B-VERGLEICH"
  )

  (FPSCALEINFO-LINIE)

  (setq daten
    (entget
      entity
      '("*")
    )
  )

  (setq text
    (strcase
      (vl-princ-to-string
        daten
      )
    )
  )

  (if
    (vl-string-search
      "LAYOUT"
      text
    )

    (princ
      "\nHinweis: 'LAYOUT' wurde in den Entity-Daten gefunden."
    )
  )

  (if
    (vl-string-search
      "SCALE"
      text
    )

    (princ
      "\nHinweis: 'SCALE' wurde in den Entity-Daten gefunden."
    )
  )

  (if
    (vl-string-search
      "VPORT"
      text
    )

    (princ
      "\nHinweis: 'VPORT' wurde in den Entity-Daten gefunden."
    )
  )

  (if
    (vl-string-search
      "VIEW"
      text
    )

    (princ
      "\nHinweis: 'VIEW' wurde in den Entity-Daten gefunden."
    )
  )

  (princ
    "\nVergleiche am besten zwei Skalierbereiche:"
  )

  (princ
    "\nA = 1:20 / Layout2"
  )

  (princ
    "\nB = 1:50 / Layout3"
  )

  T
)


;; ============================================================
;; HAUPTBEFEHL FPSCALEINFO
;; ============================================================

(defun c:FPSCALEINFO
  (
    /
    *error*
    auswahl
    entity
    objekt
  )

  (vl-load-com)

  ;; ----------------------------------------------------------
  ;; Fehlerbehandlung
  ;; ----------------------------------------------------------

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
          "\nFehler in FPSCALEINFO: "
          meldung
        )
      )
    )

    (princ)
  )

  ;; ----------------------------------------------------------
  ;; Kopf
  ;; ----------------------------------------------------------

  (princ "\n")
  (princ "\n============================================================")
  (princ "\n                    FPSCALEINFO")
  (princ "\n============================================================")

  (princ
    "\nManuell erzeugten AMSCAREA-Skalierbereich auswaehlen."
  )

  ;; ----------------------------------------------------------
  ;; Objekt auswählen
  ;; ----------------------------------------------------------

  (setq auswahl
    (entsel
      "\nSkalierbereich / Rahmen waehlen: "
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

      ;; ------------------------------------------------------
      ;; Diagnosebereiche
      ;; ------------------------------------------------------

      (FPSCALEINFO-GRUNDINFO
        entity
        objekt
      )

      (FPSCALEINFO-BOUNDINGBOX
        objekt
      )

      (FPSCALEINFO-BLOCKINFO
        objekt
      )

      (FPSCALEINFO-PROPERTIES-AUSGEBEN
        objekt
      )

      (FPSCALEINFO-DXF-AUSGEBEN
        entity
      )

      (FPSCALEINFO-XDATA-AUSGEBEN
        objekt
      )

      (FPSCALEINFO-EXTDICT-AUSGEBEN
        entity
      )

      (FPSCALEINFO-OWNER-AUSGEBEN
        entity
      )

      (FPSCALEINFO-HINWEISE
        entity
      )

      ;; ------------------------------------------------------
      ;; Ende
      ;; ------------------------------------------------------

      (FPSCALEINFO-LINIE)

      (princ
        "\nFPSCALEINFO abgeschlossen."
      )

      (FPSCALEINFO-LINIE)

      (princ "\n")
    )
  )

  (princ)
)


;; ============================================================
;; LADEMELDUNG
;; ============================================================

(princ
  "\nFPSCALEINFO wurde geladen."
)

(princ)