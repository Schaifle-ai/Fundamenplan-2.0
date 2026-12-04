(vl-load-com)

;; ============================================================
;; FPVIEWSET + FPVIEW + FPVIEWNEXT + FPVIEWABBRUCH
;;
;; HORIZONTALE VERSION FUER AUTOCAD MECHANICAL 2025
;;
;; Layout1:
;;   Manuelle Gesamtansicht.
;;   Wird von FPVIEW niemals verändert.
;;
;; Layout2 und folgende:
;;   Automatische Detailansichten im Maßstab 1:20.
;;
;; MECHANICAL-WORKFLOW:
;;
;; 1. Ein gültiger, manuell erzeugter 1:20-Skalierbereich
;;    wird einmal als Vorlage ausgewählt.
;;
;; 2. FPVIEW berechnet die horizontalen Teilbereiche.
;;
;; 3. Für jeden Teilbereich wird die Mechanical-Vorlage
;;    kopiert und geometrisch angepasst.
;;
;; 4. GENIUS_GENSCREG_15 wird auf den neuen Bereich gesetzt.
;;
;; 5. Das jeweilige Ziel-Layout wird aktiviert.
;;
;; 6. AMVPORTAUTO wird über SendCommand gestartet.
;;
;; 7. Der gespeicherte FPVIEWSET-Mittelpunkt wird automatisch
;;    als Zielposition übergeben.
;;
;; 8. FPVIEWNEXT wird nach AMVPORTAUTO automatisch aufgerufen.
;;
;; 9. Der neue Viewport wird gesucht, kontrolliert und gesperrt.
;;
;; SCHNITTSCHUTZ:
;;
;; Geschützt werden:
;;
;; - Attributblöcke mit:
;;     POS
;;     BEZEICHNUNG
;;     STATIONSBEZEICHNUNG
;;
;; - Justiereinrichtungen mit:
;;     JUSTNR
;;     TYP
;;
;; - alle Objekte auf:
;;     TEMP_JUSTNR
;;
;; Alle übrigen Anlagenblöcke dürfen geschnitten werden.
;;
;; AKTUELLE GRENZE:
;;
;; Diese Version arbeitet ausschließlich horizontal.
;; Der gewählte Gesamtbereich muss in der Höhe auf eine
;; Detailseite bei 1:20 passen.
;; ============================================================


;; ============================================================
;; EINSTELLUNGEN
;; ============================================================

(setq *FPVIEW-MASSSTAB* 20.0)

;; Rand innerhalb der mit FPVIEWSET gespeicherten Fläche,
;; angegeben in Papiermillimetern.

(setq *FPVIEW-PAPIERRAND* 10.0)

;; Abstand einer Schnittkante zu einem Schutzobjekt,
;; angegeben in Papiermillimetern.

(setq *FPVIEW-SCHUTZRAND-PAPIER* 5.0)

;; Mechanical-XData-Anwendung

(setq *FPVIEW-SCALE-APP*
  "GENIUS_GENSCREG_15"
)

;; Werte entsprechend dem erfolgreich getesteten Skalierbereich.

(setq *FPVIEW-SCALE-PF* 20.0)
(setq *FPVIEW-SCALE-DF* 1.0)
(setq *FPVIEW-SCALE-FLAGS* 2)

;; FPVIEWSET-Speicherwerte

(setq *FPVIEW-ENV-X1* "FP_VIEW_X1")
(setq *FPVIEW-ENV-Y1* "FP_VIEW_Y1")
(setq *FPVIEW-ENV-X2* "FP_VIEW_X2")
(setq *FPVIEW-ENV-Y2* "FP_VIEW_Y2")


;; ============================================================
;; GLOBALE ABLAUFDATEN
;; ============================================================

(setq *FPVIEW-DOKUMENT* nil)
(setq *FPVIEW-VORLAGE* nil)
(setq *FPVIEW-BEREICHE* nil)
(setq *FPVIEW-LAYOUTS* nil)
(setq *FPVIEW-INDEX* 0)

(setq *FPVIEW-AKTUELLES-LAYOUT* nil)
(setq *FPVIEW-ALTE-VIEWPORT-HANDLES* nil)
(setq *FPVIEW-AKTUELLE-KOPIE* nil)

(setq *FPVIEW-LAEUFT* nil)


;; ============================================================
;; TRENNLINIE
;; ============================================================

(defun FPVIEW-LINIE ()

  (princ
    "\n------------------------------------------------------------"
  )
)


;; ============================================================
;; ZAHL ALS TEXT
;; ============================================================

(defun FPVIEW-REAL-TEXT
  (
    wert
  )

  (rtos
    wert
    2
    8
  )
)


;; ============================================================
;; TEXT ALS ZAHL
;; ============================================================

(defun FPVIEW-TEXT-REAL
  (
    text
  )

  (if
    (and
      text
      (/= text "")
    )

    (atof text)

    nil
  )
)


;; ============================================================
;; PUNKT FUER SENDBEFEHL FORMATIEREN
;; ============================================================

(defun FPVIEW-PUNKT-TEXT
  (
    punkt
  )

  (strcat
    (rtos
      (car punkt)
      2
      8
    )

    ","

    (rtos
      (cadr punkt)
      2
      8
    )
  )
)


;; ============================================================
;; MINIMALPUNKT
;; ============================================================

(defun FPVIEW-PUNKT-MIN
  (
    punkt1
    punkt2
  )

  (list
    (min
      (car punkt1)
      (car punkt2)
    )

    (min
      (cadr punkt1)
      (cadr punkt2)
    )

    0.0
  )
)


;; ============================================================
;; MAXIMALPUNKT
;; ============================================================

(defun FPVIEW-PUNKT-MAX
  (
    punkt1
    punkt2
  )

  (list
    (max
      (car punkt1)
      (car punkt2)
    )

    (max
      (cadr punkt1)
      (cadr punkt2)
    )

    0.0
  )
)


;; ============================================================
;; RECHTECKSCHNITT
;; ============================================================

(defun FPVIEW-RECHTECK-SCHNITT-P
  (
    min1
    max1
    min2
    max2
  )

  (and
    (<= (car min1)  (car max2))
    (>= (car max1)  (car min2))
    (<= (cadr min1) (cadr max2))
    (>= (cadr max1) (cadr min2))
  )
)


;; ============================================================
;; LAYOUTOBJEKT ABRUFEN
;; ============================================================

(defun FPVIEW-LAYOUT-OBJEKT
  (
    dokument
    layoutName
    /
    ergebnis
  )

  (setq ergebnis
    (vl-catch-all-apply
      'vla-Item
      (list
        (vla-get-Layouts dokument)
        layoutName
      )
    )
  )

  (if
    (vl-catch-all-error-p ergebnis)

    nil

    ergebnis
  )
)


;; ============================================================
;; LAYOUT VORHANDEN?
;; ============================================================

(defun FPVIEW-LAYOUT-VORHANDEN-P
  (
    dokument
    layoutName
  )

  (if
    (FPVIEW-LAYOUT-OBJEKT
      dokument
      layoutName
    )

    T

    nil
  )
)


;; ============================================================
;; LAYER VORHANDEN?
;; ============================================================

(defun FPVIEW-LAYER-VORHANDEN-P
  (
    dokument
    layerName
    /
    ergebnis
  )

  (setq ergebnis
    (vl-catch-all-apply
      'vla-Item
      (list
        (vla-get-Layers dokument)
        layerName
      )
    )
  )

  (not
    (vl-catch-all-error-p ergebnis)
  )
)


;; ============================================================
;; FPVIEWSET-FLAECHE LADEN
;; ============================================================

(defun FPVIEW-FLAECHE-LADEN
  (
    /
    x1
    y1
    x2
    y2
  )

  (setq x1
    (FPVIEW-TEXT-REAL
      (getenv *FPVIEW-ENV-X1*)
    )
  )

  (setq y1
    (FPVIEW-TEXT-REAL
      (getenv *FPVIEW-ENV-Y1*)
    )
  )

  (setq x2
    (FPVIEW-TEXT-REAL
      (getenv *FPVIEW-ENV-X2*)
    )
  )

  (setq y2
    (FPVIEW-TEXT-REAL
      (getenv *FPVIEW-ENV-Y2*)
    )
  )

  (if
    (and
      x1
      y1
      x2
      y2
      (> x2 x1)
      (> y2 y1)
    )

    (list
      (list x1 y1 0.0)
      (list x2 y2 0.0)
    )

    nil
  )
)


;; ============================================================
;; FPVIEWSET
;; ============================================================

(defun c:FPVIEWSET
  (
    /
    punkt1
    punkt2
    minPunkt
    maxPunkt
  )

  (vl-load-com)

  (princ "\n")
  (princ "\n==============================")
  (princ "\n          FPVIEWSET")
  (princ "\n==============================")

  (if
    (= (getvar "TILEMODE") 1)

    (princ
      "\nBitte zuerst ein fertiges Papierlayout aktivieren."
    )

    (progn

      (if
        (> (getvar "CVPORT") 1)

        (command "_.PSPACE")
      )

      (setq punkt1
        (getpoint
          "\nLinke untere Ecke der nutzbaren Viewportflaeche: "
        )
      )

      (if punkt1

        (setq punkt2
          (getcorner
            punkt1
            "\nRechte obere Ecke der nutzbaren Viewportflaeche: "
          )
        )
      )

      (if
        (and
          punkt1
          punkt2
        )

        (progn

          (setq minPunkt
            (FPVIEW-PUNKT-MIN
              punkt1
              punkt2
            )
          )

          (setq maxPunkt
            (FPVIEW-PUNKT-MAX
              punkt1
              punkt2
            )
          )

          (setenv
            *FPVIEW-ENV-X1*
            (FPVIEW-REAL-TEXT
              (car minPunkt)
            )
          )

          (setenv
            *FPVIEW-ENV-Y1*
            (FPVIEW-REAL-TEXT
              (cadr minPunkt)
            )
          )

          (setenv
            *FPVIEW-ENV-X2*
            (FPVIEW-REAL-TEXT
              (car maxPunkt)
            )
          )

          (setenv
            *FPVIEW-ENV-Y2*
            (FPVIEW-REAL-TEXT
              (cadr maxPunkt)
            )
          )

          (princ "\n")
          (princ "\nViewportflaeche wurde gespeichert.")

          (princ
            (strcat
              "\nBreite: "
              (rtos
                (-
                  (car maxPunkt)
                  (car minPunkt)
                )
                2
                2
              )
              " mm"
            )
          )

          (princ
            (strcat
              "\nHoehe: "
              (rtos
                (-
                  (cadr maxPunkt)
                  (cadr minPunkt)
                )
                2
                2
              )
              " mm"
            )
          )
        )

        (princ
          "\nFPVIEWSET wurde abgebrochen."
        )
      )
    )
  )

  (princ)
)


;; ============================================================
;; ATTRIBUT-TAG NORMALISIEREN
;; ============================================================

(defun FPVIEW-TAG-NORMALISIEREN
  (
    tag
    /
    position
    zeichen
    code
    ergebnis
  )

  (setq tag
    (strcase tag)
  )

  (setq position 1)
  (setq ergebnis "")

  (while
    (<= position (strlen tag))

    (setq zeichen
      (substr tag position 1)
    )

    (setq code
      (ascii zeichen)
    )

    (if
      (or
        (and
          (>= code 65)
          (<= code 90)
        )

        (and
          (>= code 48)
          (<= code 57)
        )
      )

      (setq ergebnis
        (strcat
          ergebnis
          zeichen
        )
      )
    )

    (setq position
      (1+ position)
    )
  )

  ergebnis
)


;; ============================================================
;; BLOCK HAT ATTRIBUT-TAG?
;; ============================================================

(defun FPVIEW-BLOCK-HAT-TAG-P
  (
    blockObjekt
    suchTag
    /
    attribut
    gefunden
    suchNormal
    tagNormal
  )

  (setq gefunden nil)

  (setq suchNormal
    (FPVIEW-TAG-NORMALISIEREN
      suchTag
    )
  )

  (if
    (= :vlax-true
       (vla-get-HasAttributes blockObjekt)
    )

    (foreach attribut
      (vlax-invoke
        blockObjekt
        'GetAttributes
      )

      (setq tagNormal
        (FPVIEW-TAG-NORMALISIEREN
          (vla-get-TagString attribut)
        )
      )

      (if
        (= tagNormal suchNormal)

        (setq gefunden T)
      )
    )
  )

  gefunden
)


;; ============================================================
;; BOHRPUNKT ERKENNEN
;; ============================================================

(defun FPVIEW-BOHRPUNKT-P
  (
    blockObjekt
  )

  (or
    (FPVIEW-BLOCK-HAT-TAG-P
      blockObjekt
      "POS"
    )

    (FPVIEW-BLOCK-HAT-TAG-P
      blockObjekt
      "BEZEICHNUNG"
    )

    (FPVIEW-BLOCK-HAT-TAG-P
      blockObjekt
      "STATIONSBEZEICHNUNG"
    )
  )
)


;; ============================================================
;; JUSTIEREINRICHTUNG ERKENNEN
;; ============================================================

(defun FPVIEW-JUSTIERUNG-P
  (
    blockObjekt
  )

  (or
    (FPVIEW-BLOCK-HAT-TAG-P
      blockObjekt
      "JUSTNR"
    )

    (FPVIEW-BLOCK-HAT-TAG-P
      blockObjekt
      "TYP"
    )
  )
)


;; ============================================================
;; TEMP_JUSTNR ERKENNEN
;; ============================================================

(defun FPVIEW-TEMP-JUSTNR-P
  (
    objekt
    /
    ergebnis
  )

  (setq ergebnis
    (vl-catch-all-apply
      'vla-get-Layer
      (list objekt)
    )
  )

  (if
    (vl-catch-all-error-p ergebnis)

    nil

    (=
      (strcase ergebnis)
      "TEMP_JUSTNR"
    )
  )
)


;; ============================================================
;; SCHUTZOBJEKT?
;; ============================================================

(defun FPVIEW-SCHUTZOBJEKT-P
  (
    objekt
    /
    objektName
  )

  (setq objektName
    (vla-get-ObjectName objekt)
  )

  (cond

    ((FPVIEW-TEMP-JUSTNR-P objekt)
     T
    )

    ((=
       objektName
       "AcDbBlockReference"
     )

     (or
       (FPVIEW-BOHRPUNKT-P objekt)
       (FPVIEW-JUSTIERUNG-P objekt)
     )
    )

    (T
     nil
    )
  )
)


;; ============================================================
;; OBJEKT-EXTENTS
;; ============================================================

(defun FPVIEW-OBJEKT-EXTENTS
  (
    objekt
    /
    minVariante
    maxVariante
    ergebnis
  )

  (setq ergebnis
    (vl-catch-all-apply
      'vla-GetBoundingBox
      (list
        objekt
        'minVariante
        'maxVariante
      )
    )
  )

  (if
    (vl-catch-all-error-p ergebnis)

    nil

    (list
      (vlax-safearray->list minVariante)
      (vlax-safearray->list maxVariante)
    )
  )
)


;; ============================================================
;; SCHUTZEXTENTS SAMMELN
;; ============================================================

(defun FPVIEW-SCHUTZEXTENTS-SAMMELN
  (
    dokument
    gesamtMin
    gesamtMax
    /
    modellbereich
    objekt
    extents
    objektTyp
    liste
    bohrAnzahl
    justAnzahl
    tempAnzahl
  )

  (setq modellbereich
    (vla-get-ModelSpace dokument)
  )

  (setq liste nil)
  (setq bohrAnzahl 0)
  (setq justAnzahl 0)
  (setq tempAnzahl 0)

  (vlax-for objekt
    modellbereich

    (if
      (FPVIEW-SCHUTZOBJEKT-P objekt)

      (progn

        (setq extents
          (FPVIEW-OBJEKT-EXTENTS objekt)
        )

        (if
          (and
            extents

            (FPVIEW-RECHTECK-SCHNITT-P
              (car extents)
              (cadr extents)
              gesamtMin
              gesamtMax
            )
          )

          (progn

            (cond

              ((FPVIEW-TEMP-JUSTNR-P objekt)

               (setq objektTyp "TEMP")

               (setq tempAnzahl
                 (1+ tempAnzahl)
               )
              )

              ((FPVIEW-BOHRPUNKT-P objekt)

               (setq objektTyp "BOHR")

               (setq bohrAnzahl
                 (1+ bohrAnzahl)
               )
              )

              ((FPVIEW-JUSTIERUNG-P objekt)

               (setq objektTyp "JUST")

               (setq justAnzahl
                 (1+ justAnzahl)
               )
              )

              (T
               (setq objektTyp "UNBEKANNT")
              )
            )

            (setq liste
              (cons
                (list
                  objektTyp
                  (car extents)
                  (cadr extents)
                )

                liste
              )
            )
          )
        )
      )
    )
  )

  (princ "\n")
  (princ "\n------------------------------")
  (princ "\nErkannte Schutzobjekte:")

  (princ
    (strcat
      "\nBohrpunkte: "
      (itoa bohrAnzahl)
    )
  )

  (princ
    (strcat
      "\nJustiereinrichtungen: "
      (itoa justAnzahl)
    )
  )

  (princ
    (strcat
      "\nTEMP_JUSTNR-Objekte: "
      (itoa tempAnzahl)
    )
  )

  (princ "\n------------------------------")

  (reverse liste)
)


;; ============================================================
;; BEREICH UM SCHUTZOBJEKTE ERWEITERN
;; ============================================================

(defun FPVIEW-BEREICH-ERWEITERN
  (
    gesamtMin
    gesamtMax
    schutzListe
    /
    eintrag
    extMin
    extMax
    neuMin
    neuMax
  )

  (setq neuMin gesamtMin)
  (setq neuMax gesamtMax)

  (foreach eintrag
    schutzListe

    (setq extMin
      (cadr eintrag)
    )

    (setq extMax
      (caddr eintrag)
    )

    (setq neuMin
      (list
        (min
          (car neuMin)
          (car extMin)
        )

        (min
          (cadr neuMin)
          (cadr extMin)
        )

        0.0
      )
    )

    (setq neuMax
      (list
        (max
          (car neuMax)
          (car extMax)
        )

        (max
          (cadr neuMax)
          (cadr extMax)
        )

        0.0
      )
    )
  )

  (list
    neuMin
    neuMax
  )
)


;; ============================================================
;; SCHNITTKANTE SICHER MACHEN
;; ============================================================

(defun FPVIEW-SCHNITT-SICHER-MACHEN
  (
    startX
    originalEndeX
    bereichYMin
    bereichYMax
    schutzListe
    schutzRandModell
    /
    eintrag
    extMin
    extMax
    schnittX
    neuerSchnitt
    geaendert
  )

  (setq schnittX originalEndeX)
  (setq geaendert T)

  (while geaendert

    (setq geaendert nil)

    (foreach eintrag
      schutzListe

      (setq extMin
        (cadr eintrag)
      )

      (setq extMax
        (caddr eintrag)
      )

      (if
        (and
          (> schnittX (car extMin))
          (< schnittX (car extMax))
          (<= (cadr extMin) bereichYMax)
          (>= (cadr extMax) bereichYMin)
        )

        (progn

          (setq neuerSchnitt
            (-
              (car extMin)
              schutzRandModell
            )
          )

          (if
            (>
              neuerSchnitt
              (+
                startX
                schutzRandModell
              )
            )

            (progn

              (setq schnittX neuerSchnitt)
              (setq geaendert T)
            )
          )
        )
      )
    )
  )

  schnittX
)


;; ============================================================
;; XDATA-GRUPPE FINDEN
;; ============================================================

(defun FPVIEW-XDATA-GRUPPE
  (
    entity
    appName
    /
    daten
    eintrag
    gruppe
    gefunden
  )

  (setq daten
    (entget
      entity
      '("*")
    )
  )

  (setq gefunden nil)

  (foreach eintrag
    daten

    (if
      (= (car eintrag) -3)

      (foreach gruppe
        (cdr eintrag)

        (if
          (and
            (listp gruppe)

            (=
              (strcase (car gruppe))
              (strcase appName)
            )
          )

          (setq gefunden gruppe)
        )
      )
    )
  )

  gefunden
)


;; ============================================================
;; GUELTIGER MECHANICAL-SKALIERBEREICH?
;; ============================================================

(defun FPVIEW-SKALIERBEREICH-P
  (
    entity
    /
    daten
    typ
    layerName
    xdata
  )

  (setq daten
    (entget entity)
  )

  (setq typ
    (cdr
      (assoc 0 daten)
    )
  )

  (setq layerName
    (cdr
      (assoc 8 daten)
    )
  )

  (setq xdata
    (FPVIEW-XDATA-GRUPPE
      entity
      *FPVIEW-SCALE-APP*
    )
  )

  (and
    (= typ "LWPOLYLINE")

    layerName

    (=
      (strcase layerName)
      "AM_VIEWS"
    )

    xdata
  )
)


;; ============================================================
;; 3D-SAFEARRAY
;; ============================================================

(defun FPVIEW-3D-SAFEARRAY
  (
    punkt
    /
    punktArray
  )

  (setq punktArray
    (vlax-make-safearray
      vlax-vbDouble
      '(0 . 2)
    )
  )

  (vlax-safearray-fill
    punktArray

    (list
      (car punkt)
      (cadr punkt)
      0.0
    )
  )

  punktArray
)


;; ============================================================
;; 3D-VARIANT
;; ============================================================

(defun FPVIEW-3D-VARIANT
  (
    punkt
  )

  (vlax-make-variant
    (FPVIEW-3D-SAFEARRAY punkt)
    (+ vlax-vbArray vlax-vbDouble)
  )
)


;; ============================================================
;; POLYLINE AUF NEUEN BEREICH SETZEN
;; ============================================================

(defun FPVIEW-POLYLINE-AKTUALISIEREN
  (
    objekt
    minPunkt
    maxPunkt
    /
    koordinaten
    ergebnis
  )

  (setq koordinaten
    (vlax-make-safearray
      vlax-vbDouble
      '(0 . 7)
    )
  )

  (vlax-safearray-fill
    koordinaten

    (list
      (car minPunkt)
      (cadr maxPunkt)

      (car maxPunkt)
      (cadr maxPunkt)

      (car maxPunkt)
      (cadr minPunkt)

      (car minPunkt)
      (cadr minPunkt)
    )
  )

  (setq ergebnis
    (vl-catch-all-apply
      'vla-put-Coordinates
      (list
        objekt
        koordinaten
      )
    )
  )

  (if
    (vl-catch-all-error-p ergebnis)

    nil

    (progn

      (vla-put-Closed
        objekt
        :vlax-true
      )

      (vla-put-Layer
        objekt
        "AM_VIEWS"
      )

      (vla-Update objekt)

      T
    )
  )
)


;; ============================================================
;; GENIUS_GENSCREG_15 SETZEN
;; ============================================================

(defun FPVIEW-GENSCREG-SETZEN
  (
    objekt
    minPunkt
    maxPunkt
    /
    typArray
    wertArray
    ergebnis
  )

  (regapp
    *FPVIEW-SCALE-APP*
  )

  (setq typArray
    (vlax-make-safearray
      vlax-vbInteger
      '(0 . 5)
    )
  )

  (vlax-safearray-fill
    typArray
    '(1001 1040 1040 1011 1011 1070)
  )

  (setq wertArray
    (vlax-make-safearray
      vlax-vbVariant
      '(0 . 5)
    )
  )

  (vlax-safearray-fill
    wertArray

    (list

      (vlax-make-variant
        *FPVIEW-SCALE-APP*
        vlax-vbString
      )

      (vlax-make-variant
        *FPVIEW-SCALE-PF*
        vlax-vbDouble
      )

      (vlax-make-variant
        *FPVIEW-SCALE-DF*
        vlax-vbDouble
      )

      (FPVIEW-3D-VARIANT
        minPunkt
      )

      (FPVIEW-3D-VARIANT
        maxPunkt
      )

      (vlax-make-variant
        *FPVIEW-SCALE-FLAGS*
        vlax-vbInteger
      )
    )
  )

  (setq ergebnis
    (vl-catch-all-apply
      'vla-SetXData
      (list
        objekt
        typArray
        wertArray
      )
    )
  )

  (not
    (vl-catch-all-error-p ergebnis)
  )
)


;; ============================================================
;; SKALIERBEREICH AUS VORLAGE ERZEUGEN
;; ============================================================

(defun FPVIEW-SKALIERBEREICH-ERZEUGEN
  (
    vorlage
    minPunkt
    maxPunkt
    /
    kopie
    geometrieOK
    xdataOK
  )

  (setq kopie
    (vl-catch-all-apply
      'vla-Copy
      (list vorlage)
    )
  )

  (if
    (vl-catch-all-error-p kopie)

    nil

    (progn

      (setq geometrieOK
        (FPVIEW-POLYLINE-AKTUALISIEREN
          kopie
          minPunkt
          maxPunkt
        )
      )

      (setq xdataOK
        (FPVIEW-GENSCREG-SETZEN
          kopie
          minPunkt
          maxPunkt
        )
      )

      (if
        (and
          geometrieOK
          xdataOK
        )

        kopie

        (progn

          (vl-catch-all-apply
            'vla-Delete
            (list kopie)
          )

          nil
        )
      )
    )
  )
)


;; ============================================================
;; VIEWPORT-HANDLES EINES LAYOUTS
;; ============================================================

(defun FPVIEW-VIEWPORT-HANDLES
  (
    dokument
    layoutName
    /
    layoutObjekt
    blockObjekt
    objekt
    liste
  )

  (setq liste nil)

  (setq layoutObjekt
    (FPVIEW-LAYOUT-OBJEKT
      dokument
      layoutName
    )
  )

  (if layoutObjekt

    (progn

      (setq blockObjekt
        (vla-get-Block layoutObjekt)
      )

      (vlax-for objekt
        blockObjekt

        (if
          (=
            (vla-get-ObjectName objekt)
            "AcDbViewport"
          )

          (setq liste
            (cons
              (vla-get-Handle objekt)
              liste
            )
          )
        )
      )
    )
  )

  liste
)


;; ============================================================
;; NEUEN VIEWPORT FINDEN
;; ============================================================

(defun FPVIEW-NEUEN-VIEWPORT-FINDEN
  (
    dokument
    layoutName
    alteHandles
    /
    layoutObjekt
    blockObjekt
    objekt
    handle
    gefunden
  )

  (setq gefunden nil)

  (setq layoutObjekt
    (FPVIEW-LAYOUT-OBJEKT
      dokument
      layoutName
    )
  )

  (if layoutObjekt

    (progn

      (setq blockObjekt
        (vla-get-Block layoutObjekt)
      )

      (vlax-for objekt
        blockObjekt

        (if
          (and
            (not gefunden)

            (=
              (vla-get-ObjectName objekt)
              "AcDbViewport"
            )
          )

          (progn

            (setq handle
              (vla-get-Handle objekt)
            )

            (if
              (not
                (member
                  handle
                  alteHandles
                )
              )

              (setq gefunden objekt)
            )
          )
        )
      )
    )
  )

  gefunden
)


;; ============================================================
;; VIEWPORT ABSCHLIESSEN
;; ============================================================

(defun FPVIEW-VIEWPORT-ABSCHLIESSEN
  (
    viewportObjekt
  )

  (if viewportObjekt

    (progn

      (if
        (FPVIEW-LAYER-VORHANDEN-P
          *FPVIEW-DOKUMENT*
          "AM_VIEWS"
        )

        (vl-catch-all-apply
          'vla-put-Layer
          (list
            viewportObjekt
            "AM_VIEWS"
          )
        )
      )

      (vl-catch-all-apply
        'vla-put-DisplayLocked
        (list
          viewportObjekt
          :vlax-true
        )
      )

      (vla-Update viewportObjekt)

      T
    )

    nil
  )
)


;; ============================================================
;; FPVIEW-ABLAUF ZURUECKSETZEN
;; ============================================================

(defun FPVIEW-RESET ()

  (setq *FPVIEW-DOKUMENT* nil)
  (setq *FPVIEW-VORLAGE* nil)
  (setq *FPVIEW-BEREICHE* nil)
  (setq *FPVIEW-LAYOUTS* nil)
  (setq *FPVIEW-INDEX* 0)

  (setq *FPVIEW-AKTUELLES-LAYOUT* nil)
  (setq *FPVIEW-ALTE-VIEWPORT-HANDLES* nil)
  (setq *FPVIEW-AKTUELLE-KOPIE* nil)

  (setq *FPVIEW-LAEUFT* nil)

  T
)


;; ============================================================
;; NAECHSTEN BEREICH STARTEN
;; ============================================================

(defun FPVIEW-NAECHSTEN-STARTEN
  (
    /
    bereich
    minPunkt
    maxPunkt
    layoutName
    flaeche
    papierMin
    papierMax
    mittelpunkt
    befehlText
    kopie
  )

  (if
    (not *FPVIEW-LAEUFT*)

    nil

    (if
      (>=
        *FPVIEW-INDEX*
        (length *FPVIEW-BEREICHE*)
      )

      (progn

        (FPVIEW-LINIE)

        (princ
          "\nFPVIEW HORIZONTAL ERFOLGREICH ABGESCHLOSSEN"
        )

        (FPVIEW-LINIE)

        (princ
          (strcat
            "\nErzeugte Detailansichten: "
            (itoa
              (length *FPVIEW-BEREICHE*)
            )
          )
        )

        (FPVIEW-RESET)

        T
      )

      (progn

        (setq bereich
          (nth
            *FPVIEW-INDEX*
            *FPVIEW-BEREICHE*
          )
        )

        (setq layoutName
          (nth
            *FPVIEW-INDEX*
            *FPVIEW-LAYOUTS*
          )
        )

        (setq minPunkt
          (car bereich)
        )

        (setq maxPunkt
          (cadr bereich)
        )

        (setq kopie
          (FPVIEW-SKALIERBEREICH-ERZEUGEN
            *FPVIEW-VORLAGE*
            minPunkt
            maxPunkt
          )
        )

        (if
          (not kopie)

          (progn

            (princ
              (strcat
                "\nSkalierbereich fuer "
                layoutName
                " konnte nicht erzeugt werden."
              )
            )

            (FPVIEW-RESET)

            nil
          )

          (progn

            (setq *FPVIEW-AKTUELLE-KOPIE*
              kopie
            )

            (setq *FPVIEW-AKTUELLES-LAYOUT*
              layoutName
            )

            (setvar "TILEMODE" 0)

            (if
              (> (getvar "CVPORT") 1)

              (command "_.PSPACE")
            )

            (setvar
              "CTAB"
              layoutName
            )

            (vla-Regen
              *FPVIEW-DOKUMENT*
              1
            )

            (setq *FPVIEW-ALTE-VIEWPORT-HANDLES*
              (FPVIEW-VIEWPORT-HANDLES
                *FPVIEW-DOKUMENT*
                layoutName
              )
            )

            (setq flaeche
              (FPVIEW-FLAECHE-LADEN)
            )

            (setq papierMin
              (car flaeche)
            )

            (setq papierMax
              (cadr flaeche)
            )

            (setq mittelpunkt
              (list
                (/
                  (+
                    (car papierMin)
                    (car papierMax)
                  )
                  2.0
                )

                (/
                  (+
                    (cadr papierMin)
                    (cadr papierMax)
                  )
                  2.0
                )

                0.0
              )
            )

            (princ "\n")
            (princ "\n==============================")

            (princ
              (strcat
                "\nFPVIEW "
                (itoa
                  (1+ *FPVIEW-INDEX*)
                )
                " / "
                (itoa
                  (length *FPVIEW-BEREICHE*)
                )
              )
            )

            (princ "\n==============================")

            (princ
              (strcat
                "\nZiel-Layout: "
                layoutName
              )
            )

            (princ
              "\nMechanical-Skalierbereich wurde erzeugt."
            )

            (princ
              "\nAMVPORTAUTO wird gestartet."
            )

            ;; Nächsten Index für den Callback vorbereiten.

            (setq *FPVIEW-INDEX*
              (1+ *FPVIEW-INDEX*)
            )

            ;; AMVPORTAUTO + Zielpunkt + FPVIEWNEXT
            ;;
            ;; FPVIEWNEXT wird erst ausgeführt, nachdem
            ;; AMVPORTAUTO den Viewport erzeugt hat.

            (setq befehlText
              (strcat
                "AMVPORTAUTO "
                (FPVIEW-PUNKT-TEXT mittelpunkt)
                " FPVIEWNEXT "
              )
            )

            (vla-SendCommand
              *FPVIEW-DOKUMENT*
              befehlText
            )

            T
          )
        )
      )
    )
  )
)


;; ============================================================
;; FPVIEWNEXT
;;
;; Wird vom SendCommand-String nach AMVPORTAUTO aufgerufen.
;; ============================================================

(defun c:FPVIEWNEXT
  (
    /
    neuerViewport
  )

  (vl-load-com)

  (if
    (not *FPVIEW-LAEUFT*)

    (princ
      "\nKein laufender FPVIEW-Ablauf."
    )

    (progn

      (vla-Regen
        *FPVIEW-DOKUMENT*
        1
      )

      (setq neuerViewport
        (FPVIEW-NEUEN-VIEWPORT-FINDEN
          *FPVIEW-DOKUMENT*
          *FPVIEW-AKTUELLES-LAYOUT*
          *FPVIEW-ALTE-VIEWPORT-HANDLES*
        )
      )

      (if
        neuerViewport

        (progn

          (FPVIEW-VIEWPORT-ABSCHLIESSEN
            neuerViewport
          )

          (princ
            (strcat
              "\n"
              *FPVIEW-AKTUELLES-LAYOUT*
              ": Viewport erzeugt und gesperrt."
            )
          )

          (FPVIEW-NAECHSTEN-STARTEN)
        )

        (progn

          (princ
            (strcat
              "\nAuf "
              *FPVIEW-AKTUELLES-LAYOUT*
              " wurde kein neuer Viewport erkannt."
            )
          )

          (princ
            "\nFPVIEW wurde angehalten."
          )

          (setq *FPVIEW-LAEUFT* nil)
        )
      )
    )
  )

  (princ)
)


;; ============================================================
;; LETZTE DETAILSEITE ABFRAGEN
;; ============================================================

(defun FPVIEW-LETZTE-DETAILSEITE
  (
    dokument
    /
    maximal
    auswahl
  )

  (setq maximal 0)

  (while
    (FPVIEW-LAYOUT-VORHANDEN-P
      dokument
      (strcat
        "Layout"
        (itoa
          (1+ maximal)
        )
      )
    )

    (setq maximal
      (1+ maximal)
    )
  )

  (if
    (< maximal 2)

    nil

    (progn

      (setq auswahl nil)

      (while
        (not
          (and
            (numberp auswahl)
            (>= auswahl 2)
            (<= auswahl maximal)
          )
        )

        (setq auswahl
          (getint
            (strcat
              "\nLetzte automatische Detailseite [2-"
              (itoa maximal)
              "]: "
            )
          )
        )

        (if
          (and
            auswahl

            (or
              (< auswahl 2)
              (> auswahl maximal)
            )
          )

          (princ
            (strcat
              "\nBitte eine Zahl zwischen 2 und "
              (itoa maximal)
              " eingeben."
            )
          )
        )
      )

      auswahl
    )
  )
)


;; ============================================================
;; HAUPTBEFEHL FPVIEW
;; ============================================================

(defun c:FPVIEW
  (
    /
    *error*
    alterCmdEcho

    acadObjekt
    dokument

    flaeche
    papierMin
    papierMax
    effektPapierBreite
    effektPapierHoehe

    modellBreiteJeSeite
    modellHoeheJeSeite
    modellRand
    schutzRandModell

    vorlagenAuswahl
    vorlagenEntity
    vorlagenObjekt

    letzteDetailseite
    vorhandeneDetailseiten

    punkt1
    punkt2
    originalMin
    originalMax

    schutzListe
    erweitert
    gesamtMin
    gesamtMax

    bereichBreite
    bereichHoehe

    aktuelleX
    endeX
    seitenListe

    benoetigteSeiten
    fehlendeSeiten

    layoutListe
    nummer
  )

  (vl-load-com)

  (setq alterCmdEcho
    (getvar "CMDECHO")
  )

  (defun *error*
    (
      meldung
    )

    (if
      (numberp alterCmdEcho)

      (setvar
        "CMDECHO"
        alterCmdEcho
      )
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
          "\nFehler in FPVIEW: "
          meldung
        )
      )
    )

    (FPVIEW-RESET)

    (princ)
  )

  (setvar "CMDECHO" 0)

  (FPVIEW-RESET)

  (setq acadObjekt
    (vlax-get-acad-object)
  )

  (setq dokument
    (vla-get-ActiveDocument
      acadObjekt
    )
  )

  (princ "\n")
  (princ "\n============================================================")
  (princ "\n                      FPVIEW")
  (princ "\n============================================================")

  (princ "\nLayout1 bleibt manuell.")
  (princ "\nDetailseiten beginnen mit Layout2.")
  (princ "\nMassstab: 1:20")
  (princ "\nAufteilung: horizontal")
  (princ "\nMechanical-Workflow: Skalierbereich + AMVPORTAUTO")

  ;; ----------------------------------------------------------
  ;; FPVIEWSET-Flaeche pruefen
  ;; ----------------------------------------------------------

  (setq flaeche
    (FPVIEW-FLAECHE-LADEN)
  )

  (if
    (not flaeche)

    (progn

      (princ
        "\nKeine gueltige FPVIEWSET-Flaeche gespeichert."
      )

      (princ
        "\nBitte zuerst FPVIEWSET ausfuehren."
      )
    )

    (progn

      (setq papierMin
        (car flaeche)
      )

      (setq papierMax
        (cadr flaeche)
      )

      (setq effektPapierBreite
        (-
          (-
            (car papierMax)
            (car papierMin)
          )

          (*
            2.0
            *FPVIEW-PAPIERRAND*
          )
        )
      )

      (setq effektPapierHoehe
        (-
          (-
            (cadr papierMax)
            (cadr papierMin)
          )

          (*
            2.0
            *FPVIEW-PAPIERRAND*
          )
        )
      )

      (setq modellBreiteJeSeite
        (*
          effektPapierBreite
          *FPVIEW-MASSSTAB*
        )
      )

      (setq modellHoeheJeSeite
        (*
          effektPapierHoehe
          *FPVIEW-MASSSTAB*
        )
      )

      (setq modellRand
        (*
          *FPVIEW-PAPIERRAND*
          *FPVIEW-MASSSTAB*
        )
      )

      (setq schutzRandModell
        (*
          *FPVIEW-SCHUTZRAND-PAPIER*
          *FPVIEW-MASSSTAB*
        )
      )

      ;; ------------------------------------------------------
      ;; Mechanical-Vorlage waehlen
      ;; ------------------------------------------------------

      (setvar "TILEMODE" 1)

      (setq vorlagenAuswahl
        (entsel
          "\nGueltigen 1:20-Mechanical-Skalierbereich als Vorlage waehlen: "
        )
      )

      (if
        (not vorlagenAuswahl)

        (princ
          "\nKeine Vorlage ausgewaehlt."
        )

        (progn

          (setq vorlagenEntity
            (car vorlagenAuswahl)
          )

          (if
            (not
              (FPVIEW-SKALIERBEREICH-P
                vorlagenEntity
              )
            )

            (princ
              "\nDas Objekt ist kein erkannter Mechanical-Skalierbereich."
            )

            (progn

              (setq vorlagenObjekt
                (vlax-ename->vla-object
                  vorlagenEntity
                )
              )

              ;; ------------------------------------------------
              ;; Letzte Detailseite
              ;; ------------------------------------------------

              (setq letzteDetailseite
                (FPVIEW-LETZTE-DETAILSEITE
                  dokument
                )
              )

              (if
                (not letzteDetailseite)

                (princ
                  "\nKeine Detailseiten ab Layout2 vorhanden."
                )

                (progn

                  (setq vorhandeneDetailseiten
                    (-
                      letzteDetailseite
                      1
                    )
                  )

                  ;; --------------------------------------------
                  ;; Gesamtbereich waehlen
                  ;; --------------------------------------------

                  (setq punkt1
                    (getpoint
                      "\nErste Ecke des gesamten Anlagenbereichs: "
                    )
                  )

                  (if punkt1

                    (setq punkt2
                      (getcorner
                        punkt1
                        "\nEntgegengesetzte Ecke des gesamten Anlagenbereichs: "
                      )
                    )
                  )

                  (if
                    (not
                      (and
                        punkt1
                        punkt2
                      )
                    )

                    (princ
                      "\nFPVIEW wurde abgebrochen."
                    )

                    (progn

                      (setq originalMin
                        (FPVIEW-PUNKT-MIN
                          punkt1
                          punkt2
                        )
                      )

                      (setq originalMax
                        (FPVIEW-PUNKT-MAX
                          punkt1
                          punkt2
                        )
                      )

                      ;; ----------------------------------------
                      ;; Schutzobjekte
                      ;; ----------------------------------------

                      (setq schutzListe
                        (FPVIEW-SCHUTZEXTENTS-SAMMELN
                          dokument
                          originalMin
                          originalMax
                        )
                      )

                      (setq erweitert
                        (FPVIEW-BEREICH-ERWEITERN
                          originalMin
                          originalMax
                          schutzListe
                        )
                      )

                      (setq gesamtMin
                        (car erweitert)
                      )

                      (setq gesamtMax
                        (cadr erweitert)
                      )

                      ;; Rand um den Gesamtbereich

                      (setq gesamtMin
                        (list
                          (-
                            (car gesamtMin)
                            modellRand
                          )

                          (-
                            (cadr gesamtMin)
                            modellRand
                          )

                          0.0
                        )
                      )

                      (setq gesamtMax
                        (list
                          (+
                            (car gesamtMax)
                            modellRand
                          )

                          (+
                            (cadr gesamtMax)
                            modellRand
                          )

                          0.0
                        )
                      )

                      (setq bereichBreite
                        (-
                          (car gesamtMax)
                          (car gesamtMin)
                        )
                      )

                      (setq bereichHoehe
                        (-
                          (cadr gesamtMax)
                          (cadr gesamtMin)
                        )
                      )

                      ;; ----------------------------------------
                      ;; Diagnose
                      ;; ----------------------------------------

                      (FPVIEW-LINIE)

                      (princ
                        (strcat
                          "\nGesamtbreite: "
                          (rtos bereichBreite 2 0)
                          " mm"
                        )
                      )

                      (princ
                        (strcat
                          "\nGesamthoehe: "
                          (rtos bereichHoehe 2 0)
                          " mm"
                        )
                      )

                      (princ
                        (strcat
                          "\nModellbreite je Seite: "
                          (rtos modellBreiteJeSeite 2 0)
                          " mm"
                        )
                      )

                      (princ
                        (strcat
                          "\nModellhoehe je Seite: "
                          (rtos modellHoeheJeSeite 2 0)
                          " mm"
                        )
                      )

                      (FPVIEW-LINIE)

                      ;; ----------------------------------------
                      ;; Hoehenkontrolle
                      ;; ----------------------------------------

                      (if
                        (> bereichHoehe modellHoeheJeSeite)

                        (progn

                          (princ
                            "\nDer gewaehlte Bereich ist fuer die"
                          )

                          (princ
                            "\nhorizontale 1:20-Aufteilung zu hoch."
                          )

                          (princ
                            "\nEs wurden keine Ansichten erzeugt."
                          )
                        )

                        ;; ======================================
                        ;; Horizontale Aufteilung
                        ;; ======================================

                        (progn

                          (setq aktuelleX
                            (car gesamtMin)
                          )

                          (setq seitenListe nil)

                          (while
                            (< aktuelleX
                               (car gesamtMax)
                            )

                            (setq endeX
                              (min
                                (+
                                  aktuelleX
                                  modellBreiteJeSeite
                                )

                                (car gesamtMax)
                              )
                            )

                            (if
                              (< endeX
                                 (car gesamtMax)
                              )

                              (setq endeX
                                (FPVIEW-SCHNITT-SICHER-MACHEN
                                  aktuelleX
                                  endeX
                                  (cadr gesamtMin)
                                  (cadr gesamtMax)
                                  schutzListe
                                  schutzRandModell
                                )
                              )
                            )

                            (if
                              (<= endeX aktuelleX)

                              (setq endeX
                                (min
                                  (+
                                    aktuelleX
                                    modellBreiteJeSeite
                                  )

                                  (car gesamtMax)
                                )
                              )
                            )

                            (setq seitenListe
                              (append
                                seitenListe

                                (list
                                  (list
                                    (list
                                      aktuelleX
                                      (cadr gesamtMin)
                                      0.0
                                    )

                                    (list
                                      endeX
                                      (cadr gesamtMax)
                                      0.0
                                    )
                                  )
                                )
                              )
                            )

                            (setq aktuelleX endeX)
                          )

                          (setq benoetigteSeiten
                            (length seitenListe)
                          )

                          (setq fehlendeSeiten
                            (max
                              0
                              (-
                                benoetigteSeiten
                                vorhandeneDetailseiten
                              )
                            )
                          )

                          ;; ------------------------------------
                          ;; Seitenprüfung
                          ;; ------------------------------------

                          (FPVIEW-LINIE)

                          (princ
                            (strcat
                              "\nBenoetigte Detailseiten: "
                              (itoa benoetigteSeiten)
                            )
                          )

                          (princ
                            (strcat
                              "\nFreigegebene Detailseiten: "
                              (itoa vorhandeneDetailseiten)
                            )
                          )

                          (if
                            (> fehlendeSeiten 0)

                            (progn

                              (princ
                                (strcat
                                  "\nFehlende Detailseiten: "
                                  (itoa fehlendeSeiten)
                                )
                              )

                              (princ
                                (strcat
                                  "\nBitte "
                                  (itoa fehlendeSeiten)
                                  " weitere Layout"
                                  (if
                                    (= fehlendeSeiten 1)
                                    ""
                                    "s"
                                  )
                                  " mit FPLAYOUTCOPY erstellen."
                                )
                              )

                              (princ
                                "\nEs wurden keine Ansichten erzeugt."
                              )
                            )

                            ;; ==================================
                            ;; Ablauf vorbereiten
                            ;; ==================================

                            (progn

                              (setq layoutListe nil)
                              (setq nummer 2)

                              (repeat benoetigteSeiten

                                (setq layoutListe
                                  (append
                                    layoutListe

                                    (list
                                      (strcat
                                        "Layout"
                                        (itoa nummer)
                                      )
                                    )
                                  )
                                )

                                (setq nummer
                                  (1+ nummer)
                                )
                              )

                              (setq *FPVIEW-DOKUMENT*
                                dokument
                              )

                              (setq *FPVIEW-VORLAGE*
                                vorlagenObjekt
                              )

                              (setq *FPVIEW-BEREICHE*
                                seitenListe
                              )

                              (setq *FPVIEW-LAYOUTS*
                                layoutListe
                              )

                              (setq *FPVIEW-INDEX* 0)
                              (setq *FPVIEW-LAEUFT* T)

                              (princ "\n")
                              (princ
                                "\nFPVIEW wird jetzt automatisch ausgefuehrt."
                              )

                              (princ
                                "\nBitte waehrend des Ablaufs keine Eingaben machen."
                              )

                              (FPVIEW-NAECHSTEN-STARTEN)
                            )
                          )
                        )
                      )
                    )
                  )
                )
              )
            )
          )
        )
      )
    )
  )

  (setvar
    "CMDECHO"
    alterCmdEcho
  )

  (princ)
)


;; ============================================================
;; FPVIEWABBRUCH
;; ============================================================

(defun c:FPVIEWABBRUCH ()

  (if
    *FPVIEW-AKTUELLE-KOPIE*

    (vl-catch-all-apply
      'vla-Delete
      (list
        *FPVIEW-AKTUELLE-KOPIE*
      )
    )
  )

  (FPVIEW-RESET)

  (princ
    "\nFPVIEW wurde abgebrochen und zurueckgesetzt."
  )

  (princ)
)


;; ============================================================
;; LADEMELDUNG
;; ============================================================

(princ
  "\nFPVIEWSET, FPVIEW, FPVIEWNEXT und FPVIEWABBRUCH wurden geladen."
)

(princ)