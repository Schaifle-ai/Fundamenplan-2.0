(vl-load-com)

;; ============================================================
;; FPLAYOUTSET + FPLAYOUT
;;
;; MASTER:
;;   Mit FPLAYOUTSET gespeicherte DWG
;;
;; MASTERLAYOUT:
;;   Layout1 aus der Master-DWG
;;
;; SLAVE:
;;   Immer die aktuell aktive DWG
;;
;; FUNKTION:
;;
;; - vorhandene leere Layouts zuerst befuellen
;; - danach Layout1, Layout2, Layout3 ... fortlaufend
;; - Layoutnamen immer OHNE Leerzeichen
;; - GROB_SCALE individuell je Seite
;; - GROB_SHEET_NO erst bei Beenden
;; - GROB_SHEET_MAX erst bei Beenden
;; - Viewports werden nicht kopiert
;; - nur freigegebene Standardobjekte werden kopiert
;;
;; FPLAYOUT schreibt nach dem Kopieren nur:
;;
;;   GROB_SCALE
;;   GROB_SHEET_NO
;;   GROB_SHEET_MAX
;;
;; Andere Schriftkopfattribute werden von der
;; nachgelagerten FPLAYOUT-Logik nicht veraendert.
;;
;; WICHTIG:
;; Keine Variable darf "acad" heissen.
;; ACAD ist in AutoLISP ein geschuetztes Symbol.
;; ============================================================


;; ============================================================
;; KONSTANTEN
;; ============================================================

(setq *FPLAYOUT-ENV-PFAD* "FP_LAYOUT_MASTER_DWG")
(setq *FPLAYOUT-MASTERLAYOUT* "Layout1")


;; ============================================================
;; NUR ZAHLEN?
;; ============================================================

(defun FPLAYOUT-NURZAHLEN-P
  (
    text
    /
    position
    zeichen
    gueltig
  )

  (setq position 1)
  (setq gueltig T)

  (if
    (= text "")
    (setq gueltig nil)
  )

  (while
    (and
      gueltig
      (<= position (strlen text))
    )

    (setq zeichen
      (substr text position 1)
    )

    (if
      (not
        (member
          zeichen
          '(
            "0" "1" "2" "3" "4"
            "5" "6" "7" "8" "9"
          )
        )
      )

      (setq gueltig nil)
    )

    (setq position
      (1+ position)
    )
  )

  gueltig
)


;; ============================================================
;; PFAD NORMALISIEREN
;; ============================================================

(defun FPLAYOUT-PFAD-NORMALISIEREN
  (
    pfad
  )

  (if pfad

    (strcase
      (vl-string-translate
        "/"
        "\\"
        pfad
      )
    )

    ""
  )
)


;; ============================================================
;; VOLLSTAENDIGER DOKUMENTPFAD
;; ============================================================

(defun FPLAYOUT-DOKUMENTPFAD
  (
    dokument
    /
    pfad
    name
  )

  (setq pfad
    (vla-get-Path dokument)
  )

  (setq name
    (vla-get-Name dokument)
  )

  (if
    (= pfad "")

    name

    (strcat
      pfad
      "\\"
      name
    )
  )
)


;; ============================================================
;; LAYOUTOBJEKT ABRUFEN
;; ============================================================

(defun FPLAYOUT-LAYOUT-OBJEKT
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

(defun FPLAYOUT-LAYOUT-VORHANDEN-P
  (
    dokument
    layoutName
  )

  (if
    (FPLAYOUT-LAYOUT-OBJEKT
      dokument
      layoutName
    )

    T

    nil
  )
)


;; ============================================================
;; LAYOUTNUMMER
;;
;; Layout1  -> 1
;; Layout17 -> 17
;; ============================================================

(defun FPLAYOUT-LAYOUTNUMMER
  (
    layoutName
    /
    nummerText
  )

  (if
    (and
      (> (strlen layoutName) 6)

      (=
        (strcase
          (substr layoutName 1 6)
        )
        "LAYOUT"
      )
    )

    (progn

      (setq nummerText
        (substr layoutName 7)
      )

      (if
        (FPLAYOUT-NURZAHLEN-P
          nummerText
        )

        (atoi nummerText)

        nil
      )
    )

    nil
  )
)


;; ============================================================
;; LAYOUT LEER?
;;
;; Viewports werden beim Leertest ignoriert.
;; ============================================================

(defun FPLAYOUT-LAYOUT-LEER-P
  (
    dokument
    layoutName
    /
    layoutObjekt
    blockObjekt
    objekt
    leer
  )

  (setq layoutObjekt
    (FPLAYOUT-LAYOUT-OBJEKT
      dokument
      layoutName
    )
  )

  (if
    (not layoutObjekt)

    nil

    (progn

      (setq blockObjekt
        (vla-get-Block
          layoutObjekt
        )
      )

      (setq leer T)

      (vlax-for objekt
        blockObjekt

        (if
          (/=
            (vla-get-ObjectName objekt)
            "AcDbViewport"
          )

          (setq leer nil)
        )
      )

      leer
    )
  )
)


;; ============================================================
;; HOECHSTE LAYOUTNUMMER
;; ============================================================

(defun FPLAYOUT-HOECHSTE-NUMMER
  (
    dokument
    /
    layout
    nummer
    maximal
  )

  (setq maximal 0)

  (vlax-for layout
    (vla-get-Layouts dokument)

    (setq nummer
      (FPLAYOUT-LAYOUTNUMMER
        (vla-get-Name layout)
      )
    )

    (if
      (and
        nummer
        (> nummer maximal)
      )

      (setq maximal nummer)
    )
  )

  maximal
)


;; ============================================================
;; HOECHSTE BEFUELLTE LAYOUTNUMMER
;; ============================================================

(defun FPLAYOUT-HOECHSTE-BEFUELLTE-NUMMER
  (
    dokument
    /
    layout
    layoutName
    nummer
    maximal
  )

  (setq maximal 0)

  (vlax-for layout
    (vla-get-Layouts dokument)

    (setq layoutName
      (vla-get-Name layout)
    )

    (setq nummer
      (FPLAYOUT-LAYOUTNUMMER
        layoutName
      )
    )

    (if
      (and
        nummer

        (not
          (FPLAYOUT-LAYOUT-LEER-P
            dokument
            layoutName
          )
        )

        (> nummer maximal)
      )

      (setq maximal nummer)
    )
  )

  maximal
)


;; ============================================================
;; ERSTES LEERES LAYOUT FINDEN
;;
;; Reihenfolge:
;; Layout1
;; Layout2
;; Layout3
;; ...
;; ============================================================

(defun FPLAYOUT-ERSTES-LEERES-LAYOUT
  (
    dokument
    /
    nummer
    maximal
    layoutName
    gefunden
  )

  (setq nummer 1)

  (setq maximal
    (FPLAYOUT-HOECHSTE-NUMMER
      dokument
    )
  )

  (setq gefunden nil)

  (while
    (and
      (<= nummer maximal)
      (not gefunden)
    )

    (setq layoutName
      (strcat
        "Layout"
        (itoa nummer)
      )
    )

    (if
      (and
        (FPLAYOUT-LAYOUT-VORHANDEN-P
          dokument
          layoutName
        )

        (FPLAYOUT-LAYOUT-LEER-P
          dokument
          layoutName
        )
      )

      (setq gefunden
        layoutName
      )
    )

    (setq nummer
      (1+ nummer)
    )
  )

  gefunden
)


;; ============================================================
;; NAECHSTEN FREIEN LAYOUTNAMEN BESTIMMEN
;; ============================================================

(defun FPLAYOUT-NAECHSTER-NAME
  (
    dokument
    /
    nummer
    layoutName
  )

  (setq nummer
    (1+
      (FPLAYOUT-HOECHSTE-NUMMER
        dokument
      )
    )
  )

  (if
    (< nummer 1)

    (setq nummer 1)
  )

  (setq layoutName
    (strcat
      "Layout"
      (itoa nummer)
    )
  )

  (while
    (FPLAYOUT-LAYOUT-VORHANDEN-P
      dokument
      layoutName
    )

    (setq nummer
      (1+ nummer)
    )

    (setq layoutName
      (strcat
        "Layout"
        (itoa nummer)
      )
    )
  )

  layoutName
)


;; ============================================================
;; EINZELNE COM-EIGENSCHAFT KOPIEREN
;; ============================================================

(defun FPLAYOUT-EIGENSCHAFT-KOPIEREN
  (
    quelle
    ziel
    eigenschaft
    /
    wert
  )

  (if
    (and
      (vlax-property-available-p
        quelle
        eigenschaft
      )

      (vlax-property-available-p
        ziel
        eigenschaft
        T
      )
    )

    (progn

      (setq wert
        (vl-catch-all-apply
          'vlax-get-property
          (list
            quelle
            eigenschaft
          )
        )
      )

      (if
        (not
          (vl-catch-all-error-p wert)
        )

        (vl-catch-all-apply
          'vlax-put-property
          (list
            ziel
            eigenschaft
            wert
          )
        )
      )
    )
  )

  T
)


;; ============================================================
;; PLOT- UND SEITENEINSTELLUNGEN KOPIEREN
;; ============================================================

(defun FPLAYOUT-PLOT-EINSTELLUNGEN-KOPIEREN
  (
    quelle
    ziel
    /
    eigenschaft
  )

  ;; Komplette PlotConfiguration

  (vl-catch-all-apply
    'vla-CopyFrom
    (list
      ziel
      quelle
    )
  )

  ;; Wichtige Einzelwerte zusätzlich absichern

  (foreach eigenschaft

    '(
      "ConfigName"
      "CanonicalMediaName"
      "PlotRotation"
      "PlotType"
      "UseStandardScale"
      "StandardScale"
      "CustomScale"
      "CenterPlot"
      "PlotWithLineweights"
      "PlotWithPlotStyles"
      "ScaleLineweights"
      "ShowPlotStyles"
      "StyleSheet"
      "PlotHidden"
      "PlotViewportBorders"
    )

    (FPLAYOUT-EIGENSCHAFT-KOPIEREN
      quelle
      ziel
      eigenschaft
    )
  )

  T
)


;; ============================================================
;; SICHERER OBJEKTFILTER
;;
;; Nur explizit erlaubte Standardobjekte werden kopiert.
;;
;; Nicht kopiert werden:
;;
;; - Viewports
;; - Proxyobjekte
;; - unbekannte Mechanical-Spezialobjekte
;; ============================================================

(defun FPLAYOUT-OBJEKT-KOPIEREN-P
  (
    objekt
    /
    objektName
  )

  (setq objektName
    (vla-get-ObjectName objekt)
  )

  (if
    (member
      objektName

      '(
        "AcDbBlockReference"

        "AcDbLine"
        "AcDbPolyline"
        "AcDb2dPolyline"
        "AcDb3dPolyline"

        "AcDbArc"
        "AcDbCircle"
        "AcDbEllipse"

        "AcDbText"
        "AcDbMText"

        "AcDbHatch"
        "AcDbSolid"
        "AcDbTrace"

        "AcDbPoint"

        "AcDbRotatedDimension"
        "AcDbAlignedDimension"
        "AcDbRadialDimension"
        "AcDbDiametricDimension"
        "AcDbArcDimension"
        "AcDbOrdinateDimension"

        "AcDbTable"
        "AcDbMLeader"
        "AcDbLeader"
      )
    )

    T

    nil
  )
)


;; ============================================================
;; MASTEROBJEKTE INS ZIELLAYOUT KOPIEREN
;; ============================================================

(defun FPLAYOUT-OBJEKTE-KOPIEREN
  (
    quellDokument
    quellLayout
    zielLayout
    /
    quellBlock
    zielBlock
    objekt
    objektListe
    objektArray
    ergebnis
    kopiert
    ignoriert
  )

  (setq quellBlock
    (vla-get-Block
      quellLayout
    )
  )

  (setq zielBlock
    (vla-get-Block
      zielLayout
    )
  )

  (setq objektListe nil)
  (setq kopiert 0)
  (setq ignoriert 0)

  ;; ----------------------------------------------------------
  ;; Nur erlaubte Objekte sammeln
  ;; ----------------------------------------------------------

  (vlax-for objekt
    quellBlock

    (if
      (FPLAYOUT-OBJEKT-KOPIEREN-P
        objekt
      )

      (progn

        (setq objektListe
          (cons
            objekt
            objektListe
          )
        )

        (setq kopiert
          (1+ kopiert)
        )
      )

      (setq ignoriert
        (1+ ignoriert)
      )
    )
  )

  (setq objektListe
    (reverse
      objektListe
    )
  )

  ;; ----------------------------------------------------------
  ;; Keine Objekte vorhanden
  ;; ----------------------------------------------------------

  (if
    (not objektListe)

    (progn

      (princ
        "\nIm Masterlayout wurden keine freigegebenen Objekte gefunden."
      )

      nil
    )

    ;; --------------------------------------------------------
    ;; Objekte kopieren
    ;; --------------------------------------------------------

    (progn

      (setq objektArray
        (vlax-make-safearray
          vlax-vbObject

          (cons
            0
            (1-
              (length objektListe)
            )
          )
        )
      )

      (vlax-safearray-fill
        objektArray
        objektListe
      )

      (setq ergebnis
        (vl-catch-all-apply
          'vla-CopyObjects
          (list
            quellDokument
            objektArray
            zielBlock
          )
        )
      )

      (if
        (vl-catch-all-error-p
          ergebnis
        )

        (progn

          (princ
            (strcat
              "\nFehler beim Kopieren der Layoutobjekte: "
              (vl-catch-all-error-message
                ergebnis
              )
            )
          )

          nil
        )

        (progn

          (princ
            (strcat
              "\nFreigegebene Objekte kopiert: "
              (itoa kopiert)
            )
          )

          (princ
            (strcat
              "\nNicht freigegebene Objekte ignoriert: "
              (itoa ignoriert)
            )
          )

          T
        )
      )
    )
  )
)


;; ============================================================
;; NEUES LAYOUT ERSTELLEN
;; ============================================================

(defun FPLAYOUT-NEUES-LAYOUT-ERSTELLEN
  (
    dokument
    layoutName
    /
    ergebnis
  )

  (setq ergebnis
    (vl-catch-all-apply
      'vla-Add
      (list
        (vla-get-Layouts
          dokument
        )
        layoutName
      )
    )
  )

  (if
    (vl-catch-all-error-p
      ergebnis
    )

    (progn

      (princ
        (strcat
          "\nFehler beim Erstellen von "
          layoutName
          ": "
          (vl-catch-all-error-message
            ergebnis
          )
        )
      )

      nil
    )

    ergebnis
  )
)


;; ============================================================
;; ZIELLAYOUT BESTIMMEN
;;
;; Prioritaet:
;;
;; 1. Vorhandenes leeres Layout
;; 2. Sonst neues Layout
;; ============================================================

(defun FPLAYOUT-ZIELLAYOUT-BESTIMMEN
  (
    dokument
    /
    leeresLayout
    layoutName
    layoutObjekt
  )

  (setq leeresLayout
    (FPLAYOUT-ERSTES-LEERES-LAYOUT
      dokument
    )
  )

  (if
    leeresLayout

    ;; Vorhandenes leeres Layout

    (list

      (FPLAYOUT-LAYOUT-OBJEKT
        dokument
        leeresLayout
      )

      leeresLayout

      T
    )

    ;; Neues Layout

    (progn

      (setq layoutName
        (FPLAYOUT-NAECHSTER-NAME
          dokument
        )
      )

      (setq layoutObjekt
        (FPLAYOUT-NEUES-LAYOUT-ERSTELLEN
          dokument
          layoutName
        )
      )

      (list
        layoutObjekt
        layoutName
        nil
      )
    )
  )
)


;; ============================================================
;; ATTRIBUT EINER BLOCKREFERENZ SETZEN
;; ============================================================

(defun FPLAYOUT-BLOCKATTRIBUT-SETZEN
  (
    blockObjekt
    tag
    wert
    /
    attribut
    gefunden
  )

  (setq gefunden nil)

  (if
    (= :vlax-true
       (vla-get-HasAttributes
         blockObjekt
       )
    )

    (foreach attribut
      (vlax-invoke
        blockObjekt
        'GetAttributes
      )

      (if
        (=
          (strcase
            (vla-get-TagString
              attribut
            )
          )

          (strcase
            tag
          )
        )

        (progn

          (vla-put-TextString
            attribut
            wert
          )

          (vla-Update
            attribut
          )

          (setq gefunden T)
        )
      )
    )
  )

  gefunden
)


;; ============================================================
;; ATTRIBUT AUF EINEM LAYOUT SETZEN
;; ============================================================

(defun FPLAYOUT-LAYOUTATTRIBUT-SETZEN
  (
    dokument
    layoutName
    tag
    wert
    /
    layoutObjekt
    blockObjekt
    objekt
    anzahl
  )

  (setq anzahl 0)

  (setq layoutObjekt
    (FPLAYOUT-LAYOUT-OBJEKT
      dokument
      layoutName
    )
  )

  (if
    layoutObjekt

    (progn

      (setq blockObjekt
        (vla-get-Block
          layoutObjekt
        )
      )

      (vlax-for objekt
        blockObjekt

        (if
          (=
            (vla-get-ObjectName
              objekt
            )
            "AcDbBlockReference"
          )

          (if
            (FPLAYOUT-BLOCKATTRIBUT-SETZEN
              objekt
              tag
              wert
            )

            (setq anzahl
              (1+ anzahl)
            )
          )
        )
      )
    )
  )

  anzahl
)


;; ============================================================
;; INDIVIDUELLEN MASSSTAB ABFRAGEN
;; ============================================================

(defun FPLAYOUT-MASSSTAB-WAEHLEN
  (
    layoutName
    /
    auswahl
    wert
  )

  (setq auswahl nil)
  (setq wert nil)

  (princ "\n")
  (princ "\n==============================")

  (princ
    (strcat
      "\nMASSSTAB FUER "
      layoutName
    )
  )

  (princ "\n==============================")

  (princ "\n")
  (princ "\n 1 = 1:1")
  (princ "\n 2 = 1:2")
  (princ "\n 3 = 1:2.5")
  (princ "\n 4 = 1:4")
  (princ "\n 5 = 1:5")
  (princ "\n 6 = 1:10")
  (princ "\n 7 = 1:15")
  (princ "\n 8 = 1:20")
  (princ "\n 9 = 1:25")
  (princ "\n10 = 1:40")
  (princ "\n11 = 1:50")
  (princ "\n12 = 1:75")
  (princ "\n13 = 1:100")
  (princ "\n14 = 1:200")
  (princ "\n15 = 1:500")
  (princ "\n16 = Freie Eingabe")

  ;; ----------------------------------------------------------
  ;; Robuste Zahlenauswahl
  ;; ----------------------------------------------------------

  (while
    (not
      (and
        (numberp
          auswahl
        )
        (>= auswahl 1)
        (<= auswahl 16)
      )
    )

    (setq auswahl
      (getint
        "\n\nMassstab waehlen [1-16]: "
      )
    )

    (if
      (and
        auswahl
        (or
          (< auswahl 1)
          (> auswahl 16)
        )
      )

      (princ
        "\nBitte eine Zahl zwischen 1 und 16 eingeben."
      )
    )
  )

  ;; ----------------------------------------------------------
  ;; Auswahl uebersetzen
  ;; ----------------------------------------------------------

  (setq wert
    (cond

      ((= auswahl 1)  "1:1")
      ((= auswahl 2)  "1:2")
      ((= auswahl 3)  "1:2.5")
      ((= auswahl 4)  "1:4")
      ((= auswahl 5)  "1:5")
      ((= auswahl 6)  "1:10")
      ((= auswahl 7)  "1:15")
      ((= auswahl 8)  "1:20")
      ((= auswahl 9)  "1:25")
      ((= auswahl 10) "1:40")
      ((= auswahl 11) "1:50")
      ((= auswahl 12) "1:75")
      ((= auswahl 13) "1:100")
      ((= auswahl 14) "1:200")
      ((= auswahl 15) "1:500")

      ((= auswahl 16)

       (progn

         (setq wert nil)

         (while
           (or
             (not wert)
             (= wert "")
           )

           (setq wert
             (getstring
               T
               "\nMassstab eingeben, z.B. 1:30: "
             )
           )

           (if
             (= wert "")

             (princ
               "\nDer Massstab darf nicht leer sein."
             )
           )
         )

         wert
       )
      )
    )
  )

  wert
)


;; ============================================================
;; MASSSTAB FUER AKTUELLE SEITE SETZEN
;;
;; Nur GROB_SCALE wird hier veraendert.
;; ============================================================

(defun FPLAYOUT-MASSSTAB-SETZEN
  (
    dokument
    layoutName
    /
    massstab
    anzahlScale
  )

  (setq massstab
    (FPLAYOUT-MASSSTAB-WAEHLEN
      layoutName
    )
  )

  (setq anzahlScale
    (FPLAYOUT-LAYOUTATTRIBUT-SETZEN
      dokument
      layoutName
      "GROB_SCALE"
      massstab
    )
  )

  (princ "\n")
  (princ "\n------------------------------")

  (if
    (> anzahlScale 0)

    (princ
      (strcat
        "\nGROB_SCALE = "
        massstab
      )
    )

    (princ
      "\nWARNUNG: GROB_SCALE wurde nicht gefunden."
    )
  )

  (princ "\n------------------------------")

  (vla-Regen
    dokument
    1
  )

  (redraw)

  (> anzahlScale 0)
)


;; ============================================================
;; BEIM BEENDEN:
;;
;; GROB_SHEET_NO
;; GROB_SHEET_MAX
;;
;; setzen.
;;
;; GROB_SCALE bleibt unveraendert.
;; ============================================================

(defun FPLAYOUT-ALLE-SEITEN-AKTUALISIEREN
  (
    dokument
    /
    gesamt
    nummer
    layoutName
    anzahlSheet
    anzahlTotal
    aktualisierteLayouts
  )

  (setq gesamt
    (FPLAYOUT-HOECHSTE-BEFUELLTE-NUMMER
      dokument
    )
  )

  (setq nummer 1)
  (setq aktualisierteLayouts 0)

  (while
    (<= nummer gesamt)

    (setq layoutName
      (strcat
        "Layout"
        (itoa nummer)
      )
    )

    (if
      (and
        (FPLAYOUT-LAYOUT-VORHANDEN-P
          dokument
          layoutName
        )

        (not
          (FPLAYOUT-LAYOUT-LEER-P
            dokument
            layoutName
          )
        )
      )

      (progn

        ;; --------------------------------------------
        ;; SHEET NO
        ;; --------------------------------------------

        (setq anzahlSheet
          (FPLAYOUT-LAYOUTATTRIBUT-SETZEN
            dokument
            layoutName
            "GROB_SHEET_NO"
            (itoa nummer)
          )
        )

        ;; --------------------------------------------
        ;; TOTAL SHEET NO
        ;; --------------------------------------------

        (setq anzahlTotal
          (FPLAYOUT-LAYOUTATTRIBUT-SETZEN
            dokument
            layoutName
            "GROB_SHEET_MAX"
            (itoa gesamt)
          )
        )

        (if
          (and
            (> anzahlSheet 0)
            (> anzahlTotal 0)
          )

          (setq aktualisierteLayouts
            (1+ aktualisierteLayouts)
          )
        )
      )
    )

    (setq nummer
      (1+ nummer)
    )
  )

  (vla-Regen
    dokument
    1
  )

  (redraw)

  (princ "\n")
  (princ "\n==============================")
  (princ "\n   SEITENANGABEN AKTUALISIERT")
  (princ "\n==============================")

  (princ
    (strcat
      "\nGesamtseitenzahl: "
      (itoa gesamt)
    )
  )

  (princ
    (strcat
      "\nAktualisierte Layouts: "
      (itoa aktualisierteLayouts)
    )
  )

  gesamt
)


;; ============================================================
;; EINE SEITE ERSTELLEN / BEFUELLEN
;;
;; WICHTIG:
;; Hier wird NICHT die Variable "acad" verwendet.
;; ============================================================

(defun FPLAYOUT-EINE-SEITE
  (
    /
    acadObjekt
    dokumente
    slaveDokument
    masterDokument
    masterPfad
    masterLayout
    zielInfo
    zielLayout
    zielName
    vorhandenesLayout
    objekteOK
  )

  ;; ----------------------------------------------------------
  ;; AutoCAD-Objekt
  ;;
  ;; NICHT:
  ;; (setq acad ...)
  ;;
  ;; sondern:
  ;; ----------------------------------------------------------

  (setq acadObjekt
    (vlax-get-acad-object)
  )

  (setq dokumente
    (vla-get-Documents
      acadObjekt
    )
  )

  ;; ----------------------------------------------------------
  ;; Aktuell aktive DWG = Slave
  ;; ----------------------------------------------------------

  (setq slaveDokument
    (vla-get-ActiveDocument
      acadObjekt
    )
  )

  ;; ----------------------------------------------------------
  ;; Masterpfad
  ;; ----------------------------------------------------------

  (setq masterPfad
    (getenv
      *FPLAYOUT-ENV-PFAD*
    )
  )

  ;; ----------------------------------------------------------
  ;; Pruefungen
  ;; ----------------------------------------------------------

  (cond

    ;; Kein Master gesetzt

    ((or
       (not masterPfad)
       (= masterPfad "")
     )

     (princ
       "\nKeine Master-DWG gespeichert. Bitte zuerst FPLAYOUTSET ausfuehren."
     )

     nil
    )


    ;; Masterdatei fehlt

    ((not
       (findfile masterPfad)
     )

     (princ
       (strcat
         "\nMaster-DWG wurde nicht gefunden:"
         "\n"
         masterPfad
       )
     )

     nil
    )


    ;; Master = Slave

    ((=
       (FPLAYOUT-PFAD-NORMALISIEREN
         masterPfad
       )

       (FPLAYOUT-PFAD-NORMALISIEREN
         (FPLAYOUT-DOKUMENTPFAD
           slaveDokument
         )
       )
     )

     (princ
       "\nMaster-DWG und Slave-DWG duerfen nicht identisch sein."
     )

     nil
    )


    ;; ========================================================
    ;; Master oeffnen
    ;; ========================================================

    (T

     (setq masterDokument
       (vl-catch-all-apply
         'vla-Open
         (list
           dokumente
           masterPfad
           :vlax-true
         )
       )
     )

     (if
       (vl-catch-all-error-p
         masterDokument
       )

       ;; Fehler

       (progn

         (princ
           (strcat
             "\nMaster-DWG konnte nicht geoeffnet werden: "
             (vl-catch-all-error-message
               masterDokument
             )
           )
         )

         nil
       )

       ;; ======================================================
       ;; Master geoeffnet
       ;; ======================================================

       (progn

         ;; Slave wieder aktivieren

         (vla-Activate
           slaveDokument
         )

         ;; Layout1 im Master

         (setq masterLayout
           (FPLAYOUT-LAYOUT-OBJEKT
             masterDokument
             *FPLAYOUT-MASTERLAYOUT*
           )
         )

         ;; Layout1 prüfen

         (if
           (not masterLayout)

           (progn

             (princ
               "\nLayout1 wurde in der Master-DWG nicht gefunden."
             )

             (vla-Close
               masterDokument
               :vlax-false
             )

             nil
           )

           ;; ==================================================
           ;; Masterlayout vorhanden
           ;; ==================================================

           (progn

             ;; Ziel bestimmen

             (setq zielInfo
               (FPLAYOUT-ZIELLAYOUT-BESTIMMEN
                 slaveDokument
               )
             )

             (setq zielLayout
               (car
                 zielInfo
               )
             )

             (setq zielName
               (cadr
                 zielInfo
               )
             )

             (setq vorhandenesLayout
               (caddr
                 zielInfo
               )
             )

             ;; Status

             (princ "\n")
             (princ "\n==============================")
             (princ "\n           FPLAYOUT")
             (princ "\n==============================")

             (princ
               (strcat
                 "\nMaster: "
                 masterPfad
               )
             )

             (princ
               (strcat
                 "\nSlave: "
                 (vla-get-Name
                   slaveDokument
                 )
               )
             )

             (if
               vorhandenesLayout

               (princ
                 (strcat
                   "\nLeeres Layout wird befuellt: "
                   zielName
                 )
               )

               (princ
                 (strcat
                   "\nNeues Layout wurde erstellt: "
                   zielName
                 )
               )
             )

             ;; ------------------------------------------------
             ;; Ziel muss vorhanden sein
             ;; ------------------------------------------------

             (if
               (not zielLayout)

               (progn

                 (vla-Close
                   masterDokument
                   :vlax-false
                 )

                 nil
               )

               ;; ===============================================
               ;; Master -> Ziel
               ;; ===============================================

               (progn

                 ;; Seiteneinstellungen kopieren

                 (FPLAYOUT-PLOT-EINSTELLUNGEN-KOPIEREN
                   masterLayout
                   zielLayout
                 )

                 ;; Nur freigegebene Objekte kopieren

                 (setq objekteOK
                   (FPLAYOUT-OBJEKTE-KOPIEREN
                     masterDokument
                     masterLayout
                     zielLayout
                   )
                 )

                 ;; Master schließen

                 (vla-Close
                   masterDokument
                   :vlax-false
                 )

                 ;; Slave aktivieren

                 (vla-Activate
                   slaveDokument
                 )

                 ;; --------------------------------------------
                 ;; Erfolg
                 ;; --------------------------------------------

                 (if
                   objekteOK

                   (progn

                     ;; Papierbereich

                     (setvar
                       "TILEMODE"
                       0
                     )

                     ;; Ziel aktivieren

                     (setvar
                       "CTAB"
                       zielName
                     )

                     ;; Regenerieren

                     (vla-Regen
                       slaveDokument
                       1
                     )

                     (princ
                       (strcat
                         "\n"
                         zielName
                         " wurde aus Master Layout1 befuellt."
                       )
                     )

                     ;; ----------------------------------------
                     ;; Individueller Maßstab
                     ;; ----------------------------------------

                     (FPLAYOUT-MASSSTAB-SETZEN
                       slaveDokument
                       zielName
                     )

                     ;; Rückgabe

                     (list
                       zielName
                       slaveDokument
                     )
                   )

                   ;; Fehler beim Kopieren

                   (progn

                     (princ
                       (strcat
                         "\n"
                         zielName
                         " konnte nicht vollstaendig befuellt werden."
                       )
                     )

                     nil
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


;; ============================================================
;; FPLAYOUTSET
;; ============================================================

(defun c:FPLAYOUTSET
  (
    /
    datei
  )

  (vl-load-com)

  (princ "\n")
  (princ "\n==============================")
  (princ "\n         FPLAYOUTSET")
  (princ "\n==============================")

  ;; Masterdatei auswählen

  (setq datei
    (getfiled
      "Master-DWG mit fertigem Layout1 auswaehlen"
      ""
      "dwg"
      0
    )
  )

  (if
    datei

    (progn

      (setenv
        *FPLAYOUT-ENV-PFAD*
        datei
      )

      (princ
        (strcat
          "\nMaster-DWG gespeichert:"
          "\n"
          datei
        )
      )

      (princ
        "\nMasterlayout: Layout1"
      )
    )

    (princ
      "\nFPLAYOUTSET wurde abgebrochen."
    )
  )

  (princ)
)


;; ============================================================
;; NAECHSTE SEITE / BEENDEN
;; ============================================================

(defun FPLAYOUT-WEITER
  (
    /
    auswahl
  )

  (setq auswahl nil)

  (princ "\n")
  (princ "\n------------------------------")
  (princ "\n1 = Naechste Seite")
  (princ "\n2 = Beenden")
  (princ "\n------------------------------")

  (while
    (not
      (and
        (numberp
          auswahl
        )

        (>= auswahl 1)
        (<= auswahl 2)
      )
    )

    (setq auswahl
      (getint
        "\nFunktion waehlen [1-2]: "
      )
    )

    (if
      (and
        auswahl
        (or
          (< auswahl 1)
          (> auswahl 2)
        )
      )

      (princ
        "\nBitte 1 oder 2 eingeben."
      )
    )
  )

  auswahl
)


;; ============================================================
;; HAUPTBEFEHL FPLAYOUT
;; ============================================================

(defun c:FPLAYOUT
  (
    /
    *error*
    alterCmdEcho
    weiter
    ergebnis
    slaveDokument
  )

  (vl-load-com)

  ;; CMDECHO merken

  (setq alterCmdEcho
    (getvar
      "CMDECHO"
    )
  )

  ;; ----------------------------------------------------------
  ;; Fehlerbehandlung
  ;; ----------------------------------------------------------

  (defun *error*
    (
      meldung
    )

    (if
      (numberp
        alterCmdEcho
      )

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
          "\nFehler in FPLAYOUT: "
          meldung
        )
      )
    )

    (princ)
  )

  (setvar
    "CMDECHO"
    0
  )

  ;; ----------------------------------------------------------
  ;; Kopf
  ;; ----------------------------------------------------------

  (princ "\n")
  (princ "\n==============================")
  (princ "\n           FPLAYOUT")
  (princ "\n==============================")

  (princ
    "\nMasterlayout = Layout1"
  )

  (princ
    "\nSlave = aktuell aktiver Zeichnungstab"
  )

  (princ "\n")

  (princ
    "\nPro Seite wird GROB_SCALE individuell gesetzt."
  )

  (princ
    "\nGROB_SHEET_NO und GROB_SHEET_MAX folgen beim Beenden."
  )

  ;; ----------------------------------------------------------
  ;; Hauptschleife
  ;; ----------------------------------------------------------

  (setq weiter T)
  (setq slaveDokument nil)

  (while
    weiter

    ;; Eine Seite erzeugen / befüllen

    (setq ergebnis
      (FPLAYOUT-EINE-SEITE)
    )

    (if
      ergebnis

      (progn

        (setq slaveDokument
          (cadr
            ergebnis
          )
        )

        ;; Nächste Seite oder Beenden

        (if
          (=
            (FPLAYOUT-WEITER)
            1
          )

          ;; ------------------------------------------
          ;; Nächste Seite
          ;; ------------------------------------------

          (setq weiter T)

          ;; ------------------------------------------
          ;; Beenden
          ;; ------------------------------------------

          (progn

            ;; Blattnummer / Gesamtseitenzahl

            (FPLAYOUT-ALLE-SEITEN-AKTUALISIEREN
              slaveDokument
            )

            (setq weiter nil)
          )
        )
      )

      ;; Fehler

      (setq weiter nil)
    )
  )

  ;; ----------------------------------------------------------
  ;; CMDECHO wiederherstellen
  ;; ----------------------------------------------------------

  (setvar
    "CMDECHO"
    alterCmdEcho
  )

  ;; ----------------------------------------------------------
  ;; Ende
  ;; ----------------------------------------------------------

  (princ "\n")
  (princ "\n==============================")
  (princ "\n       FPLAYOUT beendet")
  (princ "\n==============================")

  (princ)
)


;; ============================================================
;; LADEMELDUNG
;; ============================================================

(princ
  "\nFPLAYOUTSET und FPLAYOUT wurden geladen."
)

(princ)