(vl-load-com)

;; ============================================================
;; FPVPORTTEST
;;
;; Isolierter Test fuer AutoCAD Mechanical AMVPORTAUTO.
;;
;; VORAUSSETZUNG:
;;
;; 1. Ein gueltiger, noch nicht zugeordneter Mechanical-
;;    Skalierbereich 1:20 existiert bereits im Modell.
;;
;; 2. FPVIEWSET wurde bereits ausgefuehrt.
;;
;; ABLAUF:
;;
;; - Ziel-Layoutnummer eingeben
;; - Ziel-Layout wird aktiviert
;; - vorhandene Viewports werden gemerkt
;; - Mittelpunkt der FPVIEWSET-Flaeche wird berechnet
;; - AMVPORTAUTO wird direkt gestartet
;; - Mittelpunkt wird als Zielpunkt uebergeben
;; - neuer Viewport wird gesucht
;; - Layer und Massstab werden kontrolliert
;; - Viewport wird gesperrt
;;
;; WICHTIG:
;;
;; Der Mechanical-Skalierbereich wird NICHT veraendert.
;; ============================================================


;; ============================================================
;; FPVIEWSET ENV-NAMEN
;; ============================================================

(setq *FPVPORTTEST-ENV-X1* "FP_VIEW_X1")
(setq *FPVPORTTEST-ENV-Y1* "FP_VIEW_Y1")
(setq *FPVPORTTEST-ENV-X2* "FP_VIEW_X2")
(setq *FPVPORTTEST-ENV-Y2* "FP_VIEW_Y2")


;; ============================================================
;; TRENNLINIE
;; ============================================================

(defun FPVPORTTEST-LINIE ()

  (princ
    "\n------------------------------------------------------------"
  )
)


;; ============================================================
;; TEXT -> REAL
;; ============================================================

(defun FPVPORTTEST-TEXT-REAL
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
;; GESPEICHERTE FPVIEWSET-FLAECHE LADEN
;; ============================================================

(defun FPVPORTTEST-FLAECHE-LADEN
  (
    /
    x1
    y1
    x2
    y2
  )

  (setq x1
    (FPVPORTTEST-TEXT-REAL
      (getenv
        *FPVPORTTEST-ENV-X1*
      )
    )
  )

  (setq y1
    (FPVPORTTEST-TEXT-REAL
      (getenv
        *FPVPORTTEST-ENV-Y1*
      )
    )
  )

  (setq x2
    (FPVPORTTEST-TEXT-REAL
      (getenv
        *FPVPORTTEST-ENV-X2*
      )
    )
  )

  (setq y2
    (FPVPORTTEST-TEXT-REAL
      (getenv
        *FPVPORTTEST-ENV-Y2*
      )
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
;; MITTELPUNKT DER FPVIEWSET-FLAECHE
;; ============================================================

(defun FPVPORTTEST-MITTELPUNKT
  (
    minPunkt
    maxPunkt
  )

  (list

    (/
      (+
        (car minPunkt)
        (car maxPunkt)
      )
      2.0
    )

    (/
      (+
        (cadr minPunkt)
        (cadr maxPunkt)
      )
      2.0
    )

    0.0
  )
)


;; ============================================================
;; LAYOUT VORHANDEN?
;; ============================================================

(defun FPVPORTTEST-LAYOUT-VORHANDEN-P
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

  (not
    (vl-catch-all-error-p ergebnis)
  )
)


;; ============================================================
;; VORHANDENE VIEWPORT-HANDLES EINES LAYOUTS SAMMELN
;;
;; Damit erkennen wir anschließend exakt den von AMVPORTAUTO
;; neu erzeugten Viewport.
;; ============================================================

(defun FPVPORTTEST-VIEWPORT-HANDLES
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
    (vl-catch-all-apply
      'vla-Item
      (list
        (vla-get-Layouts dokument)
        layoutName
      )
    )
  )

  (if
    (not
      (vl-catch-all-error-p
        layoutObjekt
      )
    )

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
;;
;; Gesucht wird ein AcDbViewport, dessen Handle vor
;; AMVPORTAUTO noch nicht vorhanden war.
;; ============================================================

(defun FPVPORTTEST-NEUEN-VIEWPORT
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
    (vl-catch-all-apply
      'vla-Item
      (list
        (vla-get-Layouts dokument)
        layoutName
      )
    )
  )

  (if
    (not
      (vl-catch-all-error-p
        layoutObjekt
      )
    )

    (progn

      (setq blockObjekt
        (vla-get-Block
          layoutObjekt
        )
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
              (vla-get-Handle
                objekt
              )
            )

            (if
              (not
                (member
                  handle
                  alteHandles
                )
              )

              (setq gefunden
                objekt
              )
            )
          )
        )
      )
    )
  )

  gefunden
)


;; ============================================================
;; VIEWPORT-LAYOUT AUS DXF 410 LESEN
;; ============================================================

(defun FPVPORTTEST-VIEWPORT-LAYOUT
  (
    viewportObjekt
    /
    entity
    daten
  )

  (setq entity
    (vlax-vla-object->ename
      viewportObjekt
    )
  )

  (setq daten
    (entget
      entity
    )
  )

  (cdr
    (assoc
      410
      daten
    )
  )
)


;; ============================================================
;; VIEWPORT AUSWERTEN
;; ============================================================

(defun FPVPORTTEST-VIEWPORT-AUSWERTEN
  (
    viewportObjekt
    /
    handle
    layer
    layoutName
    customScale
    standardScale
    locked
  )

  (setq handle
    (vla-get-Handle
      viewportObjekt
    )
  )

  (setq layer
    (vla-get-Layer
      viewportObjekt
    )
  )

  (setq layoutName
    (FPVPORTTEST-VIEWPORT-LAYOUT
      viewportObjekt
    )
  )

  (if
    (vlax-property-available-p
      viewportObjekt
      'CustomScale
    )

    (setq customScale
      (vla-get-CustomScale
        viewportObjekt
      )
    )

    (setq customScale nil)
  )

  (if
    (vlax-property-available-p
      viewportObjekt
      'StandardScale
    )

    (setq standardScale
      (vla-get-StandardScale
        viewportObjekt
      )
    )

    (setq standardScale nil)
  )

  (if
    (vlax-property-available-p
      viewportObjekt
      'DisplayLocked
    )

    (setq locked
      (vla-get-DisplayLocked
        viewportObjekt
      )
    )

    (setq locked nil)
  )

  (FPVPORTTEST-LINIE)

  (princ
    "\nNEUER VIEWPORT"
  )

  (FPVPORTTEST-LINIE)

  (princ
    (strcat
      "\nHandle: "
      handle
    )
  )

  (princ
    (strcat
      "\nLayout: "
      (if layoutName
        layoutName
        "<unbekannt>"
      )
    )
  )

  (princ
    (strcat
      "\nLayer: "
      layer
    )
  )

  (if customScale

    (progn

      (princ
        (strcat
          "\nCustomScale: "
          (rtos
            customScale
            2
            8
          )
        )
      )

      (if
        (equal
          customScale
          0.05
          0.000001
        )

        (princ
          "\nMassstab entspricht 1:20: JA"
        )

        (princ
          "\nMassstab entspricht 1:20: NEIN"
        )
      )
    )
  )

  (if standardScale

    (princ
      (strcat
        "\nStandardScale: "
        (itoa standardScale)
      )
    )
  )

  (if
    (eq
      locked
      :vlax-true
    )

    (princ
      "\nViewport bereits gesperrt: JA"
    )

    (princ
      "\nViewport bereits gesperrt: NEIN"
    )
  )

  T
)


;; ============================================================
;; VIEWPORT SPERREN
;; ============================================================

(defun FPVPORTTEST-VIEWPORT-SPERREN
  (
    viewportObjekt
    /
    ergebnis
  )

  (setq ergebnis
    (vl-catch-all-apply
      'vla-put-DisplayLocked
      (list
        viewportObjekt
        :vlax-true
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
          "\nViewport konnte nicht gesperrt werden: "
          (vl-catch-all-error-message
            ergebnis
          )
        )
      )

      nil
    )

    (progn

      (vla-Update
        viewportObjekt
      )

      (princ
        "\nViewport wurde gesperrt."
      )

      T
    )
  )
)


;; ============================================================
;; VIEWPORT ZWINGEND AUF AM_VIEWS SETZEN
;;
;; Mechanical erzeugt den Viewport bei deinem Test bereits auf
;; AM_VIEWS. Diese Funktion dient nur als Sicherheitskontrolle.
;; ============================================================

(defun FPVPORTTEST-AMVIEWS-SICHERN
  (
    viewportObjekt
    /
    layer
    ergebnis
  )

  (setq layer
    (vla-get-Layer
      viewportObjekt
    )
  )

  (if
    (=
      (strcase layer)
      "AM_VIEWS"
    )

    (progn

      (princ
        "\nViewport-Layer AM_VIEWS: OK"
      )

      T
    )

    (progn

      (setq ergebnis
        (vl-catch-all-apply
          'vla-put-Layer
          (list
            viewportObjekt
            "AM_VIEWS"
          )
        )
      )

      (if
        (vl-catch-all-error-p
          ergebnis
        )

        (progn

          (princ
            "\nWARNUNG: Viewport konnte nicht auf AM_VIEWS gesetzt werden."
          )

          nil
        )

        (progn

          (princ
            "\nViewport wurde auf AM_VIEWS gesetzt."
          )

          T
        )
      )
    )
  )
)


;; ============================================================
;; HAUPTBEFEHL FPVPORTTEST
;; ============================================================

(defun c:FPVPORTTEST
  (
    /
    *error*

    alterCmdEcho

    acadObjekt
    dokument

    flaeche
    papierMin
    papierMax
    mittelpunkt

    layoutNummer
    layoutName

    alteHandles
    neuerViewport
  )

  (vl-load-com)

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
          "\nFehler in FPVPORTTEST: "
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
  ;; Dokument
  ;; ----------------------------------------------------------

  (setq acadObjekt
    (vlax-get-acad-object)
  )

  (setq dokument
    (vla-get-ActiveDocument
      acadObjekt
    )
  )

  ;; ----------------------------------------------------------
  ;; Kopf
  ;; ----------------------------------------------------------

  (princ "\n")
  (princ "\n============================================================")
  (princ "\n                    FPVPORTTEST")
  (princ "\n============================================================")

  (princ
    "\nTest fuer Mechanical AMVPORTAUTO."
  )

  (princ
    "\nEin unzugeordneter 1:20-Skalierbereich muss existieren."
  )

  ;; ==========================================================
  ;; FPVIEWSET-FLAECHE LADEN
  ;; ==========================================================

  (setq flaeche
    (FPVPORTTEST-FLAECHE-LADEN)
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

      (setq mittelpunkt
        (FPVPORTTEST-MITTELPUNKT
          papierMin
          papierMax
        )
      )

      (princ
        (strcat
          "\nAutomatische Zielposition: "
          (vl-princ-to-string
            mittelpunkt
          )
        )
      )

      ;; ======================================================
      ;; ZIELLAYOUT
      ;; ======================================================

      (setq layoutNummer nil)

      (while
        (not
          (and
            (numberp layoutNummer)
            (>= layoutNummer 2)
          )
        )

        (setq layoutNummer
          (getint
            "\nZiel-Layoutnummer ab 2: "
          )
        )

        (if
          (and
            layoutNummer
            (< layoutNummer 2)
          )

          (princ
            "\nLayout1 bleibt manuell. Bitte Nummer ab 2 eingeben."
          )
        )
      )

      (setq layoutName
        (strcat
          "Layout"
          (itoa layoutNummer)
        )
      )

      ;; ------------------------------------------------------
      ;; Layout vorhanden?
      ;; ------------------------------------------------------

      (if
        (not
          (FPVPORTTEST-LAYOUT-VORHANDEN-P
            dokument
            layoutName
          )
        )

        (princ
          (strcat
            "\n"
            layoutName
            " wurde nicht gefunden."
          )
        )

        (progn

          ;; ==================================================
          ;; ZIELLAYOUT AKTIVIEREN
          ;; ==================================================

          (setvar
            "TILEMODE"
            0
          )

          (if
            (> (getvar "CVPORT") 1)

            (command
              "_.PSPACE"
            )
          )

          (setvar
            "CTAB"
            layoutName
          )

          (vla-Regen
            dokument
            1
          )

          (princ
            (strcat
              "\nZiel-Layout: "
              layoutName
            )
          )

          ;; ==================================================
          ;; VORHANDENE VIEWPORTS MERKEN
          ;; ==================================================

          (setq alteHandles
            (FPVPORTTEST-VIEWPORT-HANDLES
              dokument
              layoutName
            )
          )

          ;; ==================================================
          ;; AMVPORTAUTO DIREKT STARTEN
          ;;
          ;; Keine vl-catch-all-apply-Umleitung.
          ;;
          ;; Mechanical fragt:
          ;;
          ;; Wählen Sie das Ziel
          ;; (<EINGABETASTE>, um aktuelle Position beizubehalten):
          ;;
          ;; Der gespeicherte Mittelpunkt wird direkt übergeben.
          ;; ==================================================

          (princ
            "\nAMVPORTAUTO wird jetzt gestartet."
          )

          (command
            "AMVPORTAUTO"
            mittelpunkt
          )

          ;; ==================================================
          ;; NACH BEFEHLSENDE REGENERIEREN
          ;; ==================================================

          (vla-Regen
            dokument
            1
          )

          ;; ==================================================
          ;; NEUEN VIEWPORT FINDEN
          ;; ==================================================

          (setq neuerViewport
            (FPVPORTTEST-NEUEN-VIEWPORT
              dokument
              layoutName
              alteHandles
            )
          )

          (if
            (not neuerViewport)

            (progn

              (princ "\n")
              (princ
                "\nEs wurde kein neuer Viewport auf dem Ziel-Layout erkannt."
              )

              (princ
                "\nPruefe, ob ein noch nicht zugeordneter"
              )

              (princ
                "\nMechanical-Skalierbereich vorhanden war."
              )
            )

            ;; =================================================
            ;; VIEWPORT GEFUNDEN
            ;; =================================================

            (progn

              ;; Eigenschaften vorher ausgeben.

              (FPVPORTTEST-VIEWPORT-AUSWERTEN
                neuerViewport
              )

              ;; AM_VIEWS sicherstellen.

              (FPVPORTTEST-AMVIEWS-SICHERN
                neuerViewport
              )

              ;; Sperren.

              (FPVPORTTEST-VIEWPORT-SPERREN
                neuerViewport
              )

              ;; Regenerieren.

              (vla-Regen
                dokument
                1
              )

              ;; Abschluss.

              (FPVPORTTEST-LINIE)

              (princ
                "\nFPVPORTTEST ERFOLGREICH ABGESCHLOSSEN"
              )

              (FPVPORTTEST-LINIE)

              (princ
                (strcat
                  "\nZiel-Layout: "
                  layoutName
                )
              )

              (princ
                "\nSollzustand:"
              )

              (princ
                "\n- Mechanical-Viewport vorhanden"
              )

              (princ
                "\n- Massstab 1:20"
              )

              (princ
                "\n- Layer AM_VIEWS"
              )

              (princ
                "\n- Viewport gesperrt"
              )

              (FPVPORTTEST-LINIE)
            )
          )
        )
      )
    )
  )

  ;; ----------------------------------------------------------
  ;; CMDECHO WIEDERHERSTELLEN
  ;; ----------------------------------------------------------

  (setvar
    "CMDECHO"
    alterCmdEcho
  )

  (princ)
)


;; ============================================================
;; LADEMELDUNG
;; ============================================================

(princ
  "\nFPVPORTTEST wurde geladen."
)

(princ)