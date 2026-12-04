(vl-load-com)

;; ============================================================
;; FPSCALECHECK + FPAMVSAFE
;;
;; SICHERHEITSPRUEFUNG FUER MECHANICAL-SKALIERBEREICHE
;;
;; HINTERGRUND:
;;
;; AMVPORTAUTO verarbeitet alle Skalierbereiche, denen noch
;; kein Viewport zugeordnet ist.
;;
;; Wenn mehrere unzugeordnete Skalierbereiche vorhanden sind,
;; kann Mechanical mehrere oder die falsche Ansicht erzeugen.
;;
;; DIESE LISP BIETET:
;;
;; FPSCALECHECK
;;
;;   - sucht alle Mechanical-Skalierbereiche im Modellbereich
;;   - liest deren Handles
;;   - sucht in allen Layouts nach Mechanical-Viewports
;;   - liest deren SDF-Verweise
;;   - unterscheidet:
;;
;;       ZUGEORDNET
;;       NICHT ZUGEORDNET
;;
;;   - veraendert nichts
;;
;; FPAMVSAFE
;;
;;   - fuehrt dieselbe Pruefung aus
;;   - startet AMVPORTAUTO nur, wenn genau ein
;;     unzugeordneter Skalierbereich vorhanden ist
;;   - fragt das Ziel-Layout ab
;;   - verwendet den Mittelpunkt aus FPVIEWSET
;;   - setzt den Viewport automatisch ab
;;
;; VORAUSSETZUNG:
;;
;; FPVIEWSET muss bereits ausgefuehrt worden sein.
;;
;; Die Mechanical-Daten werden erkannt ueber:
;;
;; GENIUS_GENSCREG_15
;;
;; Skalierbereich:
;;
;;   LWPOLYLINE
;;   Layer AM_VIEWS
;;   XData GENIUS_GENSCREG_15
;;
;; Viewport:
;;
;;   AcDbViewport
;;   XData GENIUS_GENSCREG_15
;;   SDF -> Handle des Skalierbereichs
;;
;; WICHTIG:
;;
;; Diese LISP loescht keine Skalierbereiche und keine
;; Viewports.
;; ============================================================


;; ============================================================
;; KONSTANTEN
;; ============================================================

(setq *FPSCALECHECK-APP*
  "GENIUS_GENSCREG_15"
)

(setq *FPSCALECHECK-ENV-X1*
  "FP_VIEW_X1"
)

(setq *FPSCALECHECK-ENV-Y1*
  "FP_VIEW_Y1"
)

(setq *FPSCALECHECK-ENV-X2*
  "FP_VIEW_X2"
)

(setq *FPSCALECHECK-ENV-Y2*
  "FP_VIEW_Y2"
)


;; ============================================================
;; TRENNLINIE
;; ============================================================

(defun FPSCALECHECK-LINIE ()

  (princ
    "\n------------------------------------------------------------"
  )
)


;; ============================================================
;; TEXT ALS ZAHL
;; ============================================================

(defun FPSCALECHECK-TEXT-REAL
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
;; HANDLE NORMALISIEREN
;;
;; Handles werden grundsaetzlich gross geschrieben verglichen.
;; ============================================================

(defun FPSCALECHECK-HANDLE-NORMALISIEREN
  (
    handle
  )

  (if handle
    (strcase handle)
    nil
  )
)


;; ============================================================
;; LAYOUT VORHANDEN?
;; ============================================================

(defun FPSCALECHECK-LAYOUT-VORHANDEN-P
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
;; XDATA-GRUPPE EINER APPID FINDEN
;;
;; Rueckgabe zum Beispiel:
;;
;; (
;;   GENIUS_GENSCREG_15
;;   (1040 . 20.0)
;;   ...
;; )
;; ============================================================

(defun FPSCALECHECK-XDATA-GRUPPE
  (
    entity
    appName
    /
    daten
    eintrag
    gruppe
    gefunden
  )

  (setq gefunden nil)

  (setq daten
    (entget
      entity
      '("*")
    )
  )

  (foreach eintrag
    daten

    (if
      (=
        (car eintrag)
        -3
      )

      (foreach gruppe
        (cdr eintrag)

        (if
          (and
            (listp gruppe)
            (car gruppe)

            (=
              (strcase
                (vl-princ-to-string
                  (car gruppe)
                )
              )

              (strcase
                appName
              )
            )
          )

          (setq gefunden
            gruppe
          )
        )
      )
    )
  )

  gefunden
)


;; ============================================================
;; MECHANICAL-SKALIERBEREICH?
;;
;; Erforderlich:
;;
;; - LWPOLYLINE
;; - Modellbereich
;; - Layer AM_VIEWS
;; - GENIUS_GENSCREG_15 vorhanden
;; ============================================================

(defun FPSCALECHECK-SKALIERBEREICH-P
  (
    entity
    /
    daten
    typ
    layerName
    bereichName
  )

  (setq daten
    (entget
      entity
    )
  )

  (setq typ
    (cdr
      (assoc
        0
        daten
      )
    )
  )

  (setq layerName
    (cdr
      (assoc
        8
        daten
      )
    )
  )

  (setq bereichName
    (cdr
      (assoc
        410
        daten
      )
    )
  )

  (and
    (= typ "LWPOLYLINE")

    layerName

    (=
      (strcase layerName)
      "AM_VIEWS"
    )

    (or
      (not bereichName)
      (=
        (strcase bereichName)
        "MODEL"
      )
    )

    (FPSCALECHECK-XDATA-GRUPPE
      entity
      *FPSCALECHECK-APP*
    )
  )
)


;; ============================================================
;; PF-WERT DES SKALIERBEREICHS LESEN
;;
;; Der erste 1040-Wert ist bei deinem getesteten Bereich:
;;
;; 20.0 = 1:20
;; ============================================================

(defun FPSCALECHECK-PF-LESEN
  (
    entity
    /
    gruppe
    eintrag
    wert
  )

  (setq wert nil)

  (setq gruppe
    (FPSCALECHECK-XDATA-GRUPPE
      entity
      *FPSCALECHECK-APP*
    )
  )

  (if gruppe

    (foreach eintrag
      (cdr gruppe)

      (if
        (and
          (not wert)

          (listp eintrag)

          (=
            (car eintrag)
            1040
          )
        )

        (setq wert
          (cdr eintrag)
        )
      )
    )
  )

  wert
)


;; ============================================================
;; ALLE MECHANICAL-SKALIERBEREICHE SAMMELN
;;
;; Rueckgabe:
;;
;; (
;;   (Handle ENAME PF)
;;   ...
;; )
;; ============================================================

(defun FPSCALECHECK-ALLE-SKALIERBEREICHE
  (
    dokument
    /
    modellbereich
    objekt
    entity
    handle
    pf
    liste
  )

  (setq liste nil)

  (setq modellbereich
    (vla-get-ModelSpace
      dokument
    )
  )

  (vlax-for objekt
    modellbereich

    (setq entity
      (vlax-vla-object->ename
        objekt
      )
    )

    (if
      (FPSCALECHECK-SKALIERBEREICH-P
        entity
      )

      (progn

        (setq handle
          (FPSCALECHECK-HANDLE-NORMALISIEREN
            (vla-get-Handle objekt)
          )
        )

        (setq pf
          (FPSCALECHECK-PF-LESEN
            entity
          )
        )

        (setq liste
          (cons
            (list
              handle
              entity
              pf
            )

            liste
          )
        )
      )
    )
  )

  (reverse liste)
)


;; ============================================================
;; SDF-HANDLE AUS VIEWPORT-XDATA LESEN
;;
;; Gesuchte Struktur:
;;
;; (1000 . "SDF")
;; (1005 . "1DD6")
;; ============================================================

(defun FPSCALECHECK-SDF-LESEN
  (
    entity
    /
    gruppe
    eintrag
    naechsterIstSDF
    sdfHandle
  )

  (setq sdfHandle nil)
  (setq naechsterIstSDF nil)

  (setq gruppe
    (FPSCALECHECK-XDATA-GRUPPE
      entity
      *FPSCALECHECK-APP*
    )
  )

  (if gruppe

    (foreach eintrag
      (cdr gruppe)

      (cond

        ;; Auf das Kennwort SDF achten

        ((and
           (listp eintrag)

           (=
             (car eintrag)
             1000
           )

           (=
             (strcase
               (cdr eintrag)
             )
             "SDF"
           )
         )

         (setq naechsterIstSDF T)
        )


        ;; Der folgende 1005-Wert ist das Handle des
        ;; Skalierbereichs

        ((and
           naechsterIstSDF

           (listp eintrag)

           (=
             (car eintrag)
             1005
           )
         )

         (setq sdfHandle
           (FPSCALECHECK-HANDLE-NORMALISIEREN
             (cdr eintrag)
           )
         )

         (setq naechsterIstSDF nil)
        )
      )
    )
  )

  sdfHandle
)


;; ============================================================
;; ALLE VIEWPORT-ZUORDNUNGEN SAMMELN
;;
;; Rueckgabe:
;;
;; (
;;   (SkalierbereichHandle LayoutName ViewportHandle)
;;   ...
;; )
;; ============================================================

(defun FPSCALECHECK-ALLE-ZUORDNUNGEN
  (
    dokument
    /
    layout
    layoutName
    blockObjekt
    objekt
    entity
    sdfHandle
    viewportHandle
    liste
  )

  (setq liste nil)

  (vlax-for layout
    (vla-get-Layouts dokument)

    (setq layoutName
      (vla-get-Name
        layout
      )
    )

    ;; Modelllayout ignorieren

    (if
      (/=
        (strcase layoutName)
        "MODEL"
      )

      (progn

        (setq blockObjekt
          (vla-get-Block
            layout
          )
        )

        (vlax-for objekt
          blockObjekt

          (if
            (=
              (vla-get-ObjectName objekt)
              "AcDbViewport"
            )

            (progn

              (setq entity
                (vlax-vla-object->ename
                  objekt
                )
              )

              (setq sdfHandle
                (FPSCALECHECK-SDF-LESEN
                  entity
                )
              )

              (if sdfHandle

                (progn

                  (setq viewportHandle
                    (FPSCALECHECK-HANDLE-NORMALISIEREN
                      (vla-get-Handle objekt)
                    )
                  )

                  (setq liste
                    (cons
                      (list
                        sdfHandle
                        layoutName
                        viewportHandle
                      )

                      liste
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

  (reverse liste)
)


;; ============================================================
;; ZUORDNUNG FUER HANDLE SUCHEN
;; ============================================================

(defun FPSCALECHECK-ZUORDNUNG-FINDEN
  (
    handle
    zuordnungen
    /
    eintrag
    gefunden
  )

  (setq gefunden nil)

  (foreach eintrag
    zuordnungen

    (if
      (and
        (not gefunden)

        (=
          (FPSCALECHECK-HANDLE-NORMALISIEREN
            (car eintrag)
          )

          (FPSCALECHECK-HANDLE-NORMALISIEREN
            handle
          )
        )
      )

      (setq gefunden eintrag)
    )
  )

  gefunden
)


;; ============================================================
;; ZUGEORDNETE SKALIERBEREICHE
;; ============================================================

(defun FPSCALECHECK-ZUGEORDNETE
  (
    skalierbereiche
    zuordnungen
    /
    bereich
    handle
    liste
  )

  (setq liste nil)

  (foreach bereich
    skalierbereiche

    (setq handle
      (car bereich)
    )

    (if
      (FPSCALECHECK-ZUORDNUNG-FINDEN
        handle
        zuordnungen
      )

      (setq liste
        (cons
          bereich
          liste
        )
      )
    )
  )

  (reverse liste)
)


;; ============================================================
;; UNZUGEORDNETE SKALIERBEREICHE
;; ============================================================

(defun FPSCALECHECK-UNZUGEORDNETE
  (
    skalierbereiche
    zuordnungen
    /
    bereich
    handle
    liste
  )

  (setq liste nil)

  (foreach bereich
    skalierbereiche

    (setq handle
      (car bereich)
    )

    (if
      (not
        (FPSCALECHECK-ZUORDNUNG-FINDEN
          handle
          zuordnungen
        )
      )

      (setq liste
        (cons
          bereich
          liste
        )
      )
    )
  )

  (reverse liste)
)


;; ============================================================
;; SKALIERBEREICHSLISTE AUSGEBEN
;; ============================================================

(defun FPSCALECHECK-BEREICHE-AUSGEBEN
  (
    titel
    bereiche
    zuordnungen
    /
    bereich
    handle
    pf
    zuordnung
  )

  (FPSCALECHECK-LINIE)

  (princ
    (strcat
      "\n"
      titel
      ": "
      (itoa
        (length bereiche)
      )
    )
  )

  (FPSCALECHECK-LINIE)

  (if
    (not bereiche)

    (princ
      "\nKeine."
    )

    (foreach bereich
      bereiche

      (setq handle
        (car bereich)
      )

      (setq pf
        (caddr bereich)
      )

      (setq zuordnung
        (FPSCALECHECK-ZUORDNUNG-FINDEN
          handle
          zuordnungen
        )
      )

      (princ
        (strcat
          "\nHandle: "
          handle
        )
      )

      (if pf

        (princ
          (strcat
            " | Massstab: 1:"
            (rtos
              pf
              2
              0
            )
          )
        )

        (princ
          " | Massstab: <nicht lesbar>"
        )
      )

      (if zuordnung

        (princ
          (strcat
            " | Layout: "
            (cadr zuordnung)
            " | Viewport: "
            (caddr zuordnung)
          )
        )

        (princ
          " | Layout: NICHT ZUGEORDNET"
        )
      )
    )
  )

  T
)


;; ============================================================
;; GESAMTPRUEFUNG
;;
;; Rueckgabe:
;;
;; (
;;   Skalierbereiche
;;   Zuordnungen
;;   Zugeordnete
;;   Unzugeordnete
;; )
;; ============================================================

(defun FPSCALECHECK-PRUEFEN
  (
    dokument
    ausgabe
    /
    skalierbereiche
    zuordnungen
    zugeordnete
    unzugeordnete
  )

  (setq skalierbereiche
    (FPSCALECHECK-ALLE-SKALIERBEREICHE
      dokument
    )
  )

  (setq zuordnungen
    (FPSCALECHECK-ALLE-ZUORDNUNGEN
      dokument
    )
  )

  (setq zugeordnete
    (FPSCALECHECK-ZUGEORDNETE
      skalierbereiche
      zuordnungen
    )
  )

  (setq unzugeordnete
    (FPSCALECHECK-UNZUGEORDNETE
      skalierbereiche
      zuordnungen
    )
  )

  (if ausgabe

    (progn

      (princ "\n")
      (princ "\n============================================================")
      (princ "\n                    FPSCALECHECK")
      (princ "\n============================================================")

      (princ
        (strcat
          "\nMechanical-Skalierbereiche gesamt: "
          (itoa
            (length skalierbereiche)
          )
        )
      )

      (princ
        (strcat
          "\nViewport-Zuordnungen gefunden: "
          (itoa
            (length zuordnungen)
          )
        )
      )

      (princ
        (strcat
          "\nZugeordnete Skalierbereiche: "
          (itoa
            (length zugeordnete)
          )
        )
      )

      (princ
        (strcat
          "\nUnzugeordnete Skalierbereiche: "
          (itoa
            (length unzugeordnete)
          )
        )
      )

      (FPSCALECHECK-BEREICHE-AUSGEBEN
        "ZUGEORDNET"
        zugeordnete
        zuordnungen
      )

      (FPSCALECHECK-BEREICHE-AUSGEBEN
        "NICHT ZUGEORDNET"
        unzugeordnete
        zuordnungen
      )

      (FPSCALECHECK-LINIE)

      (cond

        ((= (length unzugeordnete) 0)

         (princ
           "\nERGEBNIS: Kein unzugeordneter Skalierbereich vorhanden."
         )
        )

        ((= (length unzugeordnete) 1)

         (princ
           "\nERGEBNIS: Genau ein unzugeordneter Bereich vorhanden."
         )

         (princ
           "\nAMVPORTAUTO kann kontrolliert gestartet werden."
         )
        )

        (T

         (princ
           "\nERGEBNIS: Mehrere unzugeordnete Bereiche vorhanden."
         )

         (princ
           "\nAMVPORTAUTO darf nicht automatisch gestartet werden."
         )
        )
      )

      (FPSCALECHECK-LINIE)
    )
  )

  (list
    skalierbereiche
    zuordnungen
    zugeordnete
    unzugeordnete
  )
)


;; ============================================================
;; FPVIEWSET-FLAECHE LADEN
;; ============================================================

(defun FPSCALECHECK-FLAECHE-LADEN
  (
    /
    x1
    y1
    x2
    y2
  )

  (setq x1
    (FPSCALECHECK-TEXT-REAL
      (getenv
        *FPSCALECHECK-ENV-X1*
      )
    )
  )

  (setq y1
    (FPSCALECHECK-TEXT-REAL
      (getenv
        *FPSCALECHECK-ENV-Y1*
      )
    )
  )

  (setq x2
    (FPSCALECHECK-TEXT-REAL
      (getenv
        *FPSCALECHECK-ENV-X2*
      )
    )
  )

  (setq y2
    (FPSCALECHECK-TEXT-REAL
      (getenv
        *FPSCALECHECK-ENV-Y2*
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
;; MITTELPUNKT
;; ============================================================

(defun FPSCALECHECK-MITTELPUNKT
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
;; PUNKT ALS SENDBEFEHL-TEXT
;; ============================================================

(defun FPSCALECHECK-PUNKT-TEXT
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
;; FPSCALECHECK
;;
;; Reine Diagnose.
;; Veraendert nichts.
;; ============================================================

(defun c:FPSCALECHECK
  (
    /
    dokument
  )

  (vl-load-com)

  (setq dokument
    (vla-get-ActiveDocument
      (vlax-get-acad-object)
    )
  )

  (FPSCALECHECK-PRUEFEN
    dokument
    T
  )

  (princ)
)


;; ============================================================
;; FPAMVSAFE
;;
;; Startet AMVPORTAUTO nur bei exakt einem unzugeordneten
;; Mechanical-Skalierbereich.
;; ============================================================

(defun c:FPAMVSAFE
  (
    /
    dokument
    pruefung
    unzugeordnete
    unzugeordnet
    handle
    pf

    flaeche
    papierMin
    papierMax
    mittelpunkt

    layoutNummer
    layoutName

    befehlText
  )

  (vl-load-com)

  (setq dokument
    (vla-get-ActiveDocument
      (vlax-get-acad-object)
    )
  )

  ;; ----------------------------------------------------------
  ;; Pruefung mit Ausgabe
  ;; ----------------------------------------------------------

  (setq pruefung
    (FPSCALECHECK-PRUEFEN
      dokument
      T
    )
  )

  (setq unzugeordnete
    (cadddr pruefung)
  )

  ;; ----------------------------------------------------------
  ;; Nur exakt ein unzugeordneter Bereich ist erlaubt
  ;; ----------------------------------------------------------

  (cond

    ((= (length unzugeordnete) 0)

     (princ "\n")
     (princ
       "\nFPAMVSAFE wurde nicht gestartet."
     )

     (princ
       "\nEs existiert kein unzugeordneter Skalierbereich."
     )
    )


    ((> (length unzugeordnete) 1)

     (princ "\n")
     (princ
       "\nFPAMVSAFE wurde aus Sicherheitsgruenden abgebrochen."
     )

     (princ
       (strcat
         "\nUnzugeordnete Skalierbereiche: "
         (itoa
           (length unzugeordnete)
         )
       )
     )

     (princ
       "\nLoesche oder ordne die zusaetzlichen Bereiche zuerst zu."
     )
    )


    ;; ========================================================
    ;; Genau ein unzugeordneter Skalierbereich
    ;; ========================================================

    (T

     (setq unzugeordnet
       (car unzugeordnete)
     )

     (setq handle
       (car unzugeordnet)
     )

     (setq pf
       (caddr unzugeordnet)
     )

     ;; --------------------------------------------------------
     ;; Nur 1:20 akzeptieren
     ;; --------------------------------------------------------

     (if
       (not
         (and
           pf
           (equal
             pf
             20.0
             0.000001
           )
         )
       )

       (progn

         (princ "\n")
         (princ
           (strcat
             "\nFPAMVSAFE wurde abgebrochen."
           )
         )

         (princ
           (strcat
             "\nSkalierbereich "
             handle
             " ist nicht eindeutig 1:20."
           )
         )

         (if pf

           (princ
             (strcat
               "\nGefundener Mechanical-Massstab: 1:"
               (rtos pf 2 4)
             )
           )
         )
       )

       ;; ======================================================
       ;; Bereich ist 1:20
       ;; ======================================================

       (progn

         ;; ----------------------------------------------------
         ;; FPVIEWSET-Flaeche laden
         ;; ----------------------------------------------------

         (setq flaeche
           (FPSCALECHECK-FLAECHE-LADEN)
         )

         (if
           (not flaeche)

           (progn

             (princ "\n")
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
               (FPSCALECHECK-MITTELPUNKT
                 papierMin
                 papierMax
               )
             )

             ;; ------------------------------------------------
             ;; Ziel-Layout abfragen
             ;; ------------------------------------------------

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

             ;; Layout prüfen

             (if
               (not
                 (FPSCALECHECK-LAYOUT-VORHANDEN-P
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

               ;; =============================================
               ;; Sicheres AMVPORTAUTO
               ;; =============================================

               (progn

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

                 (princ "\n")
                 (FPSCALECHECK-LINIE)

                 (princ
                   "\nFPAMVSAFE STARTET AMVPORTAUTO"
                 )

                 (FPSCALECHECK-LINIE)

                 (princ
                   (strcat
                     "\nSkalierbereich: "
                     handle
                   )
                 )

                 (princ
                   "\nMassstab: 1:20"
                 )

                 (princ
                   (strcat
                     "\nZiel-Layout: "
                     layoutName
                   )
                 )

                 (princ
                   (strcat
                     "\nZielpunkt: "
                     (vl-princ-to-string
                       mittelpunkt
                     )
                   )
                 )

                 (princ
                   "\nBitte waehrend der Ausfuehrung nichts anklicken."
                 )

                 ;; Mechanical-Befehl und Zielpunkt in die
                 ;; echte Befehlszeile senden.

                 (setq befehlText
                   (strcat
                     "AMVPORTAUTO "
                     (FPSCALECHECK-PUNKT-TEXT
                       mittelpunkt
                     )
                     " "
                   )
                 )

                 (vla-SendCommand
                   dokument
                   befehlText
                 )
               )
             )
           )
         )
       )
     )
    )
  )

  (princ)
)


;; ============================================================
;; LADEMELDUNG
;; ============================================================

(princ
  "\nFPSCALECHECK und FPAMVSAFE wurden geladen."
)

(princ)