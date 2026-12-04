(vl-load-com)

;; ============================================================
;; FPSCALETEST
;;
;; Korrigierter Test fuer AutoCAD Mechanical 2025.
;;
;; FUNKTION:
;;
;; 1. Gueltigen AMSCAREA-Skalierbereich auswaehlen.
;; 2. Zwei Eckpunkte fuer einen neuen Bereich festlegen.
;; 3. Mechanical-Skalierbereich mit VLA-COPY kopieren.
;; 4. Rechteckkoordinaten der Kopie aktualisieren.
;; 5. Ausschliesslich GENIUS_GENSCREG_15 mit SetXData ersetzen.
;; 6. Andere Mechanical-XData bleiben unveraendert:
;;
;;      GENIUS_GENOBJ-N-SDF_13
;;      GENIUS_GENODEF_13
;;
;; 7. Neuer Skalierbereich bleibt auf AM_VIEWS.
;;
;; DANACH TESTEN:
;;
;; - auf ein leeres Layout wechseln
;; - AMVPORTAUTO starten
;; - Viewport absetzen
;; - pruefen, ob 1:20 erkannt wird
;;
;; Die Vorlage wird nicht veraendert.
;; ============================================================


;; ============================================================
;; EINSTELLUNGEN
;; ============================================================

(setq *FPSCALETEST-APP*
  "GENIUS_GENSCREG_15"
)

(setq *FPSCALETEST-MASSSTAB*
  20.0
)

(setq *FPSCALETEST-DISTANZFAKTOR*
  1.0
)

(setq *FPSCALETEST-FLAGS*
  2
)


;; ============================================================
;; TRENNLINIE
;; ============================================================

(defun FPSCALETEST-LINIE ()

  (princ
    "\n------------------------------------------------------------"
  )
)


;; ============================================================
;; MINIMALPUNKT
;; ============================================================

(defun FPSCALETEST-PUNKT-MIN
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

(defun FPSCALETEST-PUNKT-MAX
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
;; HANDLE LESEN
;; ============================================================

(defun FPSCALETEST-HANDLE
  (
    entity
    /
    daten
  )

  (setq daten
    (entget entity)
  )

  (cdr
    (assoc
      5
      daten
    )
  )
)


;; ============================================================
;; GESCHLOSSENE LWPOLYLINE?
;; ============================================================

(defun FPSCALETEST-GUELTIGE-POLYLINE-P
  (
    entity
    /
    daten
    typ
    flags
  )

  (setq daten
    (entget entity)
  )

  (setq typ
    (cdr
      (assoc
        0
        daten
      )
    )
  )

  (setq flags
    (cdr
      (assoc
        70
        daten
      )
    )
  )

  (and
    (= typ "LWPOLYLINE")

    flags

    (=
      1
      (logand
        flags
        1
      )
    )
  )
)


;; ============================================================
;; LAYER AM_VIEWS?
;; ============================================================

(defun FPSCALETEST-AMVIEWS-P
  (
    entity
    /
    daten
    layerName
  )

  (setq daten
    (entget entity)
  )

  (setq layerName
    (cdr
      (assoc
        8
        daten
      )
    )
  )

  (and
    layerName

    (=
      (strcase layerName)
      "AM_VIEWS"
    )
  )
)


;; ============================================================
;; XDATA-GRUPPE EINER APPID FINDEN
;; ============================================================

(defun FPSCALETEST-XDATA-GRUPPE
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
      (=
        (car eintrag)
        -3
      )

      (foreach gruppe
        (cdr eintrag)

        (if
          (and
            (listp gruppe)

            (=
              (strcase
                (car gruppe)
              )

              (strcase
                appName
              )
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
;; MECHANICAL-SKALIERBEREICH?
;; ============================================================

(defun FPSCALETEST-SKALIERBEREICH-P
  (
    entity
  )

  (if
    (FPSCALETEST-XDATA-GRUPPE
      entity
      *FPSCALETEST-APP*
    )

    T

    nil
  )
)


;; ============================================================
;; 3D-PUNKT ALS SAFEARRAY ERZEUGEN
;;
;; Wird fuer XData-Code 1011 benoetigt.
;; ============================================================

(defun FPSCALETEST-3D-SAFEARRAY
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

      (if
        (caddr punkt)

        (caddr punkt)

        0.0
      )
    )
  )

  punktArray
)


;; ============================================================
;; VARIANT MIT 3D-PUNKT ERZEUGEN
;;
;; 8197 entspricht:
;;
;; vlax-vbArray + vlax-vbDouble
;; ============================================================

(defun FPSCALETEST-3D-VARIANT
  (
    punkt
  )

  (vlax-make-variant
    (FPSCALETEST-3D-SAFEARRAY punkt)
    (+ vlax-vbArray vlax-vbDouble)
  )
)


;; ============================================================
;; RECHTECKKOORDINATEN DER LWPOLYLINE AKTUALISIEREN
;;
;; VLA-Coordinates einer LWPOLYLINE erwartet:
;;
;; x1 y1 x2 y2 x3 y3 x4 y4
;;
;; Punktreihenfolge:
;;
;; links oben
;; rechts oben
;; rechts unten
;; links unten
;; ============================================================

(defun FPSCALETEST-POLYLINE-AKTUALISIEREN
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

      ;; links oben

      (car minPunkt)
      (cadr maxPunkt)

      ;; rechts oben

      (car maxPunkt)
      (cadr maxPunkt)

      ;; rechts unten

      (car maxPunkt)
      (cadr minPunkt)

      ;; links unten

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

    (progn

      (princ
        (strcat
          "\nFehler beim Aktualisieren der Polylinie: "
          (vl-catch-all-error-message ergebnis)
        )
      )

      nil
    )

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
;; GENIUS_GENSCREG_15 PER SETXDATA SETZEN
;;
;; Es wird nur diese eine APPID ersetzt.
;;
;; Aufbau entsprechend dem echten Skalierbereich:
;;
;; 1001 = GENIUS_GENSCREG_15
;; 1040 = 20.0
;; 1040 = 1.0
;; 1011 = MIN
;; 1011 = MAX
;; 1070 = 2
;;
;; Die anderen Mechanical-XData-Anwendungen bleiben erhalten.
;; ============================================================

(defun FPSCALETEST-GENSCREG-SETZEN
  (
    objekt
    minPunkt
    maxPunkt
    /
    typArray
    wertArray
    minVariant
    maxVariant
    ergebnis
  )

  ;; APPID absichern

  (regapp
    *FPSCALETEST-APP*
  )

  ;; ----------------------------------------------------------
  ;; Datentypen
  ;;
  ;; Index 0 = 1001 APPID
  ;; Index 1 = 1040 Massstab
  ;; Index 2 = 1040 Distanzfaktor
  ;; Index 3 = 1011 Minimum
  ;; Index 4 = 1011 Maximum
  ;; Index 5 = 1070 Flags
  ;; ----------------------------------------------------------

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

  ;; 3D-Punkte als Varianten

  (setq minVariant
    (FPSCALETEST-3D-VARIANT
      minPunkt
    )
  )

  (setq maxVariant
    (FPSCALETEST-3D-VARIANT
      maxPunkt
    )
  )

  ;; ----------------------------------------------------------
  ;; Werte
  ;; ----------------------------------------------------------

  (setq wertArray
    (vlax-make-safearray
      vlax-vbVariant
      '(0 . 5)
    )
  )

  (vlax-safearray-fill
    wertArray

    (list

      ;; APPID

      (vlax-make-variant
        *FPSCALETEST-APP*
        vlax-vbString
      )

      ;; PF = 20.0

      (vlax-make-variant
        *FPSCALETEST-MASSSTAB*
        vlax-vbDouble
      )

      ;; DF = 1.0

      (vlax-make-variant
        *FPSCALETEST-DISTANZFAKTOR*
        vlax-vbDouble
      )

      ;; MIN

      minVariant

      ;; MAX

      maxVariant

      ;; FLAGS = 2

      (vlax-make-variant
        *FPSCALETEST-FLAGS*
        vlax-vbInteger
      )
    )
  )

  ;; ----------------------------------------------------------
  ;; Nur GENIUS_GENSCREG_15 ersetzen
  ;; ----------------------------------------------------------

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

  (if
    (vl-catch-all-error-p ergebnis)

    (progn

      (princ
        (strcat
          "\nFehler beim Setzen von GENIUS_GENSCREG_15: "
          (vl-catch-all-error-message ergebnis)
        )
      )

      nil
    )

    (progn

      (vla-Update objekt)

      T
    )
  )
)


;; ============================================================
;; OBJEKT KOPIEREN
;; ============================================================

(defun FPSCALETEST-KOPIEREN
  (
    quellObjekt
    /
    ergebnis
  )

  (setq ergebnis
    (vl-catch-all-apply
      'vla-Copy
      (list quellObjekt)
    )
  )

  (if
    (vl-catch-all-error-p ergebnis)

    (progn

      (princ
        (strcat
          "\nFehler beim Kopieren des Skalierbereichs: "
          (vl-catch-all-error-message ergebnis)
        )
      )

      nil
    )

    ergebnis
  )
)


;; ============================================================
;; OBJEKT SICHER LOESCHEN
;; ============================================================

(defun FPSCALETEST-LOESCHEN
  (
    objekt
  )

  (if objekt

    (vl-catch-all-apply
      'vla-Delete
      (list objekt)
    )
  )

  T
)


;; ============================================================
;; XDATA DER KOPIE AUSGEBEN
;; ============================================================

(defun FPSCALETEST-XDATA-AUSGEBEN
  (
    entity
    /
    gruppe
    eintrag
  )

  (setq gruppe
    (FPSCALETEST-XDATA-GRUPPE
      entity
      *FPSCALETEST-APP*
    )
  )

  (FPSCALETEST-LINIE)

  (princ
    "\nGENIUS_GENSCREG_15 DER KOPIE"
  )

  (FPSCALETEST-LINIE)

  (if gruppe

    (progn

      (princ
        (strcat
          "\nAPPID: "
          (car gruppe)
        )
      )

      (foreach eintrag
        (cdr gruppe)

        (princ
          (strcat
            "\n"
            (vl-princ-to-string eintrag)
          )
        )
      )
    )

    (princ
      "\nGENIUS_GENSCREG_15 wurde nicht gefunden."
    )
  )

  T
)


;; ============================================================
;; ALLE MECHANICAL-XDATA-APPIDs DER KOPIE ANZEIGEN
;;
;; Damit sehen wir, ob die anderen XData-Pakete durch VLA-COPY
;; erhalten geblieben sind.
;; ============================================================

(defun FPSCALETEST-APPIDS-AUSGEBEN
  (
    entity
    /
    daten
    eintrag
    gruppe
  )

  (FPSCALETEST-LINIE)

  (princ
    "\nXDATA-APPIDs DER KOPIE"
  )

  (FPSCALETEST-LINIE)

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
          )

          (princ
            (strcat
              "\n"
              (vl-princ-to-string
                (car gruppe)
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
;; HAUPTBEFEHL FPSCALETEST
;; ============================================================

(defun c:FPSCALETEST
  (
    /
    *error*

    quellAuswahl
    quellEntity
    quellObjekt
    quellHandle

    punkt1
    punkt2
    minPunkt
    maxPunkt

    kopieObjekt
    kopieEntity
    kopieHandle

    geometrieOK
    xdataOK
    testErfolgreich

    dokument
  )

  (vl-load-com)

  (setq kopieObjekt nil)
  (setq testErfolgreich nil)

  (setq dokument
    (vla-get-ActiveDocument
      (vlax-get-acad-object)
    )
  )

  ;; ----------------------------------------------------------
  ;; Fehlerbehandlung
  ;; ----------------------------------------------------------

  (defun *error*
    (
      meldung
    )

    ;; Unvollständige Kopie bei Fehler entfernen

    (if
      (and
        kopieObjekt
        (not testErfolgreich)
      )

      (FPSCALETEST-LOESCHEN
        kopieObjekt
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
          "\nFehler in FPSCALETEST: "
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
  (princ "\n                    FPSCALETEST")
  (princ "\n============================================================")

  (princ
    "\nGueltigen manuell erzeugten Skalierbereich waehlen."
  )

  (princ
    "\nDie gewaehlte Vorlage bleibt unveraendert."
  )


  ;; ----------------------------------------------------------
  ;; Vorlage auswählen
  ;; ----------------------------------------------------------

  (setq quellAuswahl
    (entsel
      "\nMechanical-Skalierbereich waehlen: "
    )
  )

  (if
    (not quellAuswahl)

    (princ
      "\nKeine Auswahl."
    )

    (progn

      (setq quellEntity
        (car quellAuswahl)
      )

      (setq quellObjekt
        (vlax-ename->vla-object
          quellEntity
        )
      )

      (setq quellHandle
        (FPSCALETEST-HANDLE
          quellEntity
        )
      )


      ;; ------------------------------------------------------
      ;; Vorlage prüfen
      ;; ------------------------------------------------------

      (cond

        ((not
           (FPSCALETEST-GUELTIGE-POLYLINE-P
             quellEntity
           )
         )

         (princ
           "\nDas Objekt ist keine geschlossene LWPOLYLINE."
         )
        )


        ((not
           (FPSCALETEST-AMVIEWS-P
             quellEntity
           )
         )

         (princ
           "\nDas Objekt liegt nicht auf AM_VIEWS."
         )
        )


        ((not
           (FPSCALETEST-SKALIERBEREICH-P
             quellEntity
           )
         )

         (princ
           "\nGENIUS_GENSCREG_15 wurde nicht gefunden."
         )
        )


        ;; ====================================================
        ;; Vorlage gültig
        ;; ====================================================

        (T

         (princ
           (strcat
             "\nVorlage erkannt. Handle: "
             quellHandle
           )
         )

         ;; Neue Eckpunkte

         (setq punkt1
           (getpoint
             "\nErste Ecke des neuen Skalierbereichs: "
           )
         )

         (if punkt1

           (setq punkt2
             (getcorner
               punkt1
               "\nEntgegengesetzte Ecke des neuen Skalierbereichs: "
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
             "\nFPSCALETEST wurde abgebrochen."
           )

           (progn

             (setq minPunkt
               (FPSCALETEST-PUNKT-MIN
                 punkt1
                 punkt2
               )
             )

             (setq maxPunkt
               (FPSCALETEST-PUNKT-MAX
                 punkt1
                 punkt2
               )
             )


             ;; Nullfläche verhindern

             (if
               (or
                 (equal
                   (car minPunkt)
                   (car maxPunkt)
                   1e-9
                 )

                 (equal
                   (cadr minPunkt)
                   (cadr maxPunkt)
                   1e-9
                 )
               )

               (princ
                 "\nDer neue Skalierbereich hat keine gueltige Flaeche."
               )

               ;; =============================================
               ;; Skalierbereich kopieren
               ;; =============================================

               (progn

                 (setq kopieObjekt
                   (FPSCALETEST-KOPIEREN
                     quellObjekt
                   )
                 )

                 (if
                   (not kopieObjekt)

                   (princ
                     "\nDer Skalierbereich konnte nicht kopiert werden."
                   )

                   (progn

                     (setq kopieEntity
                       (vlax-vla-object->ename
                         kopieObjekt
                       )
                     )

                     (setq kopieHandle
                       (FPSCALETEST-HANDLE
                         kopieEntity
                       )
                     )

                     ;; Geometrie aktualisieren

                     (setq geometrieOK
                       (FPSCALETEST-POLYLINE-AKTUALISIEREN
                         kopieObjekt
                         minPunkt
                         maxPunkt
                       )
                     )

                     ;; Nur GENIUS_GENSCREG_15 ersetzen

                     (setq xdataOK
                       (FPSCALETEST-GENSCREG-SETZEN
                         kopieObjekt
                         minPunkt
                         maxPunkt
                       )
                     )

                     ;; Ergebnis

                     (if
                       (and
                         geometrieOK
                         xdataOK
                       )

                       (progn

                         (setq testErfolgreich T)

                         (vla-Regen
                           dokument
                           1
                         )

                         (FPSCALETEST-LINIE)

                         (princ
                           "\nNEUER MECHANICAL-SKALIERBEREICH ERZEUGT"
                         )

                         (FPSCALETEST-LINIE)

                         (princ
                           (strcat
                             "\nVorlagen-Handle: "
                             quellHandle
                           )
                         )

                         (princ
                           (strcat
                             "\nNeues Handle: "
                             kopieHandle
                           )
                         )

                         (princ
                           "\nLayer: AM_VIEWS"
                         )

                         (princ
                           "\nMechanical-Massstab: 1:20"
                         )

                         (princ
                           (strcat
                             "\nMIN: "
                             (vl-princ-to-string
                               minPunkt
                             )
                           )
                         )

                         (princ
                           (strcat
                             "\nMAX: "
                             (vl-princ-to-string
                               maxPunkt
                             )
                           )
                         )

                         ;; Diagnose

                         (FPSCALETEST-XDATA-AUSGEBEN
                           kopieEntity
                         )

                         (FPSCALETEST-APPIDS-AUSGEBEN
                           kopieEntity
                         )

                         (FPSCALETEST-LINIE)

                         (princ
                           "\nNAECHSTER TEST:"
                         )

                         (FPSCALETEST-LINIE)

                         (princ
                           "\n1. Auf ein leeres Layout wechseln."
                         )

                         (princ
                           "\n2. AMVPORTAUTO starten."
                         )

                         (princ
                           "\n3. Zielposition auf dem Blatt angeben."
                         )

                         (princ
                           "\n4. Pruefen, ob ein Viewport 1:20 entsteht."
                         )

                         (princ
                           "\n5. Pruefen, ob der Viewport auf AM_VIEWS liegt."
                         )

                         (princ
                           "\n6. Optional FPVPORTINFO auf dem neuen Viewport."
                         )

                         (FPSCALETEST-LINIE)
                       )

                       ;; Fehler

                       (progn

                         (FPSCALETEST-LOESCHEN
                           kopieObjekt
                         )

                         (setq kopieObjekt nil)

                         (princ "\n")
                         (princ
                           "\nDie unvollstaendige Kopie wurde geloescht."
                         )

                         (princ
                           (strcat
                             "\nGeometrie: "
                             (if geometrieOK "OK" "FEHLER")
                           )
                         )

                         (princ
                           (strcat
                             "\nGENIUS_GENSCREG_15: "
                             (if xdataOK "OK" "FEHLER")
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

  (princ)
)


;; ============================================================
;; LADEMELDUNG
;; ============================================================

(princ
  "\nFPSCALETEST wurde geladen."
)

(princ)
