(vl-load-com)

;; ============================================================
;; FPSCALETEST
;;
;; TESTBEFEHL FUER AUTOCAD MECHANICAL 2025
;;
;; Zweck:
;;
;; Einen vorhandenen, gueltigen Mechanical-Skalierbereich
;; als Vorlage verwenden und daraus einen neuen rechteckigen
;; Skalierbereich erzeugen.
;;
;; Der Befehl:
;;
;; 1. laesst einen vorhandenen AMSCAREA-Skalierbereich waehlen
;; 2. prueft die Mechanical-XData GENIUS_GENSCREG_15
;; 3. fragt zwei neue Eckpunkte ab
;; 4. kopiert den ausgewaehlten Skalierbereich
;; 5. aktualisiert die Polylinienpunkte
;; 6. aktualisiert die Mechanical-XData
;; 7. setzt den Mechanical-Massstab auf 20.0
;; 8. setzt den zweiten Faktor auf 1.0
;; 9. behaelt die restlichen Mechanical-XData
;; 10. gibt das neue Handle aus
;;
;; Danach manuell testen:
;;
;; 1. Auf das gewuenschte Layout wechseln, z.B. Layout3
;; 2. AMVPORTAUTO starten
;; 3. Zielposition auf dem Layout angeben
;; 4. pruefen, ob Mechanical aus dem geklonten Skalierbereich
;;    ein korrektes Ansichtsfenster 1:20 erzeugt
;;
;; WICHTIG:
;;
;; Der Quell-Skalierbereich wird nicht veraendert.
;;
;; Falls ein Fehler entsteht, wird die neu erzeugte Kopie
;; nach Moeglichkeit wieder geloescht.
;; ============================================================


;; ============================================================
;; KONSTANTEN
;; ============================================================

(setq *FPSCALETEST-APP*
  "GENIUS_GENSCREG_15"
)

(setq *FPSCALETEST-MASSSTAB*
  20.0
)

(setq *FPSCALETEST-DF*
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
;; HANDLE EINES OBJEKTS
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
;; OBJEKTTYP PRUEFEN
;;
;; Der manuell erzeugte Skalierbereich wurde bei deinem Test
;; als geschlossene LWPOLYLINE auf AM_VIEWS erkannt.
;; ============================================================

(defun FPSCALETEST-GUELTIGE-POLYLINE-P
  (
    entity
    /
    daten
    typ
    geschlossen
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

  (setq geschlossen
    (cdr
      (assoc
        70
        daten
      )
    )
  )

  (and
    (= typ "LWPOLYLINE")

    geschlossen

    (=
      1
      (logand
        geschlossen
        1
      )
    )
  )
)


;; ============================================================
;; LAYER PRUEFEN
;;
;; Mechanical verwendet bei deinem Skalierbereich:
;;
;; AM_VIEWS
;;
;; Beim Vergleich wird Gross-/Kleinschreibung ignoriert.
;; ============================================================

(defun FPSCALETEST-AMVIEWS-P
  (
    entity
    /
    daten
    layer
  )

  (setq daten
    (entget entity)
  )

  (setq layer
    (cdr
      (assoc
        8
        daten
      )
    )
  )

  (and
    layer

    (=
      (strcase layer)
      "AM_VIEWS"
    )
  )
)


;; ============================================================
;; XDATA-EINTRAG FUER APPID SUCHEN
;;
;; entget mit '("*") liefert die XData als:
;;
;; (-3
;;   (
;;     GENIUS_GENSCREG_15
;;     ...
;;   )
;; )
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
      (and
        (=
          (car eintrag)
          -3
        )

        (listp
          (cdr eintrag)
        )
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
;; PRUEFEN, OB ES EIN MECHANICAL-SKALIERBEREICH IST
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
;; LWPOLYLINE-PUNKTE ERSETZEN
;;
;; Punktreihenfolge entsprechend dem ausgelesenen
;; Mechanical-Skalierbereich:
;;
;; 1. links oben
;; 2. rechts oben
;; 3. rechts unten
;; 4. links unten
;;
;; Die bestehende Entity wird erhalten.
;; Nur die 10er-DXF-Gruppen werden ausgetauscht.
;; ============================================================

(defun FPSCALETEST-POLYLINE-AKTUALISIEREN
  (
    entity
    minPunkt
    maxPunkt
    /
    daten
    neueDaten
    eintrag
    punktIndex
    neuePunkte
  )

  (setq daten
    (entget
      entity
    )
  )

  (setq neuePunkte
    (list

      ;; links oben

      (list
        (car minPunkt)
        (cadr maxPunkt)
      )

      ;; rechts oben

      (list
        (car maxPunkt)
        (cadr maxPunkt)
      )

      ;; rechts unten

      (list
        (car maxPunkt)
        (cadr minPunkt)
      )

      ;; links unten

      (list
        (car minPunkt)
        (cadr minPunkt)
      )
    )
  )

  (setq neueDaten nil)
  (setq punktIndex 0)

  (foreach eintrag
    daten

    (if
      (and
        (=
          (car eintrag)
          10
        )

        (< punktIndex 4)
      )

      (progn

        (setq neueDaten
          (append
            neueDaten

            (list
              (cons
                10
                (nth
                  punktIndex
                  neuePunkte
                )
              )
            )
          )
        )

        (setq punktIndex
          (1+ punktIndex)
        )
      )

      (setq neueDaten
        (append
          neueDaten
          (list eintrag)
        )
      )
    )
  )

  (if
    (=
      punktIndex
      4
    )

    (progn

      (if
        (entmod neueDaten)

        (progn

          (entupd entity)
          T
        )

        nil
      )
    )

    nil
  )
)


;; ============================================================
;; MECHANICAL-XDATA GENIUS_GENSCREG_15 ERZEUGEN
;;
;; Struktur entsprechend deinem ausgelesenen Skalierbereich:
;;
;; GENIUS_GENSCREG_15
;;   1040 = 20.0
;;   1040 = 1.0
;;   1011 = Minimum
;;   1011 = Maximum
;;   1070 = 2
;;
;; Im Viewport wurde spaeter eine beschriftete Variante mit:
;;
;; PF, DF, MIN, MAX, FLAGS, SDF
;;
;; gefunden.
;;
;; Der ausgewaehlte Modellbereich selbst hatte jedoch die
;; kompakte Struktur ohne PF/DF/MIN/MAX-Schluessel.
;; Genau diese bestaetigte Modellbereichsstruktur wird hier
;; fuer den Test geschrieben.
;; ============================================================

(defun FPSCALETEST-SCALEREG-XDATA
  (
    minPunkt
    maxPunkt
  )

  (list
    -3

    (list

      *FPSCALETEST-APP*

      (cons
        1040
        *FPSCALETEST-MASSSTAB*
      )

      (cons
        1040
        *FPSCALETEST-DF*
      )

      (list
        1011
        (car minPunkt)
        (cadr minPunkt)
        0.0
      )

      (list
        1011
        (car maxPunkt)
        (cadr maxPunkt)
        0.0
      )

      (cons
        1070
        *FPSCALETEST-FLAGS*
      )
    )
  )
)


;; ============================================================
;; NUR GENIUS_GENSCREG_15 IN ENTGET-LISTE ERSETZEN
;;
;; Alle anderen XData-Pakete der kopierten Vorlage bleiben
;; erhalten:
;;
;; GENIUS_GENOBJ-N-SDF_13
;; GENIUS_GENODEF_13
;; ============================================================

(defun FPSCALETEST-GENSCREG-ERSETZEN
  (
    entity
    minPunkt
    maxPunkt
    /
    daten
    neueDaten
    eintrag
    gruppen
    gruppe
    neueGruppen
    gefunden
  )

  (setq daten
    (entget
      entity
      '("*")
    )
  )

  (setq neueDaten nil)
  (setq gefunden nil)

  (foreach eintrag
    daten

    (if
      (=
        (car eintrag)
        -3
      )

      (progn

        (setq gruppen
          (cdr eintrag)
        )

        (setq neueGruppen nil)

        (foreach gruppe
          gruppen

          (if
            (and
              (listp gruppe)

              (=
                (strcase
                  (car gruppe)
                )

                (strcase
                  *FPSCALETEST-APP*
                )
              )
            )

            (progn

              (setq neueGruppen
                (append
                  neueGruppen

                  (list
                    (cdr
                      (FPSCALETEST-SCALEREG-XDATA
                        minPunkt
                        maxPunkt
                      )
                    )
                  )
                )
              )

              (setq gefunden T)
            )

            (setq neueGruppen
              (append
                neueGruppen
                (list gruppe)
              )
            )
          )
        )

        (setq neueDaten
          (append
            neueDaten

            (list
              (cons
                -3
                neueGruppen
              )
            )
          )
        )
      )

      (setq neueDaten
        (append
          neueDaten
          (list eintrag)
        )
      )
    )
  )

  ;; Falls die XData-Gruppe wider Erwarten nicht vorhanden ist,
  ;; wird sie zusätzlich angehängt.

  (if
    (not gefunden)

    (setq neueDaten
      (append
        neueDaten

        (list
          (FPSCALETEST-SCALEREG-XDATA
            minPunkt
            maxPunkt
          )
        )
      )
    )
  )

  (if
    (entmod neueDaten)

    (progn

      (entupd entity)
      T
    )

    nil
  )
)


;; ============================================================
;; SICHERE VLA-KOPIE ERZEUGEN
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

    nil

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
;; XDATA-KURZINFO AUSGEBEN
;; ============================================================

(defun FPSCALETEST-XDATA-INFO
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
    "\nNEUE GENIUS_GENSCREG_15-XDATA"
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
            (vl-princ-to-string
              eintrag
            )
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

    polylineOK
    xdataOK
    testErfolgreich
  )

  (vl-load-com)

  (setq kopieObjekt nil)
  (setq testErfolgreich nil)

  ;; ----------------------------------------------------------
  ;; Fehlerbehandlung
  ;; ----------------------------------------------------------

  (defun *error*
    (
      meldung
    )

    ;; Bei einem echten Fehler die unvollständige Kopie
    ;; wieder entfernen.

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
    "\nVorhandenen gueltigen Mechanical-Skalierbereich waehlen."
  )

  (princ
    "\nDie Vorlage wird nicht veraendert."
  )


  ;; ----------------------------------------------------------
  ;; Quell-Skalierbereich wählen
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
      ;; Quellobjekt prüfen
      ;; ------------------------------------------------------

      (cond

        ;; Keine geschlossene LWPOLYLINE

        ((not
           (FPSCALETEST-GUELTIGE-POLYLINE-P
             quellEntity
           )
         )

         (princ "\n")
         (princ
           "\nDas ausgewaehlte Objekt ist keine geschlossene LWPOLYLINE."
         )

         (princ
           "\nBitte den Rahmen eines AMSCAREA-Skalierbereichs waehlen."
         )
        )


        ;; Falscher Layer

        ((not
           (FPSCALETEST-AMVIEWS-P
             quellEntity
           )
         )

         (princ "\n")
         (princ
           "\nDas ausgewaehlte Objekt liegt nicht auf AM_VIEWS."
         )

         (princ
           "\nBitte einen echten Mechanical-Skalierbereich waehlen."
         )
        )


        ;; Keine Mechanical Scale-Region-XData

        ((not
           (FPSCALETEST-SKALIERBEREICH-P
             quellEntity
           )
         )

         (princ "\n")
         (princ
           "\nGENIUS_GENSCREG_15 wurde nicht gefunden."
         )

         (princ
           "\nDas Objekt ist kein erkannter Mechanical-Skalierbereich."
         )
        )


        ;; ====================================================
        ;; QUELLE IST GUELTIG
        ;; ====================================================

        (T

         (princ
           (strcat
             "\nVorlage erkannt. Handle: "
             quellHandle
           )
         )


         ;; ----------------------------------------------------
         ;; Neue Rechteckpunkte wählen
         ;; ----------------------------------------------------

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


             ;; ------------------------------------------------
             ;; Nullbreite / Nullhöhe verhindern
             ;; ------------------------------------------------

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
               ;; KOPIE ERZEUGEN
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


                     ;; ----------------------------------------
                     ;; Polyliniengeometrie aktualisieren
                     ;; ----------------------------------------

                     (setq polylineOK
                       (FPSCALETEST-POLYLINE-AKTUALISIEREN
                         kopieEntity
                         minPunkt
                         maxPunkt
                       )
                     )


                     ;; ----------------------------------------
                     ;; Mechanical-XData aktualisieren
                     ;; ----------------------------------------

                     (setq xdataOK
                       (FPSCALETEST-GENSCREG-ERSETZEN
                         kopieEntity
                         minPunkt
                         maxPunkt
                       )
                     )


                     ;; ----------------------------------------
                     ;; Ergebnis prüfen
                     ;; ----------------------------------------

                     (if
                       (and
                         polylineOK
                         xdataOK
                       )

                       (progn

                         (setq testErfolgreich T)

                         (vla-Regen
                           (vla-get-ActiveDocument
                             (vlax-get-acad-object)
                           )
                           1
                         )

                         (FPSCALETEST-LINIE)

                         (princ
                           "\nNEUER SKALIERBEREICH ERZEUGT"
                         )

                         (FPSCALETEST-LINIE)

                         (princ
                           (strcat
                             "\nQuell-Handle: "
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
                           (strcat
                             "\nMassstab: 1:"
                             (rtos
                               *FPSCALETEST-MASSSTAB*
                               2
                               0
                             )
                           )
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

                         (princ
                           "\nLayer: AM_VIEWS"
                         )

                         (FPSCALETEST-XDATA-INFO
                           kopieEntity
                         )

                         (FPSCALETEST-LINIE)

                         (princ
                           "\nNAECHSTER MANUELLER TEST:"
                         )

                         (FPSCALETEST-LINIE)

                         (princ
                           "\n1. Auf ein leeres Ziel-Layout wechseln."
                         )

                         (princ
                           "\n2. AMVPORTAUTO starten."
                         )

                         (princ
                           "\n3. Zielposition des Viewports angeben."
                         )

                         (princ
                           "\n4. Pruefen, ob Mechanical den neuen"
                         )

                         (princ
                           "\n   Skalierbereich korrekt als 1:20 erkennt."
                         )

                         (princ
                           "\n5. Pruefen, ob der Viewport auf AM_VIEWS liegt."
                         )

                         (FPSCALETEST-LINIE)
                       )

                       ;; Fehler bei Geometrie oder XData

                       (progn

                         (FPSCALETEST-LOESCHEN
                           kopieObjekt
                         )

                         (setq kopieObjekt nil)

                         (princ "\n")
                         (princ
                           "\nDer Test-Skalierbereich konnte nicht vollstaendig"
                         )

                         (princ
                           "\naktualisiert werden und wurde wieder geloescht."
                         )

                         (princ
                           (strcat
                             "\nPolyliniengeometrie: "
                             (if polylineOK "OK" "FEHLER")
                           )
                         )

                         (princ
                           (strcat
                             "\nMechanical-XData: "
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