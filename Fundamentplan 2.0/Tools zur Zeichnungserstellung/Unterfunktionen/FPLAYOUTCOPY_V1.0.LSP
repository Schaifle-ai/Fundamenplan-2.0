;; ============================================================
;; FPLAYOUTCOPY
;;
;; Erstellt weitere Layoutseiten innerhalb der aktuell
;; geöffneten DWG.
;;
;; Unterschied zu FPLAYOUT:
;;
;; FPLAYOUT:
;;   Master = Layout1 aus externer Master-DWG
;;
;; FPLAYOUTCOPY:
;;   Master = Layout1 aus der aktuell geöffneten DWG
;;
;; Verhalten:
;;
;; - aktuell aktive DWG ist Master und Slave
;; - Layout1 dient immer als lokale Masterseite
;; - vorhandene leere Layouts werden zuerst befüllt
;; - danach wird die nächste freie Layoutnummer erzeugt
;; - Layoutnamen bleiben ohne Leerzeichen
;; - GROB_SCALE wird pro neuer Seite individuell abgefragt
;; - bei Beenden werden GROB_SHEET_NO und GROB_SHEET_MAX
;;   auf allen befüllten Layouts aktualisiert
;; - bestehende GROB_SCALE-Werte bleiben erhalten
;; - Viewports werden nicht kopiert
;; - nur die bereits freigegebenen Standardobjekte werden kopiert
;;
;; Voraussetzungen:
;;
;; - Die aktuelle DWG besitzt ein fertig eingerichtetes Layout1.
;; - Die bestehende FPLAYOUT-LISP muss geladen sein.
;; ============================================================


;; ============================================================
;; LOKALES LAYOUT1 PRUEFEN
;;
;; Layout1 muss:
;;
;; - vorhanden sein
;; - befüllt sein
;;
;; Ein leeres Layout1 kann nicht als Master verwendet werden.
;; ============================================================

(defun FPLAYOUTCOPY-MASTER-PRUEFEN
  (
    dokument
  )

  (cond

    ;; Layout1 fehlt

    ((not
       (FPLAYOUT-LAYOUT-VORHANDEN-P
         dokument
         "Layout1"
       )
     )

     (princ "\n")
     (princ "\nLayout1 wurde in der aktuellen DWG nicht gefunden.")

     nil
    )


    ;; Layout1 ist leer

    ((FPLAYOUT-LAYOUT-LEER-P
       dokument
       "Layout1"
     )

     (princ "\n")
     (princ "\nLayout1 ist noch leer.")
     (princ "\nLayout1 muss zuerst vollständig eingerichtet werden.")

     nil
    )


    ;; Layout1 ist verwendbar

    (T
     T
    )
  )
)


;; ============================================================
;; EINE LOKALE SEITE AUS LAYOUT1 ERSTELLEN
;;
;; Die Quelle und das Ziel befinden sich in derselben DWG.
;; ============================================================

(defun FPLAYOUTCOPY-EINE-SEITE
  (
    /
    acadObjekt
    dokument
    masterLayout
    zielInfo
    zielLayout
    zielName
    vorhandenesLayout
    objekteOK
  )

  ;; ----------------------------------------------------------
  ;; Aktuelles AutoCAD-Dokument ermitteln
  ;;
  ;; WICHTIG:
  ;; Die Variable heißt acadObjekt und nicht acad.
  ;; ACAD ist ein geschütztes AutoLISP-Symbol.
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
  ;; Lokales Layout1 prüfen
  ;; ----------------------------------------------------------

  (if
    (not
      (FPLAYOUTCOPY-MASTER-PRUEFEN
        dokument
      )
    )

    nil

    (progn

      ;; ------------------------------------------------------
      ;; Layout1 als Masterlayout abrufen
      ;; ------------------------------------------------------

      (setq masterLayout
        (FPLAYOUT-LAYOUT-OBJEKT
          dokument
          "Layout1"
        )
      )


      ;; ------------------------------------------------------
      ;; Ziel bestimmen
      ;;
      ;; Priorität:
      ;; 1. vorhandenes leeres Layout
      ;; 2. neues Layout
      ;; ------------------------------------------------------

      (setq zielInfo
        (FPLAYOUT-ZIELLAYOUT-BESTIMMEN
          dokument
        )
      )

      (setq zielLayout
        (car zielInfo)
      )

      (setq zielName
        (cadr zielInfo)
      )

      (setq vorhandenesLayout
        (caddr zielInfo)
      )


      ;; ------------------------------------------------------
      ;; Sicherheitsprüfung
      ;;
      ;; Layout1 selbst darf niemals Ziel sein.
      ;; ------------------------------------------------------

      (if
        (= (strcase zielName) "LAYOUT1")

        (progn

          (princ "\n")
          (princ
            "\nLayout1 darf nicht überschrieben werden."
          )

          nil
        )

        (progn

          ;; --------------------------------------------------
          ;; Status
          ;; --------------------------------------------------

          (princ "\n")
          (princ "\n==============================")
          (princ "\n        FPLAYOUTCOPY")
          (princ "\n==============================")

          (princ
            (strcat
              "\nDWG: "
              (vla-get-Name dokument)
            )
          )

          (princ "\nLokale Masterseite: Layout1")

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


          ;; --------------------------------------------------
          ;; Ziel muss vorhanden sein
          ;; --------------------------------------------------

          (if
            (not zielLayout)

            (progn

              (princ "\n")
              (princ
                "\nDas Ziellayout konnte nicht vorbereitet werden."
              )

              nil
            )

            (progn

              ;; ----------------------------------------------
              ;; Plot- und Seiteneinstellungen aus dem lokalen
              ;; Layout1 übernehmen.
              ;; ----------------------------------------------

              (FPLAYOUT-PLOT-EINSTELLUNGEN-KOPIEREN
                masterLayout
                zielLayout
              )


              ;; ----------------------------------------------
              ;; Freigegebene Papierbereichsobjekte kopieren.
              ;;
              ;; Quelle und Ziel befinden sich im selben
              ;; Dokument.
              ;; ----------------------------------------------

              (setq objekteOK
                (FPLAYOUT-OBJEKTE-KOPIEREN
                  dokument
                  masterLayout
                  zielLayout
                )
              )


              ;; ----------------------------------------------
              ;; Kopieren erfolgreich
              ;; ----------------------------------------------

              (if
                objekteOK

                (progn

                  ;; Papierbereich aktivieren

                  (setvar
                    "TILEMODE"
                    0
                  )

                  ;; Neue Seite aktivieren

                  (setvar
                    "CTAB"
                    zielName
                  )

                  ;; Anzeige aktualisieren

                  (vla-Regen
                    dokument
                    1
                  )

                  (princ "\n")

                  (princ
                    (strcat
                      "\n"
                      zielName
                      " wurde aus dem lokalen Layout1 erstellt."
                    )
                  )


                  ;; ------------------------------------------
                  ;; Maßstab nur für die neue Seite abfragen.
                  ;;
                  ;; Bestehende Layouts werden nicht verändert.
                  ;; ------------------------------------------

                  (FPLAYOUT-MASSSTAB-SETZEN
                    dokument
                    zielName
                  )


                  ;; ------------------------------------------
                  ;; Layoutname und Dokument zurückgeben
                  ;; ------------------------------------------

                  (list
                    zielName
                    dokument
                  )
                )


                ;; --------------------------------------------
                ;; Fehler beim Kopieren
                ;; --------------------------------------------

                (progn

                  (princ "\n")

                  (princ
                    (strcat
                      "\n"
                      zielName
                      " konnte nicht vollständig aus Layout1"
                      " erstellt werden."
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


;; ============================================================
;; HAUPTBEFEHL FPLAYOUTCOPY
;; ============================================================

(defun c:FPLAYOUTCOPY
  (
    /
    *error*
    alterCmdEcho
    weiter
    ergebnis
    dokument
  )

  (vl-load-com)

  ;; ----------------------------------------------------------
  ;; CMDECHO sichern
  ;; ----------------------------------------------------------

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
          "\nFehler in FPLAYOUTCOPY: "
          meldung
        )
      )
    )

    (princ)
  )


  ;; ----------------------------------------------------------
  ;; Start
  ;; ----------------------------------------------------------

  (setvar
    "CMDECHO"
    0
  )

  (princ "\n")
  (princ "\n==============================")
  (princ "\n        FPLAYOUTCOPY")
  (princ "\n==============================")

  (princ "\n")
  (princ "\nLokale Masterseite: Layout1")
  (princ "\nMaster und Slave: aktuell aktive DWG")
  (princ "\n")
  (princ "\nPro neuer Seite wird GROB_SCALE individuell gesetzt.")
  (princ "\nGROB_SHEET_NO und GROB_SHEET_MAX folgen beim Beenden.")


  ;; ----------------------------------------------------------
  ;; Aktuelles Dokument für die Vorprüfung
  ;; ----------------------------------------------------------

  (setq dokument
    (vla-get-ActiveDocument
      (vlax-get-acad-object)
    )
  )


  ;; ----------------------------------------------------------
  ;; Nur starten, wenn Layout1 als Master geeignet ist
  ;; ----------------------------------------------------------

  (if
    (FPLAYOUTCOPY-MASTER-PRUEFEN
      dokument
    )

    (progn

      (setq weiter T)

      ;; ------------------------------------------------------
      ;; Hauptschleife
      ;; ------------------------------------------------------

      (while weiter

        ;; Neue Seite aus lokalem Layout1 erstellen

        (setq ergebnis
          (FPLAYOUTCOPY-EINE-SEITE)
        )

        (if
          ergebnis

          (progn

            ;; Aktuelles Dokument aus Rückgabe

            (setq dokument
              (cadr ergebnis)
            )


            ;; ----------------------------------------------
            ;; Nächste Seite oder Beenden
            ;; ----------------------------------------------

            (if
              (=
                (FPLAYOUT-WEITER)
                1
              )

              ;; Nächste Seite

              (setq weiter T)

              ;; Beenden

              (progn

                ;; ------------------------------------------
                ;; Blattnummern und Gesamtseitenzahl
                ;; auf allen befüllten Layouts aktualisieren.
                ;;
                ;; Bestehende GROB_SCALE-Werte bleiben
                ;; vollständig erhalten.
                ;; ------------------------------------------

                (FPLAYOUT-ALLE-SEITEN-AKTUALISIEREN
                  dokument
                )

                (setq weiter nil)
              )
            )
          )

          ;; Fehler

          (setq weiter nil)
        )
      )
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
  (princ "\n     FPLAYOUTCOPY beendet")
  (princ "\n==============================")

  (princ)
)


;; ============================================================
;; LADEMELDUNG
;; ============================================================

(princ
  "\nFPLAYOUTCOPY wurde geladen."
)

(princ)