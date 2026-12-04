;;; ============================================================
;;; LGBLOCK V1.3
;;; Altes Fundamentplankonzept
;;;
;;; Hauptmenue:
;;; 1 = Block erzeugen
;;; 2 = Blockeinstellung
;;;
;;; BLOCK ERZEUGEN:
;;; - Bereich markieren
;;; - vorhandene LG65-Layer anzeigen
;;; - Layer per Zahl auswaehlen
;;; - gespeicherte Blockeinstellung an Layernamen anhaengen
;;; - vorgeschlagenen Blocknamen im Dialog anzeigen
;;; - Basispunkt waehlen
;;; - Blockdefinition erzeugen
;;; - Blockreferenz wieder am Basispunkt einsetzen
;;; - Blockreferenz auf ausgewaehlten Layer legen
;;;
;;; BLOCKEINSTELLUNG:
;;; - projektbezogene Zusatzbezeichnung in der DWG speichern
;;; - Beispiel: FP-GM7258_01-1245
;;;
;;; Ergebnisbeispiel:
;;; LG65_Bandende_FP-GM7258_01-1245
;;;
;;; Sonderregel:
;;; Bei LG65_Bandende werden LG65_Bandende und AM_7
;;; gemeinsam in die Blockdefinition aufgenommen.
;;; Die Blockreferenz liegt auf LG65_Bandende.
;;;
;;; Bei 0 = ALLE:
;;; Blockname:  LG65_GESAMT_<Einstellung>
;;; Blocklayer: LG65_GESAMT
;;;
;;; Einstellungsspeicher:
;;; Named Object Dictionary der aktuellen DWG
;;; Dictionary: LGBLOCK_SETTINGS
;;; XRECORD:    SUFFIX
;;; ============================================================

(vl-load-com)


;;; ============================================================
;;; ALLGEMEINE HILFSFUNKTIONEN
;;; ============================================================

(defun LGBLOCK-Trim (text)

  (if text
    (vl-string-trim " \t\r\n" text)
    ""
  )
)


(defun LGBLOCK-LayerInListe
  (layerName layerListe / gefunden)

  (setq gefunden nil)

  (foreach eintrag layerListe

    (if
      (= (strcase eintrag) (strcase layerName))

      (setq gefunden T)
    )
  )

  gefunden
)


(defun LGBLOCK-BandendeVorhanden
  (layerListe / gefunden)

  (setq gefunden nil)

  (foreach eintrag layerListe

    (if
      (= (strcase eintrag) "LG65_BANDENDE")

      (setq gefunden T)
    )
  )

  gefunden
)


;;; ============================================================
;;; LAYER-HILFSFUNKTIONEN
;;; ============================================================

(defun LGBLOCK-EnsureLayer
  (layerName / acadObj doc layers ergebnis)

  (setq ergebnis nil)

  (if
    (and
      layerName
      (/= layerName "")
    )

    (progn

      (if
        (tblsearch "LAYER" layerName)

        (setq ergebnis T)

        (progn

          (setq acadObj
            (vlax-get-acad-object)
          )

          (setq doc
            (vla-get-ActiveDocument acadObj)
          )

          (setq layers
            (vla-get-Layers doc)
          )

          (if
            (not
              (vl-catch-all-error-p
                (vl-catch-all-apply
                  'vla-Add
                  (list layers layerName)
                )
              )
            )

            (setq ergebnis T)
          )
        )
      )
    )
  )

  ergebnis
)


;;; ============================================================
;;; DWG-EINSTELLUNG LESEN UND SPEICHERN
;;; ============================================================

(defun LGBLOCK-GetDictionary
  (/ nod daten)

  (setq nod
    (namedobjdict)
  )

  (setq daten
    (dictsearch nod "LGBLOCK_SETTINGS")
  )

  (if daten
    (cdr (assoc -1 daten))
    nil
  )
)


(defun LGBLOCK-EnsureDictionary
  (/ nod dictEntitaet)

  (setq nod
    (namedobjdict)
  )

  (setq dictEntitaet
    (LGBLOCK-GetDictionary)
  )

  (if
    (null dictEntitaet)

    (progn

      (setq dictEntitaet
        (entmakex
          '(
            (0 . "DICTIONARY")
            (100 . "AcDbDictionary")
            (281 . 1)
           )
        )
      )

      (if dictEntitaet
        (dictadd
          nod
          "LGBLOCK_SETTINGS"
          dictEntitaet
        )
      )
    )
  )

  dictEntitaet
)


(defun LGBLOCK-GetSuffix
  (/ dictEntitaet xrecordDaten suffix)

  (setq suffix "")

  (setq dictEntitaet
    (LGBLOCK-GetDictionary)
  )

  (if dictEntitaet
    (progn

      (setq xrecordDaten
        (dictsearch
          dictEntitaet
          "SUFFIX"
        )
      )

      (if
        (and
          xrecordDaten
          (assoc 1 xrecordDaten)
        )

        (setq suffix
          (cdr
            (assoc 1 xrecordDaten)
          )
        )
      )
    )
  )

  suffix
)


(defun LGBLOCK-SaveSuffix
  (suffix / dictEntitaet alterEintrag xrecord)

  (setq dictEntitaet
    (LGBLOCK-EnsureDictionary)
  )

  (if dictEntitaet
    (progn

      (setq alterEintrag
        (dictsearch
          dictEntitaet
          "SUFFIX"
        )
      )

      (if alterEintrag
        (dictremove
          dictEntitaet
          "SUFFIX"
        )
      )

      (setq xrecord
        (entmakex
          (list
            '(0 . "XRECORD")
            '(100 . "AcDbXrecord")
            '(280 . 1)
            (cons 1 suffix)
          )
        )
      )

      (if xrecord
        (progn

          (dictadd
            dictEntitaet
            "SUFFIX"
            xrecord
          )

          T
        )

        nil
      )
    )

    nil
  )
)


(defun LGBLOCK-DeleteSuffix
  (/ dictEntitaet xrecordDaten)

  (setq dictEntitaet
    (LGBLOCK-GetDictionary)
  )

  (if dictEntitaet
    (progn

      (setq xrecordDaten
        (dictsearch
          dictEntitaet
          "SUFFIX"
        )
      )

      (if xrecordDaten
        (dictremove
          dictEntitaet
          "SUFFIX"
        )
      )

      T
    )

    T
  )
)


;;; ============================================================
;;; DCL-DIALOG FUER BLOCKNAMEN
;;; ============================================================

(defun LGBLOCK-WriteNameDCL
  (dateiName / datei)

  (setq datei
    (open dateiName "w")
  )

  (if datei
    (progn

      (write-line
        "lgblock_name_dialog : dialog {"
        datei
      )

      (write-line
        "  label = \"LGBLOCK V1.3 - Blockname\";"
        datei
      )

      (write-line
        "  : boxed_column {"
        datei
      )

      (write-line
        "    label = \"Blockdefinition\";"
        datei
      )

      (write-line
        "    : text {"
        datei
      )

      (write-line
        "      label = \"Der vorgeschlagene Blockname kann noch geaendert werden:\";"
        datei
      )

      (write-line
        "    }"
        datei
      )

      (write-line
        "    : edit_box {"
        datei
      )

      (write-line
        "      key = \"blockname\";"
        datei
      )

      (write-line
        "      label = \"Blockname:\";"
        datei
      )

      (write-line
        "      edit_width = 60;"
        datei
      )

      (write-line
        "      allow_accept = true;"
        datei
      )

      (write-line
        "    }"
        datei
      )

      (write-line
        "  }"
        datei
      )

      (write-line
        "  spacer;"
        datei
      )

      (write-line
        "  ok_cancel;"
        datei
      )

      (write-line
        "}"
        datei
      )

      (close datei)

      T
    )

    nil
  )
)


(defun LGBLOCK-NameDialog
  (vorgabe / dclDatei dclID dialogStatus blockName)

  (setq dclDatei
    (vl-filename-mktemp
      "LGBLOCK_V1_3_NAME.dcl"
    )
  )

  (setq blockName vorgabe)
  (setq dialogStatus 0)

  (if
    (LGBLOCK-WriteNameDCL dclDatei)

    (progn

      (setq dclID
        (load_dialog dclDatei)
      )

      (if
        (and
          dclID
          (> dclID 0)
          (new_dialog
            "lgblock_name_dialog"
            dclID
          )
        )

        (progn

          (set_tile
            "blockname"
            vorgabe
          )

          (mode_tile
            "blockname"
            2
          )

          (action_tile
            "accept"
            "(setq blockName (get_tile \"blockname\")) (done_dialog 1)"
          )

          (action_tile
            "cancel"
            "(done_dialog 0)"
          )

          (setq dialogStatus
            (start_dialog)
          )
        )
      )

      (if
        (and
          dclID
          (> dclID 0)
        )

        (unload_dialog dclID)
      )
    )
  )

  (if
    (and
      dclDatei
      (findfile dclDatei)
    )

    (vl-file-delete dclDatei)
  )

  (if
    (= dialogStatus 1)

    (LGBLOCK-Trim blockName)

    nil
  )
)


;;; ============================================================
;;; DCL-DIALOG FUER BLOCKEINSTELLUNG
;;; ============================================================

(defun LGBLOCK-WriteSettingsDCL
  (dateiName / datei)

  (setq datei
    (open dateiName "w")
  )

  (if datei
    (progn

      (write-line
        "lgblock_settings_dialog : dialog {"
        datei
      )

      (write-line
        "  label = \"LGBLOCK V1.3 - Blockeinstellung\";"
        datei
      )

      (write-line
        "  : boxed_column {"
        datei
      )

      (write-line
        "    label = \"Projektbezogene Zusatzbezeichnung\";"
        datei
      )

      (write-line
        "    : text {"
        datei
      )

      (write-line
        "      label = \"Beispiel: FP-GM7258_01-1245\";"
        datei
      )

      (write-line
        "    }"
        datei
      )

      (write-line
        "    : edit_box {"
        datei
      )

      (write-line
        "      key = \"suffix\";"
        datei
      )

      (write-line
        "      label = \"Blockeinstellung:\";"
        datei
      )

      (write-line
        "      edit_width = 45;"
        datei
      )

      (write-line
        "      allow_accept = true;"
        datei
      )

      (write-line
        "    }"
        datei
      )

      (write-line
        "    : text {"
        datei
      )

      (write-line
        "      label = \"Der Unterstrich wird automatisch eingefuegt.\";"
        datei
      )

      (write-line
        "    }"
        datei
      )

      (write-line
        "  }"
        datei
      )

      (write-line
        "  spacer;"
        datei
      )

      (write-line
        "  : row {"
        datei
      )

      (write-line
        "    fixed_width = true;"
        datei
      )

      (write-line
        "    alignment = centered;"
        datei
      )

      (write-line
        "    : button {"
        datei
      )

      (write-line
        "      key = \"accept\";"
        datei
      )

      (write-line
        "      label = \"Speichern\";"
        datei
      )

      (write-line
        "      is_default = true;"
        datei
      )

      (write-line
        "      fixed_width = true;"
        datei
      )

      (write-line
        "      width = 12;"
        datei
      )

      (write-line
        "    }"
        datei
      )

      (write-line
        "    : button {"
        datei
      )

      (write-line
        "      key = \"delete\";"
        datei
      )

      (write-line
        "      label = \"Loeschen\";"
        datei
      )

      (write-line
        "      fixed_width = true;"
        datei
      )

      (write-line
        "      width = 12;"
        datei
      )

      (write-line
        "    }"
        datei
      )

      (write-line
        "    : button {"
        datei
      )

      (write-line
        "      key = \"cancel\";"
        datei
      )

      (write-line
        "      label = \"Abbrechen\";"
        datei
      )

      (write-line
        "      is_cancel = true;"
        datei
      )

      (write-line
        "      fixed_width = true;"
        datei
      )

      (write-line
        "      width = 12;"
        datei
      )

      (write-line
        "    }"
        datei
      )

      (write-line
        "  }"
        datei
      )

      (write-line
        "}"
        datei
      )

      (close datei)

      T
    )

    nil
  )
)


(defun LGBLOCK-SettingsDialog
  (aktuellerWert
   / dclDatei dclID dialogStatus neuerWert aktion)

  (setq dclDatei
    (vl-filename-mktemp
      "LGBLOCK_V1_3_SETTINGS.dcl"
    )
  )

  (setq neuerWert aktuellerWert)
  (setq aktion nil)
  (setq dialogStatus 0)

  (if
    (LGBLOCK-WriteSettingsDCL dclDatei)

    (progn

      (setq dclID
        (load_dialog dclDatei)
      )

      (if
        (and
          dclID
          (> dclID 0)
          (new_dialog
            "lgblock_settings_dialog"
            dclID
          )
        )

        (progn

          (set_tile
            "suffix"
            aktuellerWert
          )

          (mode_tile
            "suffix"
            2
          )

          (action_tile
            "accept"
            (strcat
              "(setq neuerWert (get_tile \"suffix\")) "
              "(setq aktion \"SAVE\") "
              "(done_dialog 1)"
            )
          )

          (action_tile
            "delete"
            (strcat
              "(setq neuerWert \"\") "
              "(setq aktion \"DELETE\") "
              "(done_dialog 2)"
            )
          )

          (action_tile
            "cancel"
            "(setq aktion nil) (done_dialog 0)"
          )

          (setq dialogStatus
            (start_dialog)
          )
        )
      )

      (if
        (and
          dclID
          (> dclID 0)
        )

        (unload_dialog dclID)
      )
    )
  )

  (if
    (and
      dclDatei
      (findfile dclDatei)
    )

    (vl-file-delete dclDatei)
  )

  (cond

    ((and
       (= dialogStatus 1)
       (= aktion "SAVE")
     )

      (list
        "SAVE"
        (LGBLOCK-Trim neuerWert)
      )
    )

    ((and
       (= dialogStatus 2)
       (= aktion "DELETE")
     )

      (list
        "DELETE"
        ""
      )
    )

    (T nil)
  )
)


;;; ============================================================
;;; BLOCKEINSTELLUNG
;;; ============================================================

(defun LGBLOCK-Settings
  (/ aktuellerWert dialogErgebnis aktion neuerWert)

  (setq aktuellerWert
    (LGBLOCK-GetSuffix)
  )

  (setq dialogErgebnis
    (LGBLOCK-SettingsDialog aktuellerWert)
  )

  (if dialogErgebnis
    (progn

      (setq aktion
        (car dialogErgebnis)
      )

      (setq neuerWert
        (cadr dialogErgebnis)
      )

      (cond

        ((= aktion "SAVE")

          (cond

            ((= neuerWert "")

              (alert
                (strcat
                  "Es wurde keine Blockeinstellung eingegeben."
                  "\n\n"
                  "Zum Entfernen der Einstellung bitte"
                  "\n\"Loeschen\" verwenden."
                )
              )
            )

            ((not
               (snvalid neuerWert 0)
             )

              (alert
                (strcat
                  "Die Blockeinstellung enthaelt"
                  "\nungueltige Zeichen."
                  "\n\n"
                  "Bitte einen fuer Blocknamen"
                  "\ngueltigen Text eingeben."
                )
              )
            )

            ((LGBLOCK-SaveSuffix neuerWert)

              (prompt
                (strcat
                  "\nBlockeinstellung gespeichert: "
                  neuerWert
                )
              )

              (alert
                (strcat
                  "Blockeinstellung gespeichert:"
                  "\n\n"
                  neuerWert
                )
              )
            )

            (T

              (alert
                "Die Blockeinstellung konnte nicht gespeichert werden."
              )
            )
          )
        )

        ((= aktion "DELETE")

          (if
            (LGBLOCK-DeleteSuffix)

            (progn

              (prompt
                "\nBlockeinstellung wurde geloescht."
              )

              (alert
                "Die gespeicherte Blockeinstellung wurde geloescht."
              )
            )

            (alert
              "Die Blockeinstellung konnte nicht geloescht werden."
            )
          )
        )
      )
    )

    (prompt
      "\nBlockeinstellung wurde nicht geaendert."
    )
  )

  (princ)
)


;;; ============================================================
;;; BLOCKNAMEN ZUSAMMENSETZEN
;;; ============================================================

(defun LGBLOCK-BuildName
  (basisName suffix)

  (setq basisName
    (LGBLOCK-Trim basisName)
  )

  (setq suffix
    (LGBLOCK-Trim suffix)
  )

  ;; Fuehrende Unterstriche des Suffix entfernen
  (while
    (and
      (> (strlen suffix) 0)
      (= (substr suffix 1 1) "_")
    )

    (setq suffix
      (substr suffix 2)
    )
  )

  ;; Abschliessende Unterstriche der Basis entfernen
  (while
    (and
      (> (strlen basisName) 0)
      (=
        (substr
          basisName
          (strlen basisName)
          1
        )
        "_"
      )
    )

    (setq basisName
      (substr
        basisName
        1
        (1- (strlen basisName))
      )
    )
  )

  (if
    (= suffix "")

    (strcat basisName "_")

    (strcat
      basisName
      "_"
      suffix
    )
  )
)


;;; ============================================================
;;; BLOCKREFERENZ EINFUEGEN
;;;
;;; Die Blockreferenz wird ueber ActiveX eingesetzt.
;;; Dadurch entfallen die unterschiedlichen Eingabeaufforderungen
;;; von INSERT bzw. -INSERT.
;;; ============================================================

(defun LGBLOCK-InsertBlock
  (blockName basisPunkt blockLayer
   / acadObj doc spaceObj punktVariante blockObj fehler)

  (setq acadObj
    (vlax-get-acad-object)
  )

  (setq doc
    (vla-get-ActiveDocument acadObj)
  )

  ;; Aktuellen Zeichenbereich bestimmen
  (if
    (= (getvar "CVPORT") 1)

    (setq spaceObj
      (vla-get-PaperSpace doc)
    )

    (setq spaceObj
      (vla-get-ModelSpace doc)
    )
  )

  ;; AutoLISP-Punkt in ActiveX-3D-Punkt umwandeln
  (setq punktVariante
    (vlax-3d-point
      (trans basisPunkt 1 0)
    )
  )

  ;; Blockreferenz einfuegen
  (setq fehler
    (vl-catch-all-apply
      'vla-InsertBlock
      (list
        spaceObj
        punktVariante
        blockName
        1.0
        1.0
        1.0
        0.0
      )
    )
  )

  (if
    (vl-catch-all-error-p fehler)

    nil

    (progn

      (setq blockObj fehler)

      ;; Blockreferenz auf Ziellayer legen
      (vla-put-Layer
        blockObj
        blockLayer
      )

      ;; Blockreferenz aktualisieren
      (vla-Update blockObj)

      blockObj
    )
  )
)


;;; ============================================================
;;; BLOCK ERZEUGEN
;;; ============================================================

(defun LGBLOCK-CreateBlock
  (
    /
    *error*
    oldCmdecho
    oldPickfirst
    p1
    p2
    ssBereich
    ssErgebnis
    i
    objekt
    layerName
    layerListe
    nummer
    auswahl
    zielLayer
    blockLayer
    filterListe
    gespeicherterSuffix
    basisName
    nameVorgabe
    blockName
    basisPunkt
    dialogFertig
    blockObj
    blockEntitaet
  )

  (setq oldCmdecho
    (getvar "CMDECHO")
  )

  (setq oldPickfirst
    (getvar "PICKFIRST")
  )

  (defun *error* (meldung)

    (setvar "CMDECHO" oldCmdecho)
    (setvar "PICKFIRST" oldPickfirst)

    (sssetfirst nil nil)

    (if
      (and
        meldung
        (not
          (wcmatch
            (strcase meldung)
            "*ABBRUCH*,*CANCEL*,*QUIT*,*EXIT*"
          )
        )
      )

      (prompt
        (strcat
          "\nFehler in LGBLOCK V1.3: "
          meldung
        )
      )
    )

    (princ)
  )

  (setvar "CMDECHO" 0)
  (setvar "PICKFIRST" 1)

  (prompt "\n")
  (prompt "\n----------------------------------------")
  (prompt "\nLGBLOCK V1.3 - Block erzeugen")
  (prompt "\n----------------------------------------")

  (setq gespeicherterSuffix
    (LGBLOCK-GetSuffix)
  )

  (if
    (= gespeicherterSuffix "")

    (prompt
      "\nAktuelle Blockeinstellung: Keine"
    )

    (prompt
      (strcat
        "\nAktuelle Blockeinstellung: "
        gespeicherterSuffix
      )
    )
  )

  ;; Bereich waehlen
  (setq p1
    (getpoint
      "\nErste Ecke des Bereichs waehlen: "
    )
  )

  (if p1
    (progn

      (setq p2
        (getcorner
          p1
          "\nZweite Ecke des Bereichs waehlen: "
        )
      )

      (if p2
        (progn

          (setq ssBereich
            (ssget "_C" p1 p2)
          )

          (if ssBereich
            (progn

              ;; LG65-Layer sammeln
              (setq layerListe '())
              (setq i 0)

              (while
                (< i (sslength ssBereich))

                (setq objekt
                  (ssname ssBereich i)
                )

                (setq layerName
                  (cdr
                    (assoc
                      8
                      (entget objekt)
                    )
                  )
                )

                (if
                  (and
                    layerName
                    (wcmatch
                      (strcase layerName)
                      "LG65*"
                    )
                    (not
                      (LGBLOCK-LayerInListe
                        layerName
                        layerListe
                      )
                    )
                  )

                  (setq layerListe
                    (cons layerName layerListe)
                  )
                )

                (setq i
                  (1+ i)
                )
              )

              ;; Alphabetisch sortieren
              (setq layerListe
                (vl-sort
                  layerListe
                  '(lambda (a b)
                     (<
                       (strcase a)
                       (strcase b)
                     )
                   )
                )
              )

              (if layerListe
                (progn

                  (prompt "\n")
                  (prompt "\nGefundene LG65-Layer:")

                  (setq nummer 1)

                  (foreach layerName layerListe

                    (prompt
                      (strcat
                        "\n"
                        (itoa nummer)
                        " = "
                        layerName
                      )
                    )

                    (setq nummer
                      (1+ nummer)
                    )
                  )

                  (prompt
                    "\n0 = ALLE LG65-Layer"
                  )

                  ;; Robuste Zahlenauswahl
                  (setq auswahl nil)

                  (while
                    (not
                      (and
                        (numberp auswahl)
                        (<= 0 auswahl)
                        (<=
                          auswahl
                          (length layerListe)
                        )
                      )
                    )

                    (setq auswahl
                      (getint
                        "\nLayer auswaehlen: "
                      )
                    )

                    (if
                      (or
                        (null auswahl)
                        (< auswahl 0)
                        (>
                          auswahl
                          (length layerListe)
                        )
                      )

                      (prompt
                        "\nUngueltige Eingabe."
                      )
                    )
                  )

                  ;; Filter, Basisname und Blocklayer festlegen
                  (cond

                    ;; 0 = ALLE
                    ((= auswahl 0)

                      (setq basisName
                        "LG65_GESAMT"
                      )

                      (setq blockLayer
                        "LG65_GESAMT"
                      )

                      (if
                        (LGBLOCK-BandendeVorhanden
                          layerListe
                        )

                        (setq filterListe
                          '(
                            (-4 . "<OR")
                            (8 . "LG65*")
                            (8 . "AM_7")
                            (-4 . "OR>")
                           )
                        )

                        (setq filterListe
                          '((8 . "LG65*"))
                        )
                      )
                    )

                    ;; Einzelner Layer
                    (T

                      (setq zielLayer
                        (nth
                          (1- auswahl)
                          layerListe
                        )
                      )

                      (setq basisName
                        zielLayer
                      )

                      (setq blockLayer
                        zielLayer
                      )

                      ;; Sonderregel Bandende
                      (if
                        (=
                          (strcase zielLayer)
                          "LG65_BANDENDE"
                        )

                        (setq filterListe
                          '(
                            (-4 . "<OR")
                            (8 . "LG65_BANDENDE")
                            (8 . "AM_7")
                            (-4 . "OR>")
                           )
                        )

                        (setq filterListe
                          (list
                            (cons 8 zielLayer)
                          )
                        )
                      )
                    )
                  )

                  ;; Blocknamen zusammensetzen
                  (setq nameVorgabe
                    (LGBLOCK-BuildName
                      basisName
                      gespeicherterSuffix
                    )
                  )

                  ;; Gefilterte Objekte ermitteln
                  (setq ssErgebnis
                    (ssget
                      "_C"
                      p1
                      p2
                      filterListe
                    )
                  )

                  (if ssErgebnis
                    (progn

                      (sssetfirst nil ssErgebnis)

                      (prompt
                        (strcat
                          "\n"
                          (itoa
                            (sslength ssErgebnis)
                          )
                          " Objekte wurden gefiltert."
                        )
                      )

                      ;; Namensdialog
                      (setq dialogFertig nil)

                      (while
                        (not dialogFertig)

                        (setq blockName
                          (LGBLOCK-NameDialog
                            nameVorgabe
                          )
                        )

                        (cond

                          ;; Abgebrochen
                          ((null blockName)

                            (setq dialogFertig T)

                            (prompt
                              "\nBlockerstellung abgebrochen."
                            )
                          )

                          ;; Name leer
                          ((= blockName "")

                            (alert
                              "Der Blockname darf nicht leer sein."
                            )
                          )

                          ;; Name ungueltig
                          ((not
                             (snvalid blockName 0)
                           )

                            (alert
                              (strcat
                                "Der Blockname ist ungueltig."
                                "\n\n"
                                "Bitte einen gueltigen"
                                "\nBlocknamen eingeben."
                              )
                            )

                            (setq nameVorgabe
                              blockName
                            )
                          )

                          ;; Name bereits vorhanden
                          ((tblsearch "BLOCK" blockName)

                            (alert
                              (strcat
                                "Dieser Blockname ist bereits vorhanden:"
                                "\n\n"
                                blockName
                                "\n\n"
                                "Bitte einen anderen Namen eingeben."
                              )
                            )

                            (setq nameVorgabe
                              blockName
                            )
                          )

                          ;; Gueltiger Name
                          (T

                            (setq dialogFertig T)

                            (setq basisPunkt
                              (getpoint
                                (strcat
                                  "\nBasispunkt fuer "
                                  blockName
                                  " waehlen: "
                                )
                              )
                            )

                            (if basisPunkt
                              (progn

                                ;; Ziellayer sicherstellen
                                (if
                                  (LGBLOCK-EnsureLayer
                                    blockLayer
                                  )

                                  (progn

                                    ;; Blockdefinition erzeugen
                                    ;;
                                    ;; -BLOCK entfernt die gewaehlten
                                    ;; Ursprungsobjekte aus dem Zeichenbereich.
                                    ;; Deshalb wird danach eine Blockreferenz
                                    ;; wieder eingesetzt.
                                    (vl-cmdf
                                      "_.-BLOCK"
                                      blockName
                                      "_non"
                                      basisPunkt
                                      ssErgebnis
                                      ""
                                    )

                                    ;; Wurde die Definition angelegt?
                                    (if
                                      (tblsearch
                                        "BLOCK"
                                        blockName
                                      )

                                      (progn

                                        ;; Blockreferenz wieder einsetzen
                                        ;; und auf Ziellayer legen
                                        (setq blockObj
                                          (LGBLOCK-InsertBlock
                                            blockName
                                            basisPunkt
                                            blockLayer
                                          )
                                        )

                                        (if blockObj
                                          (progn

                                            ;; ActiveX-Objekt in Entityname
                                            ;; umwandeln und markieren
                                            (setq blockEntitaet
                                              (vlax-vla-object->ename
                                                blockObj
                                              )
                                            )

                                            (if blockEntitaet
                                              (sssetfirst
                                                nil
                                                (ssadd
                                                  blockEntitaet
                                                )
                                              )
                                            )

                                            (prompt
                                              (strcat
                                                "\nBlock erfolgreich erzeugt und eingesetzt: "
                                                blockName
                                                "\nBlocklayer: "
                                                blockLayer
                                              )
                                            )
                                          )

                                          (prompt
                                            (strcat
                                              "\nDie Blockdefinition wurde erzeugt,"
                                              "\naber die Blockreferenz konnte nicht"
                                              "\nwieder eingesetzt werden: "
                                              blockName
                                            )
                                          )
                                        )
                                      )

                                      (prompt
                                        "\nDie Blockdefinition konnte nicht erzeugt werden."
                                      )
                                    )
                                  )

                                  (prompt
                                    (strcat
                                      "\nDer Ziellayer konnte nicht erzeugt werden: "
                                      blockLayer
                                    )
                                  )
                                )
                              )

                              (prompt
                                "\nKein Basispunkt gewaehlt. Block wurde nicht erzeugt."
                              )
                            )
                          )
                        )
                      )
                    )

                    (prompt
                      "\nKeine passenden Objekte gefunden."
                    )
                  )
                )

                (prompt
                  "\nIm markierten Bereich wurden keine LG65-Layer gefunden."
                )
              )
            )

            (prompt
              "\nIm markierten Bereich wurden keine Objekte gefunden."
            )
          )
        )

        (prompt
          "\nBereichsauswahl abgebrochen."
        )
      )
    )

    (prompt
      "\nBlockerstellung abgebrochen."
    )
  )

  ;; Systemeinstellungen wiederherstellen
  (setvar "CMDECHO" oldCmdecho)
  (setvar "PICKFIRST" oldPickfirst)

  ;; Erfolgreich erzeugten Block nicht wieder abwaehlen
  (if
    (null blockEntitaet)

    (sssetfirst nil nil)
  )

  (princ)
)


;;; ============================================================
;;; HAUPTBEFEHL
;;; ============================================================

(defun c:LGBLOCK
  (/ auswahl)

  (vl-load-com)

  (prompt "\n")
  (prompt "\n----------------------------------------")
  (prompt "\nLGBLOCK V1.3")
  (prompt "\n----------------------------------------")
  (prompt "\n1 = Block erzeugen")
  (prompt "\n2 = Blockeinstellung")

  (setq auswahl nil)

  (while
    (not
      (member auswahl '(1 2))
    )

    (setq auswahl
      (getint
        "\nAuswahl: "
      )
    )

    (if
      (not
        (member auswahl '(1 2))
      )

      (prompt
        "\nUngueltige Eingabe. Bitte 1 oder 2 eingeben."
      )
    )
  )

  (cond

    ((= auswahl 1)

      (LGBLOCK-CreateBlock)
    )

    ((= auswahl 2)

      (LGBLOCK-Settings)
    )
  )

  (princ)
)


;;; ============================================================
;;; LADEHINWEIS
;;; ============================================================

(princ)
(prompt "\nLGBLOCK V1.3 geladen.")
(prompt "\nStart mit LGBLOCK.")
(princ)