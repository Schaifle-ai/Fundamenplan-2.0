(vl-load-com)

;; ============================================================
;; BOHRPOSITION
;;
;; Selektive ausgelagerte Darstellung von POS:
;;
;; - echter Bohrpunkt bleibt unveraendert
;; - Kreis bleibt unveraendert
;; - X/Y/Z bleiben unveraendert
;; - echtes POS bleibt Datenquelle
;; - echtes POS wird nur unsichtbar
;; - sichtbare POS-Kopie wird als TEXT erzeugt
;; - zwei Linien bilden das Fuehrungsfaehnchen
;; - Zusatzobjekte liegen auf TEMP_POS
;;
;; Ablauf:
;;
;; 1. Bereich waehlen
;; 2. Filter waehlen:
;;      1 = BEZEICHNUNG
;;      2 = STATIONSBEZEICHNUNG
;; 3. Filterwert waehlen:
;;      0 = ALLE
;;      1...n = konkreter Wert
;; 4. Auswahlmodus:
;;      1 = Alle gefilterten verwenden
;;      2 = Betroffene selbst auswaehlen
;; 5. Fuer jeden verwendeten Bohrpunkt
;;    Position des Fuehrungsfaehnchens waehlen
;;
;; WICHTIG:
;;
;; Bei Auswahlmodus 2 werden die Filtertreffer nur
;; hervorgehoben. Es wird keine AutoCAD-Vorauswahl verwendet.
;;
;; Die manuelle Auswahl wird danach nochmals anhand der
;; Attribute POS und des gewaehlten Filters geprueft.
;; ============================================================


;; ============================================================
;; TEXTFUNKTIONEN
;; ============================================================

(defun BOP-Trim (txt)

  (if txt
    (vl-string-trim " \t\r\n" txt)
    ""
  )
)


(defun BOP-Normalize (txt)

  (strcase
    (BOP-Trim txt)
  )
)


;; ============================================================
;; PUNKTFUNKTION
;; ============================================================

(defun BOP-PointToList (wert)

  (cond

    ((= (type wert) 'VARIANT)

     (vlax-safearray->list
       (vlax-variant-value wert)
     )
    )

    ((= (type wert) 'SAFEARRAY)

     (vlax-safearray->list wert)
    )

    ((listp wert)

     wert
    )

    (T nil)
  )
)


;; ============================================================
;; BLOCK- UND ATTRIBUTFUNKTIONEN
;; ============================================================

(defun BOP-BlockReferenceP (obj)

  (and
    obj
    (=
      (vla-get-ObjectName obj)
      "AcDbBlockReference"
    )
  )
)


(defun BOP-GetAttrObject
  (
    blockObj
    tag
    /
    att
    gefunden
  )

  (setq gefunden nil)

  (if
    (= :vlax-true
       (vla-get-HasAttributes blockObj)
    )

    (foreach att
      (vlax-invoke
        blockObj
        'GetAttributes
      )

      (if
        (=
          (strcase
            (vla-get-TagString att)
          )

          (strcase tag)
        )

        (setq gefunden att)
      )
    )
  )

  gefunden
)


(defun BOP-GetAttrValue
  (
    blockObj
    tag
    /
    att
  )

  (setq att
    (BOP-GetAttrObject
      blockObj
      tag
    )
  )

  (if att

    (vla-get-TextString att)

    nil
  )
)


;; ============================================================
;; LAYER
;; ============================================================

(defun BOP-LayerSicherstellen
  (
    doc
    /
    layers
    layerObj
    erg
  )

  (setq layers
    (vla-get-Layers doc)
  )

  (setq erg
    (vl-catch-all-apply
      'vla-Item

      (list
        layers
        "TEMP_POS"
      )
    )
  )

  (if
    (vl-catch-all-error-p erg)

    (setq layerObj
      (vla-Add
        layers
        "TEMP_POS"
      )
    )

    (setq layerObj erg)
  )

  ;; Rot als Test-/Darstellungsfarbe

  (vl-catch-all-apply
    'vla-put-Color

    (list
      layerObj
      1
    )
  )

  layerObj
)


;; ============================================================
;; XDATA
;; ============================================================

(defun BOP-RegApp ()

  (if
    (not
      (tblsearch
        "APPID"
        "FP_TEMP_POS"
      )
    )

    (regapp
      "FP_TEMP_POS"
    )
  )
)


(defun BOP-SetXData
  (
    ename
    blockHandle
    objektArt
    /
    daten
  )

  (if
    (and
      ename
      (entget ename)
    )

    (progn

      (BOP-RegApp)

      (setq daten
        (entget ename)
      )

      (entmod
        (append
          daten

          (list
            (list
              -3

              (list
                "FP_TEMP_POS"
                (cons 1000 blockHandle)
                (cons 1000 objektArt)
              )
            )
          )
        )
      )

      (entupd ename)
    )
  )
)


;; ============================================================
;; FILTERWERTE
;; ============================================================

(defun BOP-WertVorhandenP
  (
    normWert
    wertPaare
    /
    paar
    gefunden
  )

  (setq gefunden nil)

  (foreach paar wertPaare

    (if
      (= normWert (car paar))

      (setq gefunden T)
    )
  )

  gefunden
)


(defun BOP-WertAufnehmen
  (
    original
    wertPaare
    /
    bereinigt
    normWert
  )

  (setq bereinigt
    (BOP-Trim original)
  )

  (if
    (/= bereinigt "")

    (progn

      (setq normWert
        (BOP-Normalize bereinigt)
      )

      (if
        (not
          (BOP-WertVorhandenP
            normWert
            wertPaare
          )
        )

        (setq wertPaare
          (append
            wertPaare

            (list
              (cons
                normWert
                bereinigt
              )
            )
          )
        )
      )
    )
  )

  wertPaare
)


;; ============================================================
;; FILTERAUSWAHL
;; ============================================================

(defun BOP-FilterWaehlen
  (
    /
    wahl
  )

  (setq wahl nil)

  (while
    (not
      (member
        wahl
        '(1 2)
      )
    )

    (princ "\n")
    (princ "\nFilter waehlen:")
    (princ "\n1 = BEZEICHNUNG")
    (princ "\n2 = STATIONSBEZEICHNUNG")

    (setq wahl
      (getint
        "\nAuswahl [1-2]: "
      )
    )

    (if
      (and
        wahl
        (not
          (member
            wahl
            '(1 2)
          )
        )
      )

      (princ
        "\nUngueltige Auswahl. Bitte 1 oder 2 eingeben."
      )
    )
  )

  wahl
)


(defun BOP-WertWaehlen
  (
    wertPaare
    filterTag
    /
    index
    paar
    wahl
    maxWert
  )

  (princ "\n")

  (princ
    (strcat
      "\nVorhandene Werte fuer "
      filterTag
      ":"
    )
  )

  (princ
    "\n0 = ALLE"
  )

  (setq index 1)

  (foreach paar wertPaare

    (princ
      (strcat
        "\n"
        (itoa index)
        " = "
        (cdr paar)
      )
    )

    (setq index
      (1+ index)
    )
  )

  (setq maxWert
    (length wertPaare)
  )

  (setq wahl nil)

  (while
    (not
      (and
        (numberp wahl)
        (>= wahl 0)
        (<= wahl maxWert)
      )
    )

    (setq wahl
      (getint
        (strcat
          "\nFilterwert waehlen [0-"
          (itoa maxWert)
          "]: "
        )
      )
    )

    (if
      (and
        wahl
        (or
          (< wahl 0)
          (> wahl maxWert)
        )
      )

      (princ
        "\nUngueltige Auswahl."
      )
    )
  )

  ;; nil entspricht 0 = ALLE

  (if
    (= wahl 0)

    nil

    (car
      (nth
        (1- wahl)
        wertPaare
      )
    )
  )
)


(defun BOP-BlockPasstP
  (
    blockObj
    filterTag
    filterWert
    /
    wert
  )

  (setq wert
    (BOP-GetAttrValue
      blockObj
      filterTag
    )
  )

  (and
    wert

    (/=
      (BOP-Trim wert)
      ""
    )

    (or

      ;; nil = 0 = ALLE

      (null filterWert)

      (=
        (BOP-Normalize wert)
        filterWert
      )
    )
  )
)


;; ============================================================
;; AUSWAHLMODUS
;; ============================================================

(defun BOP-AuswahlmodusWaehlen
  (
    /
    wahl
  )

  (setq wahl nil)

  (while
    (not
      (member
        wahl
        '(1 2)
      )
    )

    (princ "\n")
    (princ "\nGefilterte Bohrpunkte verwenden:")
    (princ "\n1 = Alle gefilterten verwenden")
    (princ "\n2 = Betroffene selbst auswaehlen")

    (setq wahl
      (getint
        "\nAuswahl [1-2]: "
      )
    )

    (if
      (and
        wahl
        (not
          (member
            wahl
            '(1 2)
          )
        )
      )

      (princ
        "\nUngueltige Auswahl. Bitte 1 oder 2 eingeben."
      )
    )
  )

  wahl
)


;; ============================================================
;; AUSWAHLSATZ-HILFSFUNKTIONEN
;; ============================================================

(defun BOP-SSNachListe
  (
    ss
    /
    i
    liste
  )

  (setq i 0)
  (setq liste '())

  (if ss

    (while
      (< i (sslength ss))

      (setq liste
        (append
          liste

          (list
            (ssname ss i)
          )
        )
      )

      (setq i
        (1+ i)
      )
    )
  )

  liste
)


(defun BOP-KandidatenHighlight
  (
    kandidatenSS
    status
    /
    i
    ent
    obj
  )

  (setq i 0)

  (if kandidatenSS

    (while
      (< i (sslength kandidatenSS))

      (setq ent
        (ssname kandidatenSS i)
      )

      (if
        (and
          ent
          (entget ent)
        )

        (progn

          (setq obj
            (vlax-ename->vla-object ent)
          )

          (vl-catch-all-apply
            'vla-Highlight

            (list
              obj
              status
            )
          )
        )
      )

      (setq i
        (1+ i)
      )
    )
  )

  (princ)
)


;; ============================================================
;; TEMP_POS UND FUEHRUNGSFAEHNCHEN
;; ============================================================

(defun BOP-AnzeigeErzeugen
  (
    doc
    blockObj
    posAtt
    textPunktUCS
    /
    modelSpace
    blockPunktWCS
    textPunktWCS
    kniePunktWCS
    textHoehe
    posText
    blockHandle
    deltaX
    fahnenLaenge
    linie1
    linie2
    textObj
    linie1Ent
    linie2Ent
    textEnt
  )

  (setq modelSpace
    (vla-get-ModelSpace doc)
  )


  ;; ----------------------------------------------------------
  ;; Fester Bohrpunkt
  ;; ----------------------------------------------------------

  (setq blockPunktWCS
    (BOP-PointToList
      (vla-get-InsertionPoint blockObj)
    )
  )


  ;; ----------------------------------------------------------
  ;; Textposition UCS -> WCS
  ;; ----------------------------------------------------------

  (setq textPunktWCS
    (trans
      textPunktUCS
      1
      0
    )
  )

  ;; Z bleibt auf Bohrpunkt-Z

  (setq textPunktWCS
    (list
      (car textPunktWCS)
      (cadr textPunktWCS)

      (if
        (caddr blockPunktWCS)
        (caddr blockPunktWCS)
        0.0
      )
    )
  )


  ;; ----------------------------------------------------------
  ;; Texthoehe
  ;; ----------------------------------------------------------

  (setq textHoehe
    (vla-get-Height posAtt)
  )

  (if
    (or
      (null textHoehe)
      (<= textHoehe 0.0)
    )

    (setq textHoehe
      (getvar "TEXTSIZE")
    )
  )


  ;; ----------------------------------------------------------
  ;; Knickpunkt
  ;; ----------------------------------------------------------

  (setq fahnenLaenge
    (* textHoehe 1.5)
  )

  (setq deltaX
    (-
      (car textPunktWCS)
      (car blockPunktWCS)
    )
  )

  (setq kniePunktWCS

    (if
      (>= deltaX 0.0)

      (list
        (- (car textPunktWCS) fahnenLaenge)
        (cadr textPunktWCS)
        (caddr textPunktWCS)
      )

      (list
        (+ (car textPunktWCS) fahnenLaenge)
        (cadr textPunktWCS)
        (caddr textPunktWCS)
      )
    )
  )


  ;; ----------------------------------------------------------
  ;; Erste Linie
  ;; ----------------------------------------------------------

  (setq linie1
    (vla-AddLine
      modelSpace
      (vlax-3d-point blockPunktWCS)
      (vlax-3d-point kniePunktWCS)
    )
  )

  (vla-put-Layer
    linie1
    "TEMP_POS"
  )


  ;; ----------------------------------------------------------
  ;; Zweite Linie
  ;; ----------------------------------------------------------

  (setq linie2
    (vla-AddLine
      modelSpace
      (vlax-3d-point kniePunktWCS)
      (vlax-3d-point textPunktWCS)
    )
  )

  (vla-put-Layer
    linie2
    "TEMP_POS"
  )


  ;; ----------------------------------------------------------
  ;; POS-Kopie
  ;; ----------------------------------------------------------

  (setq posText
    (vla-get-TextString posAtt)
  )

  (setq textObj
    (vla-AddText
      modelSpace
      posText
      (vlax-3d-point textPunktWCS)
      textHoehe
    )
  )

  (vla-put-Layer
    textObj
    "TEMP_POS"
  )


  ;; Drehung uebernehmen

  (vl-catch-all-apply
    'vla-put-Rotation

    (list
      textObj
      (vla-get-Rotation posAtt)
    )
  )


  ;; ----------------------------------------------------------
  ;; XData-Zuordnung
  ;; ----------------------------------------------------------

  (setq blockHandle
    (vla-get-Handle blockObj)
  )

  (setq linie1Ent
    (vlax-vla-object->ename linie1)
  )

  (setq linie2Ent
    (vlax-vla-object->ename linie2)
  )

  (setq textEnt
    (vlax-vla-object->ename textObj)
  )

  (BOP-SetXData
    linie1Ent
    blockHandle
    "LINE1"
  )

  (BOP-SetXData
    linie2Ent
    blockHandle
    "LINE2"
  )

  (BOP-SetXData
    textEnt
    blockHandle
    "TEXT"
  )


  ;; ----------------------------------------------------------
  ;; Echtes POS unsichtbar
  ;; ----------------------------------------------------------

  (vla-put-Invisible
    posAtt
    :vlax-true
  )

  (vla-Update posAtt)


  (list
    linie1
    linie2
    textObj
  )
)


;; ============================================================
;; HAUPTBEFEHL
;; ============================================================

(defun c:BOHRPOSITION
  (
    /
    *error*
    acadObjekt
    doc
    alteCmdecho
    undoGestartet

    p1
    p2
    bereichSS

    filterWahl
    filterTag
    wertPaare
    filterWert
    filterText

    kandidatenSS
    kandidatenListe
    auswahlModus
    auswahlSS
    gueltigeListe

    i
    blockEnt
    blockObj
    posAtt

    anzahlUngueltig
    anzahlErzeugt

    textPunkt
    objListe
  )

  (vl-load-com)

  (setq acadObjekt
    (vlax-get-acad-object)
  )

  (setq doc
    (vla-get-ActiveDocument acadObjekt)
  )

  (setq alteCmdecho
    (getvar "CMDECHO")
  )

  (setq undoGestartet nil)

  (setvar
    "CMDECHO"
    0
  )


  ;; ----------------------------------------------------------
  ;; Fehlerbehandlung
  ;; ----------------------------------------------------------

  (defun *error* (meldung)

    (if kandidatenSS

      (BOP-KandidatenHighlight
        kandidatenSS
        :vlax-false
      )
    )

    (if undoGestartet

      (progn

        (vl-catch-all-apply
          'vla-EndUndoMark

          (list doc)
        )

        (setq undoGestartet nil)
      )
    )

    (setvar
      "CMDECHO"
      alteCmdecho
    )

    (if
      (and
        meldung

        (not
          (member
            (strcase meldung)

            '(
              "FUNCTION CANCELLED"
              "QUIT / EXIT ABORT"
             )
          )
        )
      )

      (princ
        (strcat
          "\nFehler in BOHRPOSITION: "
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
  (princ "\n====================================")
  (princ "\n           BOHRPOSITION")
  (princ "\n====================================")

  (princ
    "\nErzeugt TEMP_POS mit Fuehrungsfaehnchen."
  )

  (princ
    "\nBohrpunkt, Kreis und X/Y/Z bleiben unveraendert."
  )


  ;; ----------------------------------------------------------
  ;; Layer
  ;; ----------------------------------------------------------

  (BOP-LayerSicherstellen doc)


  ;; ==========================================================
  ;; BEREICH
  ;; ==========================================================

  (setq p1
    (getpoint
      "\nErste Ecke des Bereichs waehlen: "
    )
  )

  (if p1

    (setq p2
      (getcorner
        p1
        "\nGegenueberliegende Ecke waehlen: "
      )
    )
  )


  (cond


    ;; --------------------------------------------------------
    ;; Abgebrochen
    ;; --------------------------------------------------------

    ((not
       (and p1 p2)
     )

     (princ
       "\nBOHRPOSITION abgebrochen."
     )
    )


    ;; --------------------------------------------------------
    ;; Bereich vorhanden
    ;; --------------------------------------------------------

    (T

     (setq bereichSS
       (ssget
         "_C"
         p1
         p2
         '(
           (0 . "INSERT")
          )
       )
     )


     (cond


       ;; -----------------------------------------------------
       ;; Keine Bloecke
       ;; -----------------------------------------------------

       ((not bereichSS)

        (princ
          "\nKeine Blockreferenzen im Bereich gefunden."
        )
       )


       ;; -----------------------------------------------------
       ;; Bloecke vorhanden
       ;; -----------------------------------------------------

       (T


        ;; ====================================================
        ;; FILTER
        ;; ====================================================

        (setq filterWahl
          (BOP-FilterWaehlen)
        )

        (setq filterTag

          (if
            (= filterWahl 1)

            "BEZEICHNUNG"

            "STATIONSBEZEICHNUNG"
          )
        )


        ;; ====================================================
        ;; FILTERWERTE SAMMELN
        ;; ====================================================

        (setq wertPaare '())
        (setq i 0)

        (while
          (< i (sslength bereichSS))

          (setq blockEnt
            (ssname bereichSS i)
          )

          (setq blockObj
            (vlax-ename->vla-object blockEnt)
          )

          (if
            (BOP-BlockReferenceP blockObj)

            (progn

              (setq posAtt
                (BOP-GetAttrObject
                  blockObj
                  "POS"
                )
              )

              (setq filterText
                (BOP-GetAttrValue
                  blockObj
                  filterTag
                )
              )

              (if
                (and
                  posAtt
                  filterText
                  (/=
                    (BOP-Trim filterText)
                    ""
                  )
                )

                (setq wertPaare
                  (BOP-WertAufnehmen
                    filterText
                    wertPaare
                  )
                )
              )
            )
          )

          (setq i
            (1+ i)
          )
        )


        (cond


          ;; --------------------------------------------------
          ;; Keine Filterwerte
          ;; --------------------------------------------------

          ((null wertPaare)

           (princ
             (strcat
               "\nKeine Bohrpunkte mit befuelltem "
               filterTag
               " und POS gefunden."
             )
           )
          )


          ;; --------------------------------------------------
          ;; Filterwerte vorhanden
          ;; --------------------------------------------------

          (T

           (setq filterWert
             (BOP-WertWaehlen
               wertPaare
               filterTag
             )
           )


           ;; =================================================
           ;; KANDIDATEN ERMITTELN
           ;; =================================================

           (setq kandidatenSS
             (ssadd)
           )

           (setq i 0)

           (while
             (< i (sslength bereichSS))

             (setq blockEnt
               (ssname bereichSS i)
             )

             (setq blockObj
               (vlax-ename->vla-object blockEnt)
             )

             (if
               (and
                 (BOP-BlockReferenceP blockObj)

                 (BOP-GetAttrObject
                   blockObj
                   "POS"
                 )

                 (BOP-BlockPasstP
                   blockObj
                   filterTag
                   filterWert
                 )
               )

               (ssadd
                 blockEnt
                 kandidatenSS
               )
             )

             (setq i
               (1+ i)
             )
           )


           (cond


             ;; ------------------------------------------------
             ;; Keine Kandidaten
             ;; ------------------------------------------------

             ((= (sslength kandidatenSS) 0)

              (princ
                "\nKeine passenden Bohrpunkte gefunden."
              )
             )


             ;; ------------------------------------------------
             ;; Kandidaten vorhanden
             ;; ------------------------------------------------

             (T

              (princ "\n")

              (princ
                (strcat
                  "\nPassende Bohrpunkte: "
                  (itoa
                    (sslength kandidatenSS)
                  )
                )
              )


              ;; =================================================
              ;; AUSWAHLMODUS
              ;; =================================================

              (setq auswahlModus
                (BOP-AuswahlmodusWaehlen)
              )

              (setq gueltigeListe '())
              (setq anzahlUngueltig 0)


              ;; =================================================
              ;; 1 = ALLE GEFILTERTEN
              ;; =================================================

              (if
                (= auswahlModus 1)

                (progn

                  (setq kandidatenListe
                    (BOP-SSNachListe
                      kandidatenSS
                    )
                  )

                  (setq gueltigeListe
                    kandidatenListe
                  )

                  (princ
                    (strcat
                      "\nAlle "
                      (itoa
                        (length gueltigeListe)
                      )
                      " gefilterten Bohrpunkte werden verwendet."
                    )
                  )
                )


                ;; =================================================
                ;; 2 = BETROFFENE SELBST AUSWAEHLEN
                ;; =================================================

                (progn

                  ;; Kandidaten nur optisch hervorheben

                  (BOP-KandidatenHighlight
                    kandidatenSS
                    :vlax-true
                  )

                  (princ "\n")
                  (princ
                    "\nDie passenden Bohrpunkte sind hervorgehoben."
                  )

                  (princ
                    "\nBetroffene Bohrpunkte einzeln oder per Fenster auswaehlen."
                  )

                  (princ
                    "\nAuswahl mit ENTER bestaetigen: "
                  )


                  ;; Normale Mehrfachauswahl

                  (setq auswahlSS
                    (ssget
                      '(
                        (0 . "INSERT")
                       )
                    )
                  )


                  ;; Hervorhebung entfernen

                  (BOP-KandidatenHighlight
                    kandidatenSS
                    :vlax-false
                  )


                  ;; ------------------------------------------------
                  ;; Auswahl pruefen
                  ;; ------------------------------------------------

                  (if
                    (not auswahlSS)

                    (princ
                      "\nKeine Bohrpunkte ausgewaehlt."
                    )

                    (progn

                      (setq i 0)

                      (while
                        (< i (sslength auswahlSS))

                        (setq blockEnt
                          (ssname auswahlSS i)
                        )

                        (setq blockObj
                          (vlax-ename->vla-object blockEnt)
                        )

                        (if
                          (and
                            (BOP-BlockReferenceP blockObj)

                            (BOP-GetAttrObject
                              blockObj
                              "POS"
                            )

                            (BOP-BlockPasstP
                              blockObj
                              filterTag
                              filterWert
                            )
                          )

                          (setq gueltigeListe
                            (append
                              gueltigeListe
                              (list blockEnt)
                            )
                          )

                          (setq anzahlUngueltig
                            (1+ anzahlUngueltig)
                          )
                        )

                        (setq i
                          (1+ i)
                        )
                      )
                    )
                  )


                  (princ
                    (strcat
                      "\nGueltige ausgewaehlte Bohrpunkte: "
                      (itoa
                        (length gueltigeListe)
                      )
                    )
                  )

                  (if
                    (> anzahlUngueltig 0)

                    (princ
                      (strcat
                        "\nNicht passende Auswahl ignoriert: "
                        (itoa anzahlUngueltig)
                      )
                    )
                  )
                )
              )


              ;; =================================================
              ;; TEMP_POS ERZEUGEN
              ;; =================================================

              (cond


                ;; ------------------------------------------------
                ;; Keine gueltigen Punkte
                ;; ------------------------------------------------

                ((null gueltigeListe)

                 (princ
                   "\nKeine Bohrpunkte fuer BOHRPOSITION ausgewaehlt."
                 )
                )


                ;; ------------------------------------------------
                ;; Gueltige Punkte
                ;; ------------------------------------------------

                (T

                 (vla-StartUndoMark doc)
                 (setq undoGestartet T)

                 (setq anzahlErzeugt 0)


                 ;; ===============================================
                 ;; JEDEN BOHRPUNKT EINZELN POSITIONIEREN
                 ;; ===============================================

                 (foreach blockEnt gueltigeListe

                   (setq blockObj
                     (vlax-ename->vla-object blockEnt)
                   )

                   (setq posAtt
                     (BOP-GetAttrObject
                       blockObj
                       "POS"
                     )
                   )

                   (princ "\n")

                   (princ
                     (strcat
                       "\nPosition fuer POS "
                       (vla-get-TextString posAtt)
                       " festlegen."
                     )
                   )

                   (setq textPunkt
                     (getpoint
                       "\nPosition des Fuehrungsfaehnchens waehlen: "
                     )
                   )

                   (if textPunkt

                     (progn

                       (setq objListe
                         (BOP-AnzeigeErzeugen
                           doc
                           blockObj
                           posAtt
                           textPunkt
                         )
                       )

                       (if objListe

                         (setq anzahlErzeugt
                           (1+ anzahlErzeugt)
                         )
                       )
                     )
                   )
                 )


                 ;; ===============================================
                 ;; ABSCHLUSS
                 ;; ===============================================

                 (vla-Regen
                   doc
                   1
                 )

                 (vla-EndUndoMark doc)
                 (setq undoGestartet nil)

                 (princ "\n")
                 (princ "\n====================================")
                 (princ "\n      BOHRPOSITION FERTIG")
                 (princ "\n====================================")

                 (princ
                   (strcat
                     "\nTEMP_POS erzeugt: "
                     (itoa anzahlErzeugt)
                   )
                 )

                 (princ
                   "\nBohrpunktbloecke/Kreise: unveraendert"
                 )

                 (princ
                   "\nBohrpunkt-X/Y/Z: unveraendert"
                 )

                 (princ
                   "\nEchtes POS bleibt als Datenquelle erhalten"
                 )

                 (princ
                   "\n===================================="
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


  ;; ----------------------------------------------------------
  ;; Aufraeumen
  ;; ----------------------------------------------------------

  (if kandidatenSS

    (BOP-KandidatenHighlight
      kandidatenSS
      :vlax-false
    )
  )

  (setvar
    "CMDECHO"
    alteCmdecho
  )

  (princ)
)


;; ============================================================
;; LADEBESTAETIGUNG
;; ============================================================

(princ "\nBefehl geladen: BOHRPOSITION")
(princ)