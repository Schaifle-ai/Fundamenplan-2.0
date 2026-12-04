(vl-load-com)

;; ============================================================
;; JEATTSYNC + ATTRKOPIE
;;
;; NEUER ABLAUF ATTRKOPIE:
;;
;; 1. ATTRKOPIE starten
;;
;; 2. Abfrage:
;;      Attribute nach dem Einfuegen synchronisieren?
;;      1 = Ja
;;      2 = Nein
;;
;; 3. ATTDEFs markieren
;; 4. ENTER
;; 5. Zielblock anklicken
;;
;; 6. ATTDEFs werden an ihrer bisherigen sichtbaren Position
;;    in den Zielblock uebernommen.
;;
;; 7. Bei Auswahl 1:
;;      Der Zielblock wird AUTOMATISCH als JEATTSYNC-Master
;;      verwendet.
;;
;;      Keine zweite Blockauswahl notwendig.
;;
;; JEATTSYNC bleibt weiterhin als Einzelbefehl vorhanden.
;; ============================================================



;; ============================================================
;; JEATTSYNC - HILFSFUNKTION
;;
;; Fuehrt die eigentliche Synchronisierung aus.
;; Der Master wird als Objekt uebergeben.
;; ============================================================

(defun JEATT-SyncMaster
  (
    obj
    /
    blkname
    masterVals
    blks
    blk
    subobj
    subname
    tag
    ss
    i
    att
  )

  ;; ----------------------------------------------------------
  ;; Blockname ermitteln
  ;; ----------------------------------------------------------

  (setq blkname
    (if
      (vlax-property-available-p obj 'EffectiveName)
      (vla-get-EffectiveName obj)
      (vla-get-Name obj)
    )
  )


  ;; ----------------------------------------------------------
  ;; Werte des Masters sichern
  ;;
  ;; JUSTNR wird bewusst nicht synchronisiert.
  ;; ----------------------------------------------------------

  (setq masterVals '())

  (if
    (= :vlax-true
       (vla-get-HasAttributes obj)
    )

    (foreach att
      (vlax-invoke obj 'GetAttributes)

      (setq tag
        (strcase
          (vla-get-TagString att)
        )
      )

      (if
        (/= tag "JUSTNR")

        (setq masterVals
          (cons
            (cons
              tag
              (vla-get-TextString att)
            )
            masterVals
          )
        )
      )
    )
  )


  ;; ----------------------------------------------------------
  ;; ATTSYNC
  ;;
  ;; Neue ATTDEFs aus ATTRKOPIE werden damit jetzt auf die
  ;; vorhandenen Blockreferenzen uebertragen.
  ;; ----------------------------------------------------------

  (command
    "_.ATTSYNC"
    "_N"
    blkname
  )


  ;; ----------------------------------------------------------
  ;; Hilfsfunktion fuer Attributwerte
  ;; ----------------------------------------------------------

  (defun JEATT-UpdateBlockReference
    (
      ref
      /
      att
      tag
    )

    (if
      (= :vlax-true
         (vla-get-HasAttributes ref)
      )

      (foreach att
        (vlax-invoke ref 'GetAttributes)

        (setq tag
          (strcase
            (vla-get-TagString att)
          )
        )

        (if
          (and
            (/= tag "JUSTNR")
            (assoc tag masterVals)
          )

          (vla-put-TextString
            att
            (cdr
              (assoc tag masterVals)
            )
          )
        )
      )
    )
  )


  ;; ----------------------------------------------------------
  ;; Normale Blockreferenzen suchen
  ;; ----------------------------------------------------------

  (if
    (setq ss
      (ssget
        "_X"
        (list
          '(0 . "INSERT")
          (cons 2 blkname)
        )
      )
    )

    (progn

      (setq i 0)

      (while
        (< i (sslength ss))

        (JEATT-UpdateBlockReference
          (vlax-ename->vla-object
            (ssname ss i)
          )
        )

        (setq i
          (1+ i)
        )
      )
    )
  )


  ;; ----------------------------------------------------------
  ;; FP-GM-Blockdefinitionen durchsuchen
  ;;
  ;; Bewusst wie bisher nur diese Ebene.
  ;; Keine Rekursion.
  ;; ----------------------------------------------------------

  (setq blks
    (vla-get-Blocks
      (vla-get-ActiveDocument
        (vlax-get-acad-object)
      )
    )
  )

  (vlax-for blk blks

    (if
      (and
        (= :vlax-false
           (vla-get-IsXRef blk)
        )

        (= :vlax-false
           (vla-get-IsLayout blk)
        )

        (wcmatch
          (strcase
            (vla-get-Name blk)
          )
          "FP-GM*"
        )
      )

      (vlax-for subobj blk

        (if
          (=
            (vla-get-ObjectName subobj)
            "AcDbBlockReference"
          )

          (progn

            (setq subname
              (if
                (vlax-property-available-p
                  subobj
                  'EffectiveName
                )

                (vla-get-EffectiveName subobj)

                (vla-get-Name subobj)
              )
            )


            (if
              (=
                (strcase subname)
                (strcase blkname)
              )

              (JEATT-UpdateBlockReference subobj)
            )
          )
        )
      )
    )
  )


  ;; ----------------------------------------------------------
  ;; Regenerieren
  ;; ----------------------------------------------------------

  (vla-Regen
    (vla-get-ActiveDocument
      (vlax-get-acad-object)
    )
    acAllViewports
  )


  (princ
    (strcat
      "\nJEATTSYNC abgeschlossen: "
      blkname
    )
  )

  T
)



;; ============================================================
;; JEATTSYNC - EINZELBEFEHL
;;
;; Verhalten bleibt wie bisher:
;; Master-JE auswaehlen -> synchronisieren.
;; ============================================================

(defun c:JEATTSYNC
  (
    /
    ent
    obj
  )

  (vl-load-com)

  (setq ent
    (car
      (entsel
        "\nMaster-JE waehlen: "
      )
    )
  )


  (cond

    ((not ent)

     (princ
       "\nKeine Auswahl."
     )
    )


    (T

     (setq obj
       (vlax-ename->vla-object ent)
     )


     (if
       (/=
         (vla-get-ObjectName obj)
         "AcDbBlockReference"
       )

       (princ
         "\nKein Block gewaehlt."
       )

       (JEATT-SyncMaster obj)
     )
    )
  )

  (princ)
)



;; ============================================================
;; ATTRKOPIE - HILFSFUNKTIONEN
;; ============================================================


;; ------------------------------------------------------------
;; Punkt aus Variant lesen
;; ------------------------------------------------------------

(defun AK-PointToList
  (
    wert
  )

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



;; ------------------------------------------------------------
;; Weltpunkt -> lokaler Punkt der Zielblockdefinition
;;
;; Erfolgreich getestete V3-Logik.
;; ------------------------------------------------------------

(defun AK-WorldPointToBlock
  (
    punkt
    blockObj
    /
    ins
    rot
    sx
    sy
    sz
    dx
    dy
    dz
  )

  (setq ins
    (AK-PointToList
      (vla-get-InsertionPoint blockObj)
    )
  )

  (setq rot
    (vla-get-Rotation blockObj)
  )

  (setq sx
    (vla-get-XScaleFactor blockObj)
  )

  (setq sy
    (vla-get-YScaleFactor blockObj)
  )

  (setq sz
    (vla-get-ZScaleFactor blockObj)
  )


  ;; Schutz gegen Skalierung 0

  (if
    (equal sx 0.0 1e-12)

    (setq sx 1.0)
  )

  (if
    (equal sy 0.0 1e-12)

    (setq sy 1.0)
  )

  (if
    (equal sz 0.0 1e-12)

    (setq sz 1.0)
  )


  ;; Weltposition relativ zum Block

  (setq dx
    (- (car punkt)
       (car ins)
    )
  )

  (setq dy
    (- (cadr punkt)
       (cadr ins)
    )
  )

  (setq dz
    (-
      (if
        (caddr punkt)
        (caddr punkt)
        0.0
      )

      (if
        (caddr ins)
        (caddr ins)
        0.0
      )
    )
  )


  ;; Drehung und Skalierung des Zielblocks rueckrechnen

  (list

    (/
      (+
        (* dx (cos rot))
        (* dy (sin rot))
      )
      sx
    )

    (/
      (+
        (* dx (- (sin rot)))
        (* dy (cos rot))
      )
      sy
    )

    (/ dz sz)
  )
)



;; ------------------------------------------------------------
;; Effektiven Blocknamen bestimmen
;; ------------------------------------------------------------

(defun AK-GetBlockName
  (
    obj
    /
    erg
  )

  (setq erg
    (vl-catch-all-apply
      'vla-get-EffectiveName
      (list obj)
    )
  )

  (if
    (vl-catch-all-error-p erg)

    (vla-get-Name obj)

    erg
  )
)



;; ------------------------------------------------------------
;; Pruefen, ob TAG bereits existiert
;; ------------------------------------------------------------

(defun AK-TagVorhandenP
  (
    blockObj
    tag
    /
    obj
    gefunden
  )

  (setq gefunden nil)

  (vlax-for obj blockObj

    (if
      (and
        (=
          (vla-get-ObjectName obj)
          "AcDbAttributeDefinition"
        )

        (=
          (strcase
            (vla-get-TagString obj)
          )

          (strcase tag)
        )
      )

      (setq gefunden T)
    )
  )

  gefunden
)



;; ------------------------------------------------------------
;; ATTDEF in Blockdefinition kopieren
;; ------------------------------------------------------------

(defun AK-CopyToBlock
  (
    doc
    quellObj
    zielBlock
    /
    sa
    erg
    inhalt
    liste
  )

  (setq sa
    (vlax-make-safearray
      vlax-vbObject
      '(0 . 0)
    )
  )

  (vlax-safearray-put-element
    sa
    0
    quellObj
  )


  (setq erg
    (vl-catch-all-apply
      'vla-CopyObjects
      (list
        doc
        sa
        zielBlock
      )
    )
  )


  (if
    (vl-catch-all-error-p erg)

    nil

    (progn

      (setq inhalt
        (if
          (= (type erg) 'VARIANT)

          (vlax-variant-value erg)

          erg
        )
      )


      (setq liste
        (cond

          ((= (type inhalt) 'SAFEARRAY)

           (vlax-safearray->list inhalt)
          )


          ((listp inhalt)

           inhalt
          )


          (T

           (list inhalt)
          )
        )
      )


      (car liste)
    )
  )
)



;; ------------------------------------------------------------
;; Robuste Zahlenauswahl
;; ------------------------------------------------------------

(defun AK-SyncAuswahl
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
    (princ
      "\nAttribute nach dem Einfuegen synchronisieren?"
    )

    (princ
      "\n1 = Ja"
    )

    (princ
      "\n2 = Nein"
    )


    (setq wahl
      (getint
        "\nAuswahl <2>: "
      )
    )


    ;; ENTER = Nein

    (if
      (null wahl)

      (setq wahl 2)
    )


    (if
      (not
        (member
          wahl
          '(1 2)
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
;; ATTRKOPIE
;; ============================================================

(defun c:ATTRKOPIE
  (
    /
    *error*
    acadObjekt
    doc
    blocks
    alteCmdecho
    syncWahl
    ss
    zielEnt
    zielObj
    zielName
    zielBlock
    i
    ent
    quellObj
    neuObj
    tag
    weltEinPkt
    weltAusrPkt
    lokalEinPkt
    lokalAusrPkt
    ausrichtung
    quellRotation
    zielRotation
    erg
    kopiert
    vorhanden
    fehler
    undoGestartet
  )

  (vl-load-com)


  ;; ----------------------------------------------------------
  ;; Dokument
  ;; ----------------------------------------------------------

  (setq acadObjekt
    (vlax-get-acad-object)
  )

  (setq doc
    (vla-get-ActiveDocument acadObjekt)
  )

  (setq blocks
    (vla-get-Blocks doc)
  )


  ;; ----------------------------------------------------------
  ;; Systemvariablen
  ;; ----------------------------------------------------------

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

  (defun *error*
    (
      meldung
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
          "\nFehler in ATTRKOPIE: "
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
  (princ "\n==============================")
  (princ "\n          ATTRKOPIE")
  (princ "\n==============================")


  ;; ==========================================================
  ;; NUR MERKEN:
  ;; Soll NACH ATTRKOPIE synchronisiert werden?
  ;; ==========================================================

  (setq syncWahl
    (AK-SyncAuswahl)
  )


  ;; ==========================================================
  ;; ATTRIBUTE AUSWAEHLEN
  ;; ==========================================================

  (princ "\n")

  (princ
    "\nZu uebernehmende Attribute markieren und ENTER druecken: "
  )


  (setq ss
    (ssget
      '(
        (0 . "ATTDEF")
       )
    )
  )


  (cond


    ;; --------------------------------------------------------
    ;; Keine ATTDEFs
    ;; --------------------------------------------------------

    ((not ss)

     (princ
       "\nKeine ATTDEFs ausgewaehlt."
     )
    )


    ;; --------------------------------------------------------
    ;; ATTDEFs vorhanden
    ;; --------------------------------------------------------

    (T

     (princ
       (strcat
         "\n"
         (itoa
           (sslength ss)
         )
         " Attributdefinition(en) ausgewaehlt."
       )
     )


     ;; =======================================================
     ;; ZIELBLOCK
     ;; =======================================================

     (setq zielEnt
       (car
         (entsel
           "\nZielblock anklicken: "
         )
       )
     )


     (cond


       ;; -----------------------------------------------------
       ;; Kein Ziel
       ;; -----------------------------------------------------

       ((not zielEnt)

        (princ
          "\nKein Zielblock ausgewaehlt."
        )
       )


       ;; -----------------------------------------------------
       ;; Ziel vorhanden
       ;; -----------------------------------------------------

       (T

        (setq zielObj
          (vlax-ename->vla-object zielEnt)
        )


        (cond


          ;; --------------------------------------------------
          ;; Keine Blockreferenz
          ;; --------------------------------------------------

          ((/=
             (vla-get-ObjectName zielObj)
             "AcDbBlockReference"
           )

           (princ
             "\nDas ausgewaehlte Objekt ist keine Blockreferenz."
           )
          )


          ;; --------------------------------------------------
          ;; Gueltiger Zielblock
          ;; --------------------------------------------------

          (T

           (setq zielName
             (AK-GetBlockName zielObj)
           )

           (setq zielBlock
             (vla-Item
               blocks
               zielName
             )
           )

           (setq zielRotation
             (vla-get-Rotation zielObj)
           )


           ;; -------------------------------------------------
           ;; UNDO starten
           ;; -------------------------------------------------

           (vla-StartUndoMark doc)

           (setq undoGestartet T)

           (setq i 0)
           (setq kopiert 0)
           (setq vorhanden 0)
           (setq fehler 0)


           ;; =================================================
           ;; ATTDEFs UEBERNEHMEN
           ;; =================================================

           (while
             (< i (sslength ss))


             (setq ent
               (ssname ss i)
             )

             (setq quellObj
               (vlax-ename->vla-object ent)
             )

             (setq tag
               (vla-get-TagString quellObj)
             )


             ;; -----------------------------------------------
             ;; TAG existiert bereits
             ;; -----------------------------------------------

             (if
               (AK-TagVorhandenP
                 zielBlock
                 tag
               )

               (progn

                 (setq vorhanden
                   (1+ vorhanden)
                 )

                 (princ
                   (strcat
                     "\nBereits vorhanden, uebersprungen: "
                     tag
                   )
                 )
               )


               ;; ---------------------------------------------
               ;; TAG ist neu
               ;; ---------------------------------------------

               (progn


                 ;; -------------------------------------------
                 ;; Position sichern
                 ;; -------------------------------------------

                 (setq weltEinPkt
                   (AK-PointToList
                     (vla-get-InsertionPoint quellObj)
                   )
                 )


                 (setq ausrichtung
                   (vla-get-Alignment quellObj)
                 )


                 (setq quellRotation
                   (vla-get-Rotation quellObj)
                 )


                 ;; -------------------------------------------
                 ;; Ausrichtungspunkt
                 ;; -------------------------------------------

                 (if
                   (/= ausrichtung 0)

                   (setq weltAusrPkt
                     (AK-PointToList
                       (vla-get-TextAlignmentPoint quellObj)
                     )
                   )

                   (setq weltAusrPkt nil)
                 )


                 ;; -------------------------------------------
                 ;; Welt -> lokale Blockkoordinaten
                 ;; -------------------------------------------

                 (setq lokalEinPkt
                   (AK-WorldPointToBlock
                     weltEinPkt
                     zielObj
                   )
                 )


                 (if weltAusrPkt

                   (setq lokalAusrPkt
                     (AK-WorldPointToBlock
                       weltAusrPkt
                       zielObj
                     )
                   )

                   (setq lokalAusrPkt nil)
                 )


                 ;; -------------------------------------------
                 ;; ATTDEF in Blockdefinition kopieren
                 ;; -------------------------------------------

                 (setq neuObj
                   (AK-CopyToBlock
                     doc
                     quellObj
                     zielBlock
                   )
                 )


                 ;; -------------------------------------------
                 ;; Kopieren fehlgeschlagen
                 ;; -------------------------------------------

                 (if
                   (not neuObj)

                   (progn

                     (setq fehler
                       (1+ fehler)
                     )

                     (princ
                       (strcat
                         "\nUebernahme fehlgeschlagen: "
                         tag
                       )
                     )
                   )


                   ;; -----------------------------------------
                   ;; Kopieren erfolgreich
                   ;; -----------------------------------------

                   (progn


                     ;; Drehung beibehalten

                     (vla-put-Rotation
                       neuObj
                       (- quellRotation zielRotation)
                     )


                     ;; Einfuegepunkt setzen

                     (vla-put-InsertionPoint
                       neuObj
                       (vlax-3d-point lokalEinPkt)
                     )


                     ;; Ausrichtungspunkt setzen

                     (if
                       (and
                         weltAusrPkt
                         lokalAusrPkt
                       )

                       (vla-put-TextAlignmentPoint
                         neuObj
                         (vlax-3d-point lokalAusrPkt)
                       )
                     )


                     (vla-Update neuObj)


                     ;; ---------------------------------------
                     ;; Original entfernen
                     ;; ---------------------------------------

                     (setq erg
                       (vl-catch-all-apply
                         'vla-Delete
                         (list quellObj)
                       )
                     )


                     (if
                       (vl-catch-all-error-p erg)


                       ;; Original konnte nicht entfernt werden

                       (progn

                         (vl-catch-all-apply
                           'vla-Delete
                           (list neuObj)
                         )

                         (setq fehler
                           (1+ fehler)
                         )

                         (princ
                           (strcat
                             "\nOriginal konnte nicht entfernt werden: "
                             tag
                           )
                         )
                       )


                       ;; Erfolgreich

                       (progn

                         (setq kopiert
                           (1+ kopiert)
                         )

                         (princ
                           (strcat
                             "\nUebernommen: "
                             tag
                           )
                         )
                       )
                     )
                   )
                 )
               )
             )


             (setq i
               (1+ i)
             )
           )


           ;; =================================================
           ;; ATTRKOPIE IST JETZT ABGESCHLOSSEN
           ;; =================================================

           (vla-Regen
             doc
             1
           )


           ;; =================================================
           ;; JETZT ERST JEATTSYNC
           ;; =================================================

           (if
             (= syncWahl 1)

             (progn

               (princ "\n")
               (princ
                 "\nAttribute wurden eingefuegt."
               )

               (princ
                 "\nJEATTSYNC wird jetzt automatisch ausgefuehrt ..."
               )


               ;; WICHTIG:
               ;; Keine erneute Master-Auswahl.
               ;; zielObj ist direkt der Master.

               (JEATT-SyncMaster zielObj)


               (princ
                 "\nAutomatische Synchronisierung abgeschlossen."
               )
             )


             ;; Kein Sync gewuenscht

             (princ
               "\nJEATTSYNC wurde nicht ausgefuehrt."
             )
           )


           ;; =================================================
           ;; UNDO abschliessen
           ;; =================================================

           (vla-EndUndoMark doc)

           (setq undoGestartet nil)


           ;; =================================================
           ;; ERGEBNIS
           ;; =================================================

           (princ "\n")
           (princ "\n==============================")
           (princ "\n       ATTRKOPIE FERTIG")
           (princ "\n==============================")


           (princ
             (strcat
               "\nErfolgreich uebernommen: "
               (itoa kopiert)
             )
           )


           (if
             (> vorhanden 0)

             (princ
               (strcat
                 "\nBereits vorhandene TAGs: "
                 (itoa vorhanden)
               )
             )
           )


           (if
             (> fehler 0)

             (princ
               (strcat
                 "\nFehler: "
                 (itoa fehler)
               )
             )
           )


           (if
             (= syncWahl 1)

             (princ
               "\nAttribute wurden anschliessend mit JEATTSYNC synchronisiert."
             )

             (princ
               "\nKeine anschliessende Synchronisierung."
             )
           )
          )
        )
       )
     )
    )
  )


  ;; ----------------------------------------------------------
  ;; CMDECHO wiederherstellen
  ;; ----------------------------------------------------------

  (setvar
    "CMDECHO"
    alteCmdecho
  )

  (princ)
)



;; ============================================================
;; LADEBESTAETIGUNG
;; ============================================================

(princ "\nJEATTSYNC + ATTRKOPIE geladen.")
(princ "\nBefehle: JEATTSYNC | ATTRKOPIE")
(princ)