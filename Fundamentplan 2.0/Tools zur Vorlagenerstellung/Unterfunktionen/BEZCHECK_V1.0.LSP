(vl-load-com)

;; ============================================================
;; BEZCHECK
;;
;; Kontrollfunktion fuer die Vorlagenpflege.
;;
;; Prueft innerhalb eines markierten rechteckigen Bereichs:
;;
;; Fuer jeden befuellten Wert in BEZ.DEUTSCH muss
;; genau EIN identischer Wert in TYP vorhanden sein.
;;
;; 0 Treffer   = FEHLER
;;               BEZ.DEUTSCH wird angezeigt
;;
;; 1 Treffer   = OK
;;
;; 2+ Treffer  = FEHLER
;;               BEZ.DEUTSCH + Trefferanzahl wird angezeigt
;;
;; WICHTIG:
;; - Nur direkte Blockreferenzen im markierten Bereich
;; - Keine FP-GM-Verschachtelung
;; - Keine Rekursion
;; - Keine Aenderung an der Zeichnung
;; - Leere Werte werden ignoriert
;; - Gross-/Kleinschreibung wird beim Vergleich ignoriert
;; - Leerzeichen am Anfang/Ende werden ignoriert
;; ============================================================


;; ------------------------------------------------------------
;; Leerzeichen entfernen
;; ------------------------------------------------------------

(defun BC-Trim (txt)

  (if txt
    (vl-string-trim " \t\r\n" txt)
    ""
  )
)


;; ------------------------------------------------------------
;; Text fuer Vergleich normalisieren
;; ------------------------------------------------------------

(defun BC-Normalize (txt)

  (strcase
    (BC-Trim txt)
  )
)


;; ------------------------------------------------------------
;; Attributwert aus Blockreferenz lesen
;; ------------------------------------------------------------

(defun BC-GetAttr
  (
    obj
    tag
    /
    att
    wert
  )

  (setq wert nil)

  (if
    (= :vlax-true
       (vla-get-HasAttributes obj)
    )

    (foreach att
      (vlax-invoke obj 'GetAttributes)

      (if
        (=
          (strcase
            (vla-get-TagString att)
          )

          (strcase tag)
        )

        (setq wert
          (vla-get-TextString att)
        )
      )
    )
  )

  wert
)


;; ------------------------------------------------------------
;; Anzahl eines Wertes innerhalb einer Liste zaehlen
;; ------------------------------------------------------------

(defun BC-Count
  (
    suchwert
    liste
    /
    anzahl
    eintrag
  )

  (setq anzahl 0)

  (foreach eintrag liste

    (if
      (= suchwert eintrag)

      (setq anzahl
        (1+ anzahl)
      )
    )
  )

  anzahl
)


;; ------------------------------------------------------------
;; Pruefen, ob Wert bereits in Liste vorhanden ist
;; ------------------------------------------------------------

(defun BC-InListP
  (
    wert
    liste
  )

  (if
    (member wert liste)
    T
    nil
  )
)


;; ------------------------------------------------------------
;; Originalen BEZ.DEUTSCH-Text ermitteln
;;
;; Fuer den Vergleich wird normalisiert.
;; Fuer die Fehlermeldung wird aber die originale
;; Schreibweise aus BEZ.DEUTSCH ausgegeben.
;; ------------------------------------------------------------

(defun BC-GetOriginal
  (
    normWert
    bezPaare
    /
    paar
    gefunden
  )

  (setq gefunden nil)

  (foreach paar bezPaare

    (if
      (and
        (not gefunden)
        (= normWert (car paar))
      )

      (setq gefunden
        (cdr paar)
      )
    )
  )

  gefunden
)


;; ============================================================
;; HAUPTBEFEHL
;; ============================================================

(defun c:BEZCHECK
  (
    /
    p1
    p2
    ss
    i
    ent
    obj
    bezWert
    typWert
    bezNorm
    typNorm
    bezListe
    bezPaare
    typListe
    uniqueBez
    aktuell
    treffer
    anzahlOK
    anzahlFehlt
    anzahlMehrfach
    original
  )

  (vl-load-com)


  ;; ----------------------------------------------------------
  ;; Kopf
  ;; ----------------------------------------------------------

  (princ "\n")
  (princ "\n====================================")
  (princ "\n             BEZCHECK")
  (princ "\n====================================")

  (princ
    "\nPruefung: BEZ.DEUTSCH <-> TYP"
  )

  (princ
    "\nPro BEZ.DEUTSCH ist genau ein passender TYP erlaubt."
  )


  ;; ----------------------------------------------------------
  ;; Bereich auswaehlen
  ;; ----------------------------------------------------------

  (setq p1
    (getpoint
      "\nErste Ecke des Pruefbereichs waehlen: "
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


  ;; ----------------------------------------------------------
  ;; Bereich vorhanden
  ;; ----------------------------------------------------------

  (if
    (and p1 p2)

    (progn


      ;; ------------------------------------------------------
      ;; Nur direkte Blockreferenzen innerhalb des Fensters
      ;; ------------------------------------------------------

      (setq ss
        (ssget
          "_C"
          p1
          p2
          '(
            (0 . "INSERT")
           )
        )
      )


      (if
        (not ss)

        (princ
          "\nKeine Blockreferenzen im Pruefbereich gefunden."
        )


        ;; ----------------------------------------------------
        ;; Blockreferenzen auswerten
        ;; ----------------------------------------------------

        (progn

          (setq bezListe '())
          (setq bezPaare '())
          (setq typListe '())

          (setq i 0)


          ;; ==================================================
          ;; ATTRIBUTE EINSAMMELN
          ;; ==================================================

          (while
            (< i (sslength ss))

            (setq ent
              (ssname ss i)
            )

            (setq obj
              (vlax-ename->vla-object ent)
            )


            ;; ------------------------------------------------
            ;; BEZ.DEUTSCH
            ;; ------------------------------------------------

            (setq bezWert
              (BC-GetAttr
                obj
                "BEZ.DEUTSCH"
              )
            )


            (if bezWert

              (progn

                (setq bezWert
                  (BC-Trim bezWert)
                )


                ;; Leere BEZ.DEUTSCH ignorieren

                (if
                  (/= bezWert "")

                  (progn

                    (setq bezNorm
                      (BC-Normalize bezWert)
                    )


                    ;; Normalisierter Wert fuer Vergleich

                    (setq bezListe
                      (cons
                        bezNorm
                        bezListe
                      )
                    )


                    ;; Originaltext fuer Fehlermeldung

                    (setq bezPaare
                      (cons
                        (cons
                          bezNorm
                          bezWert
                        )
                        bezPaare
                      )
                    )
                  )
                )
              )
            )


            ;; ------------------------------------------------
            ;; TYP
            ;; ------------------------------------------------

            (setq typWert
              (BC-GetAttr
                obj
                "TYP"
              )
            )


            (if typWert

              (progn

                (setq typWert
                  (BC-Trim typWert)
                )


                ;; Leere TYP ignorieren

                (if
                  (/= typWert "")

                  (progn

                    (setq typNorm
                      (BC-Normalize typWert)
                    )

                    (setq typListe
                      (cons
                        typNorm
                        typListe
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


          ;; ==================================================
          ;; EINDEUTIGE BEZ.DEUTSCH-WERTE
          ;; ==================================================

          (setq uniqueBez '())


          (foreach aktuell bezListe

            (if
              (not
                (BC-InListP
                  aktuell
                  uniqueBez
                )
              )

              (setq uniqueBez
                (cons
                  aktuell
                  uniqueBez
                )
              )
            )
          )


          ;; Reihenfolge wieder drehen

          (setq uniqueBez
            (reverse uniqueBez)
          )


          ;; ==================================================
          ;; ZAEHLER
          ;; ==================================================

          (setq anzahlOK 0)
          (setq anzahlFehlt 0)
          (setq anzahlMehrfach 0)


          ;; ==================================================
          ;; AUSWERTUNG
          ;; ==================================================

          (princ "\n")
          (princ "\n====================================")
          (princ "\n        BEZCHECK ERGEBNIS")
          (princ "\n====================================")


          (foreach aktuell uniqueBez


            ;; ------------------------------------------------
            ;; Anzahl passender TYP bestimmen
            ;; ------------------------------------------------

            (setq treffer
              (BC-Count
                aktuell
                typListe
              )
            )


            ;; Originale Schreibweise von BEZ.DEUTSCH

            (setq original
              (BC-GetOriginal
                aktuell
                bezPaare
              )
            )


            ;; =================================================
            ;; 0 TREFFER
            ;; =================================================

            (cond

              ((= treffer 0)

               (setq anzahlFehlt
                 (1+ anzahlFehlt)
               )

               (princ
                 (strcat
                   "\nFEHLT - BEZ.DEUTSCH: "
                   original
                   " -> 0 passende TYP"
                 )
               )
              )


              ;; ===============================================
              ;; 1 TREFFER = OK
              ;; ===============================================

              ((= treffer 1)

               (setq anzahlOK
                 (1+ anzahlOK)
               )
              )


              ;; ===============================================
              ;; MEHR ALS 1 TREFFER
              ;; ===============================================

              (T

               (setq anzahlMehrfach
                 (1+ anzahlMehrfach)
               )

               (princ
                 (strcat
                   "\nMEHRFACH - BEZ.DEUTSCH: "
                   original
                   " -> "
                   (itoa treffer)
                   " passende TYP"
                 )
               )
              )
            )
          )


          ;; ==================================================
          ;; ZUSAMMENFASSUNG
          ;; ==================================================

          (princ "\n")
          (princ "\n------------------------------------")

          (princ
            (strcat
              "\nGepruefte BEZ.DEUTSCH: "
              (itoa
                (length uniqueBez)
              )
            )
          )

          (princ
            (strcat
              "\nOK: "
              (itoa anzahlOK)
            )
          )

          (princ
            (strcat
              "\nOhne Gegenstueck: "
              (itoa anzahlFehlt)
            )
          )

          (princ
            (strcat
              "\nMehrfach vorhanden: "
              (itoa anzahlMehrfach)
            )
          )


          ;; ==================================================
          ;; GESAMTERGEBNIS
          ;; ==================================================

          (princ "\n")
          (princ "\n------------------------------------")


          (if
            (and
              (= anzahlFehlt 0)
              (= anzahlMehrfach 0)
            )

            (princ
              "\nBEZCHECK: ALLES OK."
            )

            (princ
              "\nBEZCHECK: FEHLER GEFUNDEN."
            )
          )


          (princ
            "\n===================================="
          )
        )
      )
    )


    ;; --------------------------------------------------------
    ;; Bereichsauswahl abgebrochen
    ;; --------------------------------------------------------

    (princ
      "\nBEZCHECK abgebrochen."
    )
  )

  (princ)
)


;; ============================================================
;; LADEBESTAETIGUNG
;; ============================================================

(princ "\nBefehl geladen: BEZCHECK")
(princ)