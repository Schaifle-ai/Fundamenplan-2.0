(vl-load-com)

;; ============================================================
;; JESTLSYNC
;;
;; Kopiert das Attribut STUECKLISTE von einem ausgewaehlten
;; Masterblock in beliebig viele ausgewaehlte Slavebloecke.
;;
;; Ablauf:
;; 1. Masterblock auswaehlen
;; 2. STUECKLISTE aus dem Master lesen
;; 3. Einen oder mehrere Slavebloecke auswaehlen
;; 4. Auswahl mit ENTER bestaetigen
;; 5. STUECKLISTE in allen gueltigen Slaves ersetzen
;;
;; Andere Attribute bleiben unveraendert.
;;
;; Beispiel:
;; Master STUECKLISTE = 31=4;99=250
;;
;; Slave 1 -> 31=4;99=250
;; Slave 2 -> 31=4;99=250
;; Slave 3 -> 31=4;99=250
;; ============================================================


;; ------------------------------------------------------------
;; Attributwert aus einer Blockreferenz lesen
;; ------------------------------------------------------------

(defun JESL-GetAttrValue (obj tag / att wert)

  (setq wert nil)

  (if
    (= :vlax-true (vla-get-HasAttributes obj))

    (foreach att
      (vlax-invoke obj 'GetAttributes)

      (if
        (=
          (strcase (vla-get-TagString att))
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
;; Attributwert in eine Blockreferenz schreiben
;; ------------------------------------------------------------

(defun JESL-SetAttrValue (obj tag wert / att gefunden)

  (setq gefunden nil)

  (if
    (= :vlax-true (vla-get-HasAttributes obj))

    (foreach att
      (vlax-invoke obj 'GetAttributes)

      (if
        (=
          (strcase (vla-get-TagString att))
          (strcase tag)
        )
        (progn
          (vla-put-TextString att wert)
          (vla-update att)
          (setq gefunden T)
        )
      )
    )
  )

  gefunden
)


;; ------------------------------------------------------------
;; Blockreferenz pruefen
;; ------------------------------------------------------------

(defun JESL-BlockReferenceP (obj)

  (and
    obj
    (=
      (vla-get-ObjectName obj)
      "AcDbBlockReference"
    )
  )
)


;; ------------------------------------------------------------
;; Hauptbefehl
;; ------------------------------------------------------------

(defun c:JESTLSYNC
  (
    /
    masterEnt
    masterObj
    masterWert
    slaveSS
    slaveEnt
    slaveObj
    i
    anzahlKopiert
    anzahlOhneAttribut
    anzahlMaster
  )

  (vl-load-com)

  (princ "\n")
  (princ "\n==============================")
  (princ "\n          JESTLSYNC")
  (princ "\n==============================")
  (princ "\nKopiert STUECKLISTE vom Master auf mehrere Slaves.")


  ;; ----------------------------------------------------------
  ;; Masterblock auswaehlen
  ;; ----------------------------------------------------------

  (setq masterEnt
    (car
      (entsel
        "\nMasterblock mit STUECKLISTE waehlen: "
      )
    )
  )


  (cond

    ;; Keine Auswahl
    ((not masterEnt)

     (princ
       "\nKein Masterblock ausgewaehlt."
     )
    )


    ;; Master auswerten
    (T

     (setq masterObj
       (vlax-ename->vla-object masterEnt)
     )

     (cond

       ;; Kein Block
       ((not (JESL-BlockReferenceP masterObj))

        (princ
          "\nDas ausgewaehlte Masterobjekt ist keine Blockreferenz."
        )
       )


       ;; Gueltige Blockreferenz
       (T

        (setq masterWert
          (JESL-GetAttrValue
            masterObj
            "STUECKLISTE"
          )
        )


        (cond

          ;; Attribut fehlt
          ((null masterWert)

           (princ
             "\nDer Masterblock besitzt kein Attribut STUECKLISTE."
           )
          )


          ;; Masterwert gefunden
          (T

           (princ
             (strcat
               "\nMasterinhalt STUECKLISTE: "
               (if
                 (= masterWert "")
                 "<leer>"
                 masterWert
               )
             )
           )


           ;; --------------------------------------------------
           ;; Mehrere Slavebloecke auswaehlen
           ;; --------------------------------------------------

           (princ
             "\nSlavebloecke auswaehlen und Auswahl mit ENTER bestaetigen: "
           )

           ;; Nur Blockreferenzen zur Auswahl zulassen
           (setq slaveSS
             (ssget
               '(
                 (0 . "INSERT")
                )
             )
           )


           (cond

             ;; Keine Slaves ausgewaehlt
             ((not slaveSS)

              (princ
                "\nKeine Slavebloecke ausgewaehlt."
              )
             )


             ;; Slaves bearbeiten
             (T

              (setq i 0)
              (setq anzahlKopiert 0)
              (setq anzahlOhneAttribut 0)
              (setq anzahlMaster 0)


              ;; ------------------------------------------------
              ;; Alle ausgewaehlten Slavebloecke durchlaufen
              ;; ------------------------------------------------

              (while
                (< i (sslength slaveSS))

                (setq slaveEnt
                  (ssname slaveSS i)
                )


                (cond

                  ;; --------------------------------------------
                  ;; Master wurde versehentlich mit ausgewaehlt
                  ;; -> einfach ueberspringen
                  ;; --------------------------------------------

                  ((= masterEnt slaveEnt)

                   (setq anzahlMaster
                     (1+ anzahlMaster)
                   )
                  )


                  ;; --------------------------------------------
                  ;; Slave bearbeiten
                  ;; --------------------------------------------

                  (T

                   (setq slaveObj
                     (vlax-ename->vla-object slaveEnt)
                   )

                   (if
                     (JESL-BlockReferenceP slaveObj)

                     (if
                       (JESL-SetAttrValue
                         slaveObj
                         "STUECKLISTE"
                         masterWert
                       )

                       ;; Erfolgreich geschrieben
                       (progn
                         (vla-update slaveObj)

                         (setq anzahlKopiert
                           (1+ anzahlKopiert)
                         )
                       )


                       ;; STUECKLISTE fehlt
                       (setq anzahlOhneAttribut
                         (1+ anzahlOhneAttribut)
                       )
                     )
                   )
                  )
                )


                (setq i
                  (1+ i)
                )
              )


              ;; ------------------------------------------------
              ;; Zeichnung aktualisieren
              ;; ------------------------------------------------

              (vla-regen
                (vla-get-ActiveDocument
                  (vlax-get-acad-object)
                )
                1
              )


              ;; ------------------------------------------------
              ;; Ergebnis
              ;; ------------------------------------------------

              (princ "\n")
              (princ "\n==============================")
              (princ "\n       JESTLSYNC FERTIG")
              (princ "\n==============================")

              (princ
                (strcat
                  "\nSTUECKLISTE: "
                  (if
                    (= masterWert "")
                    "<leer>"
                    masterWert
                  )
                )
              )

              (princ
                (strcat
                  "\nErfolgreich kopiert auf: "
                  (itoa anzahlKopiert)
                  " Slaveblock/-bloecke"
                )
              )


              ;; Nur melden wenn betroffen
              (if
                (> anzahlOhneAttribut 0)

                (princ
                  (strcat
                    "\nOhne STUECKLISTE-Attribut: "
                    (itoa anzahlOhneAttribut)
                  )
                )
              )


              ;; Nur melden wenn Master mit ausgewaehlt wurde
              (if
                (> anzahlMaster 0)

                (princ
                  "\nDer Master war in der Slaveauswahl und wurde uebersprungen."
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