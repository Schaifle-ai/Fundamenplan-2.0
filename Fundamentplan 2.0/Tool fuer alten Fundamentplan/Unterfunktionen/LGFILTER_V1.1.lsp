;;; ============================================
;;; LGFILTER V1.1
;;; Layerfilter fuer altes Fundamentplankonzept
;;;
;;; Sonderregel:
;;; LG65_BANDENDE + AM_7
;;; ============================================

(defun c:LGFILTER
  (/ p1 p2 ss i ent lay layers nr auswahl
     zielLayer ssErgebnis)

  (vl-load-com)

  (prompt "\n----------------------------------------")
  (prompt "\nLGFILTER V1.1")
  (prompt "\n----------------------------------------")

  ;; Bereich waehlen
  (prompt "\nBereich markieren:")

  (setq p1 (getpoint "\nErste Ecke: "))

  (if p1
    (progn
      (setq p2 (getcorner p1 "\nZweite Ecke: "))

      (if p2
        (progn

          ;; Alle Objekte im Bereich erfassen
          (setq ss (ssget "_C" p1 p2))

          (if ss
            (progn

              ;; LG65-Layer sammeln
              (setq layers '())
              (setq i 0)

              (while (< i (sslength ss))

                (setq ent (ssname ss i))
                (setq lay (cdr (assoc 8 (entget ent))))

                (if
                  (and
                    lay
                    (wcmatch (strcase lay) "LG65*")
                    (not (member lay layers))
                  )
                  (setq layers (cons lay layers))
                )

                (setq i (1+ i))
              )

              ;; Alphabetisch sortieren
              (setq layers
                (vl-sort layers
                  '(lambda (a b)
                     (< (strcase a) (strcase b))
                   )
                )
              )

              (if layers
                (progn

                  ;; Layer anzeigen
                  (prompt "\nGefundene LG65-Layer:")
                  (setq nr 1)

                  (foreach lay layers
                    (prompt
                      (strcat
                        "\n"
                        (itoa nr)
                        " = "
                        lay
                      )
                    )
                    (setq nr (1+ nr))
                  )

                  (prompt "\n0 = ALLE LG65-Layer")

                  ;; Robuste Zahlenauswahl
                  (setq auswahl nil)

                  (while
                    (not
                      (and
                        (numberp auswahl)
                        (<= 0 auswahl)
                        (<= auswahl (length layers))
                      )
                    )

                    (setq auswahl
                      (getint "\nLayer auswaehlen: ")
                    )

                    (if
                      (or
                        (null auswahl)
                        (< auswahl 0)
                        (> auswahl (length layers))
                      )
                      (prompt "\nUngueltige Auswahl.")
                    )
                  )

                  ;; Ergebnis erzeugen
                  (cond

                    ;; Alle LG65-Layer
                    ;; AM_7 wird mitgenommen, wenn
                    ;; LG65_BANDENDE vorhanden ist.
                    ((= auswahl 0)

                      (if
                        (vl-some
                          '(lambda (x)
                             (= (strcase x) "LG65_BANDENDE")
                           )
                          layers
                        )

                        (setq ssErgebnis
                          (ssget "_C" p1 p2
                            '((-4 . "<OR")
                              (8 . "LG65*")
                              (8 . "AM_7")
                              (-4 . "OR>"))
                          )
                        )

                        (setq ssErgebnis
                          (ssget "_C" p1 p2
                            '((8 . "LG65*"))
                          )
                        )
                      )
                    )

                    ;; Einzelner Layer
                    (T

                      (setq zielLayer
                        (nth (1- auswahl) layers)
                      )

                      ;; Sonderregel BANDENDE
                      (if
                        (= (strcase zielLayer)
                           "LG65_BANDENDE")

                        (setq ssErgebnis
                          (ssget "_C" p1 p2
                            '((-4 . "<OR")
                              (8 . "LG65_BANDENDE")
                              (8 . "AM_7")
                              (-4 . "OR>"))
                          )
                        )

                        ;; Normale Layerauswahl
                        (setq ssErgebnis
                          (ssget "_C" p1 p2
                            (list (cons 8 zielLayer))
                          )
                        )
                      )
                    )
                  )

                  ;; Objekte markieren
                  (if ssErgebnis
                    (progn

                      (sssetfirst nil ssErgebnis)

                      (prompt
                        (strcat
                          "\n"
                          (itoa (sslength ssErgebnis))
                          " Objekte ausgewaehlt."
                        )
                      )
                    )

                    (prompt "\nKeine Objekte gefunden.")
                  )

                )

                (prompt "\nKeine LG65-Layer gefunden.")
              )

            )

            (prompt "\nKeine Objekte im Bereich gefunden.")
          )
        )
      )
    )
  )

  (princ)
)

(princ "\nLGFILTER V1.1 geladen. Start mit LGFILTER.")
(princ)