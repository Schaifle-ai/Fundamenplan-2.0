(vl-load-com)

(defun AddCount (key lst / itm)
  (if (setq itm (assoc key lst))
    (subst
      (cons key (1+ (cdr itm)))
      itm
      lst
    )
    (cons (cons key 1) lst)
  )
)

(defun C:JUSTSYNC
(
 / ss i ent obj blkname
   doc blocks blkDef subEnt
   typ justnr att
   typNrMap qtyMap
   ssTS bez
)

  (setq typNrMap nil)
  (setq qtyMap nil)

  ;; --------------------------------
  ;; FP-Bloecke waehlen
  ;; --------------------------------

  (prompt "\nFP-Bloecke waehlen: ")

  (setq ss
    (ssget
      '((0 . "INSERT"))
    )
  )

  (if ss
    (progn

      (setq doc
        (vla-get-ActiveDocument
          (vlax-get-acad-object)
        )
      )

      (setq blocks
        (vla-get-Blocks doc)
      )

      ;; ==========================
      ;; Mapping erzeugen
      ;; ==========================

      (setq i 0)

      (while (< i (sslength ss))

        (setq ent (ssname ss i))
        (setq obj (vlax-ename->vla-object ent))

        (setq blkname
          (if (vlax-property-available-p obj 'EffectiveName)
            (vla-get-EffectiveName obj)
            (vla-get-Name obj)
          )
        )

        (if
          (or
            (wcmatch (strcase blkname) "FP-*")
            (wcmatch (strcase blkname) "FP_*")
          )
          (progn

            (setq blkDef
              (vla-Item blocks blkname)
            )

            (vlax-for subEnt blkDef

              (if
                (and
                  (= "AcDbBlockReference"
                     (vla-get-ObjectName subEnt))
                  (vlax-property-available-p
                    subEnt
                    'HasAttributes
                  )
                  (= :vlax-true
                     (vla-get-HasAttributes subEnt))
                )

                (progn

                  (setq typ nil)
                  (setq justnr nil)

                  (foreach att
                    (vlax-invoke
                      subEnt
                      'GetAttributes
                    )

                    (cond

                      ((=
                         "TYP"
                         (strcase
                           (vla-get-TagString att)
                         )
                       )
                       (setq typ
                         (vl-string-trim
                           " "
                           (vla-get-TextString att)
                         )
                       )
                      )

                      ((=
                         "JUSTNR"
                         (strcase
                           (vla-get-TagString att)
                         )
                       )
                       (setq justnr
                         (vl-string-trim
                           " "
                           (vla-get-TextString att)
                         )
                       )
                      )

                    )
                  )

                  (if
                    (and
                      typ
                      justnr
                      (/= justnr "")
                      (/= justnr "00")
                    )

                    (progn

                      (if
                        (not (assoc typ typNrMap))

                        (setq typNrMap
                          (cons
                            (cons typ justnr)
                            typNrMap
                          )
                        )
                      )

                      (setq qtyMap
                        (AddCount typ qtyMap)
                      )

                    )
                  )

                )
              )

            )

          )
        )

        (setq i (1+ i))

      )

      ;; ==========================
      ;; Typenschilder suchen
      ;; ==========================

      (setq ssTS
        (ssget "_X"
          '(
            (0 . "INSERT")
            (2 . "Typenschild_Justiertypen")
           )
        )
      )

      (if ssTS

        (progn

          (setq i 0)

          (while (< i (sslength ssTS))

            (setq ent (ssname ssTS i))
            (setq obj (vlax-ename->vla-object ent))

            (setq bez nil)

            ;; BEZ.DEUTSCH lesen

            (foreach att
              (vlax-invoke obj 'GetAttributes)

              (if
                (=
                  "BEZ.DEUTSCH"
                  (strcase
                    (vla-get-TagString att)
                  )
                )

                (setq bez
                  (vl-string-trim
                    " "
                    (vla-get-TextString att)
                  )
                )
              )

            )

            ;; TP + MENGE schreiben

            (if
              (and bez (assoc bez typNrMap))

              (progn

                (foreach att
                  (vlax-invoke obj 'GetAttributes)

                  (cond

                    ((=
                       "TP"
                       (strcase
                         (vla-get-TagString att)
                       )
                     )

                     (vla-put-TextString
                       att
                       (cdr
                         (assoc bez typNrMap)
                       )
                     )
                    )

                    ((=
                       "MENGE"
                       (strcase
                         (vla-get-TagString att)
                       )
                     )

                     (vla-put-TextString
                       att
                       (itoa
                         (cdr
                           (assoc bez qtyMap)
                         )
                       )
                     )
                    )

                  )
                )

                (vla-Update obj)

              )
            )

            (setq i (1+ i))

          )

          (vla-Regen
            doc
            acAllViewports
          )

          (alert
            "JUSTSYNC V1.1 abgeschlossen."
          )

        )

        (alert
          "Keine Typenschilder gefunden."
        )

      )

    )
  )

  (princ)
)