(vl-load-com)

(defun C:JUSTCLEAN
(
 / p1 p2 ss i ent obj blkname
   doc blocks blkDef subEnt
   att ssTS
)

  ;; -----------------------------
  ;; Bereich waehlen
  ;; -----------------------------

  (setq p1 (getpoint "\nErste Ecke: "))

  (if p1
    (progn

      (setq p2 (getcorner p1 "\nGegenecke: "))

      (setq ss
        (ssget "_C"
          p1 p2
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

          ;; =====================================
          ;; JUSTNR in FP-Bloecken zuruecksetzen
          ;; =====================================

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

            (if (wcmatch (strcase blkname) "FP-*")

              (progn

                (setq blkDef
                  (vla-Item blocks blkname)
                )

                (vlax-for subEnt blkDef

                  (if (and
                        (= "AcDbBlockReference"
                           (vla-get-ObjectName subEnt))
                        (vlax-property-available-p
                          subEnt
                          'HasAttributes
                        )
                        (= :vlax-true
                           (vla-get-HasAttributes subEnt))
                      )

                    (foreach att
                      (vlax-invoke
                        subEnt
                        'GetAttributes
                      )

                      (if (= "JUSTNR"
                             (strcase
                               (vla-get-TagString att)))

                        (vla-put-TextString
                          att
                          "00"
                        )

                      )

                    )

                  )

                )

              )

            )

            (setq i (1+ i))

          )

          ;; =====================================
          ;; Typenschilder zuruecksetzen
          ;; =====================================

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

                (foreach att
                  (vlax-invoke obj 'GetAttributes)

                  (cond

                    ((= "TP"
                         (strcase
                           (vla-get-TagString att)))

                     (vla-put-TextString
                       att
                       "00"
                     )
                    )

                    ((= "MENGE"
                         (strcase
                           (vla-get-TagString att)))

                     (vla-put-TextString
                       att
                       "00"
                     )
                    )

                  )

                )

                (vla-Update obj)

                (setq i (1+ i))

              )

            )

          )

          (vla-Regen
            doc
            acAllViewports
          )

          (alert
            "JUSTCLEANFP abgeschlossen."
          )

        )

        (alert
          "Keine FP-Bloecke im Bereich gefunden."
        )

      )

    )

  )

  (princ)
)