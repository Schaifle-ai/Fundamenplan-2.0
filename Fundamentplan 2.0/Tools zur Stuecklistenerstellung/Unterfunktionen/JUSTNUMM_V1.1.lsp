(vl-load-com)

(defun AddIfNotExists (itm lst)
  (if (not (member itm lst))
    (cons itm lst)
    lst
  )
)

(defun GetMaxNr (lst / mx)
  (setq mx 0)
  (foreach x lst
    (if (> (cdr x) mx)
      (setq mx (cdr x))
    )
  )
  mx
)

(defun C:JUSTNUMM
(
 / ss i ent obj blkname
   doc blocks blkDef subEnt
   typList typMap oldMap
   att typ justnr nr nrTxt
   maxNr newNr
)

  (setq typList nil)
  (setq typMap nil)
  (setq oldMap nil)
  (setq maxNr 0)

  (prompt "\nFP-Bloecke auswaehlen: ")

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
            (setq blkDef (vla-Item blocks blkname))

            (vlax-for subEnt blkDef
              (if (and
                    (= "AcDbBlockReference" (vla-get-ObjectName subEnt))
                    (vlax-property-available-p subEnt 'HasAttributes)
                    (= :vlax-true (vla-get-HasAttributes subEnt))
                  )
                (progn
                  (setq typ nil)
                  (setq justnr nil)

                  (foreach att (vlax-invoke subEnt 'GetAttributes)
                    (cond
                      ((= (strcase (vla-get-TagString att)) "TYP")
                       (setq typ (vla-get-TextString att)))
                      ((= (strcase (vla-get-TagString att)) "JUSTNR")
                       (setq justnr (vla-get-TextString att)))
                    )
                  )

                  (if typ
                    (setq typList (AddIfNotExists typ typList)))

                  (if (and typ justnr (/= justnr "") (/= justnr "00"))
                    (if (not (assoc typ oldMap))
                      (setq oldMap
                        (cons (cons typ (atoi justnr)) oldMap)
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

      (if typList
        (setq typList (acad_strlsort typList))
      )

      (foreach typ typList
        (if (assoc typ oldMap)
          (setq typMap
            (cons (assoc typ oldMap) typMap)
          )
        )
      )

      (setq maxNr (GetMaxNr oldMap))
      (setq newNr (1+ maxNr))

      (foreach typ typList
        (if (not (assoc typ typMap))
          (progn
            (setq typMap (cons (cons typ newNr) typMap))
            (setq newNr (1+ newNr))
          )
        )
      )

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
            (setq blkDef (vla-Item blocks blkname))

            (vlax-for subEnt blkDef
              (if (and
                    (= "AcDbBlockReference" (vla-get-ObjectName subEnt))
                    (vlax-property-available-p subEnt 'HasAttributes)
                    (= :vlax-true (vla-get-HasAttributes subEnt))
                  )
                (progn
                  (setq typ nil)

                  (foreach att (vlax-invoke subEnt 'GetAttributes)
                    (if (= (strcase (vla-get-TagString att)) "TYP")
                      (setq typ (vla-get-TextString att))
                    )
                  )

                  (if typ
                    (progn
                      (setq nr (cdr (assoc typ typMap)))

                      (if (< nr 10)
                        (setq nrTxt (strcat "0" (itoa nr)))
                        (setq nrTxt (itoa nr))
                      )

                      (foreach att (vlax-invoke subEnt 'GetAttributes)
                        (if (= (strcase (vla-get-TagString att)) "JUSTNR")
                          (vla-put-TextString att nrTxt)
                        )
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

      (vla-Regen doc acAllViewports)

      (alert
        (strcat
          "Fertig.\n"
          "Typen gefunden: "
          (itoa (length typList))
          "\nHoechste Nummer: "
          (itoa (GetMaxNr typMap))
        )
      )
    )
    (alert "Keine Bloecke ausgewaehlt.")
  )

  (princ)
)
