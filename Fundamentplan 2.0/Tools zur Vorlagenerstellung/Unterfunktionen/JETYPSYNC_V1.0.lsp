;;; ============================================================
;;; JETYPSYNC V1.0 - REKONSTRUKTION TEST
;;; FPVORLAGE Menuepunkt 2
;;; Master BEZ.DEUTSCH -> Slave TYP (genau zwei Blockreferenzen)
;;; Keine zeichnungsweite Synchronisierung, kein ATTSYNC.
;;; Alle anderen Attribute bleiben unveraendert.
;;; ============================================================
(vl-load-com)

(defun JTS:pick-block (message / pick en obj)
  (setq obj nil)
  (while (and (not obj) (setq pick (entsel message)))
    (setq en (car pick))
    (if (= "INSERT" (cdr (assoc 0 (entget en))))
      (setq obj (vlax-ename->vla-object en))
      (prompt "\nBitte eine Blockreferenz waehlen.")))
  obj)

(defun JTS:find-attribute (block tag / found att)
  (setq found nil)
  (if (and block
           (vlax-property-available-p block 'HasAttributes)
           (= :vlax-true (vla-get-HasAttributes block)))
    (foreach att (vlax-invoke block 'GetAttributes)
      (if (= (strcase (vla-get-TagString att)) (strcase tag))
        (setq found att))))
  found)

(defun c:JETYPSYNC (/ master slave src dst value result)
  (vl-load-com)
  (prompt "\nJETYPSYNC V1.0 REKONSTRUKTION TEST")
  (setq master (JTS:pick-block "\nMasterblock waehlen: "))
  (if master
    (progn
      (setq slave (JTS:pick-block "\nSlaveblock waehlen: "))
      (cond
        ((not slave)
         (prompt "\nAbgebrochen: kein Slaveblock gewaehlt."))
        ((= (vla-get-Handle master) (vla-get-Handle slave))
         (prompt "\nFehler: Master und Slave duerfen nicht identisch sein."))
        ((not (setq src (JTS:find-attribute master "BEZ.DEUTSCH")))
         (prompt "\nFehler: Master hat kein Attribut BEZ.DEUTSCH."))
        ((not (setq dst (JTS:find-attribute slave "TYP")))
         (prompt "\nFehler: Slave hat kein Attribut TYP."))
        (T
         (setq value (vla-get-TextString src))
         (setq result
           (vl-catch-all-apply 'vla-put-TextString (list dst value)))
         (if (vl-catch-all-error-p result)
           (prompt (strcat "\nFehler beim Schreiben: "
                           (vl-catch-all-error-message result)))
           (progn
             (vla-Update slave)
             (prompt (strcat "\nJETYPSYNC erfolgreich: BEZ.DEUTSCH -> TYP = " value)))))))
    (prompt "\nAbgebrochen: kein Masterblock gewaehlt."))
  (princ))

(prompt "\nJETYPSYNC V1.0 REKONSTRUKTION TEST geladen. Befehl: JETYPSYNC")
(princ)
