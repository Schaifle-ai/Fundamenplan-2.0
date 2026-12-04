(vl-load-com)

;;; ============================================================
;;; JUSTEXPORT V1.18 STABIL/FREIGEGEBEN
;;; Ein Befehl, eine Datei, eine gemeinsame CSV.
;;;
;;; Modul A: regulaere Auswertung nach JUSTEXPORT V1.1
;;; Modul B: Befestigungen ohne POS nach JUSTEXPORTSONDER V0.5
;;; Modul C: Zusammenfuehrung erst nach Abschluss beider Module
;;;
;;; Keine gegenseitige Beeinflussung der beiden Auswahlprozesse.
;;; ============================================================

(defun JX17-Split (text separator / position result)
  (while (setq position (vl-string-search separator text))
    (setq result (cons (substr text 1 position) result))
    (setq text (substr text (+ position (strlen separator) 1)))
  (reverse (cons text result))))

(defun JX17-Add (key value data / old)
  (if (setq old (assoc key data))
    (subst (cons key (+ value (cdr old))) old data)
    (cons (cons key value) data)))

(defun JX17-Set (key value data / old)
  (if (setq old (assoc key data))
    (subst (cons key value) old data)
    (cons (cons key value) data)))

(defun JX17-Ensure (key value data)
  (if (assoc key data) data (cons (cons key value) data)))

(defun JX17-Name (object)
  (if (vlax-property-available-p object 'EffectiveName)
    (vla-get-EffectiveName object)
    (vla-get-Name object)))

(defun JX17-Integer (text / clean index character valid)
  (setq clean (vl-string-trim " " (if text text "")))
  (setq index 1 valid (/= clean ""))
  (while (and valid (<= index (strlen clean)))
    (setq character (substr clean index 1))
    (if (not (wcmatch character "#")) (setq valid nil))
    (setq index (1+ index)))
  (if valid (atoi clean) nil))

(defun JX17-Attribute (object tag / value attribute)
  (setq value nil tag (strcase tag))
  (if (and (vlax-property-available-p object 'HasAttributes)
           (= :vlax-true (vla-get-HasAttributes object)))
    (foreach attribute (vlax-invoke object 'GetAttributes)
      (if (and (null value)
               (= (strcase (vla-get-TagString attribute)) tag))
        (setq value (vl-string-trim " " (vla-get-TextString attribute))))))
  value)

(defun JX17-ParseParts (text / result item equalPosition position quantity)
  (setq result nil)
  (if text
    (foreach item (JX17-Split text ";")
      (setq item (vl-string-trim " " item))
      (setq equalPosition (vl-string-search "=" item))
      (if equalPosition
        (progn
          (setq position
            (vl-string-trim " " (substr item 1 equalPosition)))
          (setq quantity
            (JX17-Integer (substr item (+ equalPosition 2))))
          (if (and (JX17-Integer position) quantity (> quantity 0))
            (setq result (JX17-Add position quantity result)))))))
  result)

(defun JX17-Choice (/ value)
  (setq value nil)
  (while (not (member value '(1 2)))
    (setq value (getint "\nAuswahl [1/2]: ")))
  value)

(defun JX17-Cartridges (millilitres)
  (if (> millilitres 0)
    (fix (/ (+ millilitres 499.0) 500.0))
    0))

(defun JX17-MlPositionP (position)
  (or (= position "99") (= position "103")))

(defun JX17-ExportQuantity (record)
  (cond
    ((= (car record) "105") "3 je Konsole")
    ((JX17-MlPositionP (car record))
     (strcat (itoa (cdr record)) " ml"))
    (T (itoa (cdr record)))))

(defun JX17-ExportCartridges (record)
  (if (JX17-MlPositionP (car record))
    (itoa (JX17-Cartridges (cdr record)))
    ""))

(defun JX17-ExportNote (position)
  (cond
    ((= position "49") "geschaetzte Mengen und Moertel nicht vergessen")
    ((= position "99") "Hilti-HIT-HY200A")
    ((= position "100") "Immer als Z Position in der Stueckliste angeben")
    ((= position "103") "HIT-RE500-V3")
    ((= position "105") "Es sind pro Roboterkonsole 3 Saecke anzugeben")
    ((= position "200") "Immer als Z Position in der Stueckliste angeben")
    (T "")))

;;; ============================================================
;;; MODUL A - ORIGINALPROZESS V1.1
;;; Rueckgabe: (typList posList)
;;; ============================================================
(defun JX17-RunOriginal
  (selection document / blocks index entity object blockName blockDefinition
   nested typ justnr stueck attribute pair equalPosition position quantity
   typList posList)
  (setq blocks (vla-get-Blocks document))
  (setq index 0 typList nil posList nil)
  (while (< index (sslength selection))
    (setq entity (ssname selection index))
    (setq object (vlax-ename->vla-object entity))
    (setq blockName (JX17-Name object))
  (if
  (or
    (wcmatch (strcase blockName) "FP-*")
    (wcmatch (strcase blockName) "FP_*")
  ) 
      (progn
        (setq blockDefinition (vla-Item blocks blockName))
        (vlax-for nested blockDefinition
          (if
            (and
              (= "AcDbBlockReference" (vla-get-ObjectName nested))
              (vlax-property-available-p nested 'HasAttributes)
              (= :vlax-true (vla-get-HasAttributes nested)))
            (progn
              (setq typ nil justnr nil stueck nil)
              (foreach attribute (vlax-invoke nested 'GetAttributes)
                (cond
                  ((= "TYP" (strcase (vla-get-TagString attribute)))
                   (setq typ (vla-get-TextString attribute)))
                  ((= "JUSTNR" (strcase (vla-get-TagString attribute)))
                   (setq justnr (vla-get-TextString attribute)))
                  ((= "STUECKLISTE" (strcase (vla-get-TagString attribute)))
                   (setq stueck (vla-get-TextString attribute)))))
              (if (and typ justnr (/= typ "") (/= justnr ""))
                (setq typList
                  (JX17-Add (strcat justnr "|" typ) 1 typList)))
              (if (and stueck (/= stueck ""))
                (foreach pair (JX17-Split stueck ";")
                  (setq pair (vl-string-trim " " pair))
                  (setq equalPosition (vl-string-search "=" pair))
                  (if equalPosition
                    (progn
                      (setq position
                        (vl-string-trim " " (substr pair 1 equalPosition)))
                      (setq quantity
                        (atoi
                          (vl-string-trim " "
                            (substr pair (+ equalPosition 2)))))
                      (if (and (/= position "") (> quantity 0))
                        (setq posList
                          (JX17-Add position quantity posList))))))))))))
    ;; Wichtig: Index IMMER erhoehen, auch bei Nicht-FP-Bloecken.
    (setq index (1+ index)))
  (list typList posList))

;;; ============================================================
;;; MODUL B - BEFESTIGUNGEN OHNE POS, LOGIK V0.5
;;; Jeder Block wird einzeln gelesen.
;;; Rueckgabe: (rows totals warnings found)
;;; ============================================================
(defun JX17-ReadNoPos
  (object / description amount parts warning)
  (if (/= (strcase (JX17-Name object))
          "TYPENSCHILD_JUSTIERTYPEN_OHNE_NUMMER")
    nil
    (progn
      (setq description (JX17-Attribute object "BEZ.DEUTSCH"))
      (setq amount (JX17-Integer (JX17-Attribute object "MENGE")))
      (setq parts
        (JX17-ParseParts (JX17-Attribute object "STUECKLISTE")))
      (if (or (null description) (= description ""))
        nil
        (progn
          (if (null amount) (setq amount 0))
          (setq warning nil)
          (if (= amount 0)
            (setq warning (strcat description ": MENGE PRUEFEN")))
          (if (and (> amount 0) (null parts))
            (setq warning (strcat description ": STUECKLISTE PRUEFEN")))
          (list description amount parts warning))))))

(defun JX17-AddNoPosRow
  (description amount check rows / key old)
  (setq key (strcase description))
  (setq old (assoc key rows))
  (if old
    (subst
      (list key (+ (cadr old) amount) (or (caddr old) check))
      old rows)
    (cons (list key amount check) rows)))

(defun JX17-RunNoPos
  (selection / index object item description amount parts warning
   part rows totals warnings found)
  (setq index 0 rows nil totals nil warnings nil found 0)
  (if selection
    (repeat (sslength selection)
      (setq object
        (vlax-ename->vla-object (ssname selection index)))
      (setq item (JX17-ReadNoPos object))
      (if item
        (progn
          (setq description (nth 0 item))
          (setq amount (nth 1 item))
          (setq parts (nth 2 item))
          (setq warning (nth 3 item))
          (setq found (1+ found))
          (setq rows
            (JX17-AddNoPosRow
              description amount (= amount 0) rows))
          (if warning
            (setq warnings (cons warning warnings)))
          (if (and (> amount 0) parts)
            (foreach part parts
              (setq totals
                (JX17-Add
                  (car part)
                  (* amount (cdr part))
                  totals))))))
      (setq index (1+ index))))
  (list rows totals warnings found))

(defun JX17-SortNoPosRows (rows)
  (vl-sort rows
    '(lambda (a b)
       (< (strcase (car a)) (strcase (car b))))))

;;; ============================================================
;;; MODUL C - NUR ZUSAMMENFUEHRUNG UND GEMEINSAME CSV
;;; ============================================================
(defun JX17-WriteCsv
  (fileName typList noPosRows posList warnings / file record
   quantityText cartridgeText noteText parts)
  (setq file (open fileName "w"))
  (if (null file)
    nil
    (progn
      (write-line "JUSTIEREINRICHTUNGEN" file)
      (write-line "JUSTNR;TYP;ANZAHL" file)

      ;; Originale nummerierte Typen zuerst.
      (foreach record
        (vl-sort typList
          '(lambda (a b)
             (<
               (atoi (car (JX17-Split (car a) "|")))
               (atoi (car (JX17-Split (car b) "|"))))))
        (setq parts (JX17-Split (car record) "|"))
        (write-line
          (strcat
            (car parts) ";"
            (cadr parts) ";"
            (itoa (cdr record)))
          file))

      ;; Danach Befestigungen ohne POS.
      (foreach record (JX17-SortNoPosRows noPosRows)
        (write-line
          (strcat ";" (car record) ";"
            (if (caddr record)
              "MENGE PRUEFEN"
              (itoa (cadr record))))
          file))

      (write-line "" file)
      (write-line "UNTERBAUGRUPPEN" file)
      (write-line
        "POSITION;MENGE;KARTUSCHEN 500ML;BEMERKUNG"
        file)

      (foreach record
        (vl-sort posList
          '(lambda (a b)
             (< (atoi (car a)) (atoi (car b)))))
        (setq quantityText (JX17-ExportQuantity record))
        (setq cartridgeText (JX17-ExportCartridges record))
        (setq noteText (JX17-ExportNote (car record)))
        (write-line
          (strcat
            (car record) ";"
            quantityText ";"
            cartridgeText ";"
            noteText)
          file))

      (close file)
      (foreach record (reverse warnings)
        (princ (strcat "\n[JUSTEXPORT] " record)))
      T)))

(defun c:JUSTEXPORT
  (/ p1 p2 selection document originalData typList posList choice
   noPosP1 noPosP2 noPosSelection noPosData noPosRows noPosTotals
   warnings record fileName)

  ;; Modul A zuerst, interaktive Auswahl wie JUSTNUM/JUSTSYNC.

(prompt "\nFP-Bloecke waehlen: ")

(setq selection
  (ssget
    '((0 . "INSERT"))
  )
)

(if (not selection)

  (alert "Keine FP-Bloecke gefunden.")

  (progn
          (setq document
            (vla-get-ActiveDocument (vlax-get-acad-object)))
          (setq originalData (JX17-RunOriginal selection document))
          (setq typList (nth 0 originalData))
          (setq posList (nth 1 originalData))
          (princ
            (strcat "\n[JUSTEXPORT] Originalprozess fertig: "
                    (itoa (length typList)) " Typzeilen."))

          ;; Modul B nur bei Ja.
          (setq noPosRows nil noPosTotals nil warnings nil)
          (princ
            "\nBefestigungen ohne POS beruecksichtigen?\n1 = Ja\n2 = Nein")
          (setq choice (JX17-Choice))
          (if (= choice 1)
            (progn
              (setq noPosP1
                (getpoint "\nErste Ecke Befestigungen ohne POS: "))
              (if noPosP1
                (setq noPosP2
                  (getcorner noPosP1 "\nGegenecke: ")))
              (if (and noPosP1 noPosP2)
                (progn
                  (setq noPosSelection
                    (ssget "_C" noPosP1 noPosP2
                      '((0 . "INSERT"))))
                  (setq noPosData (JX17-RunNoPos noPosSelection))
                  (setq noPosRows (nth 0 noPosData))
                  (setq noPosTotals (nth 1 noPosData))
                  (setq warnings (nth 2 noPosData))
                  (princ
                    (strcat "\n[JUSTEXPORT] Prozess Befestigungen ohne POS fertig: "
                            (itoa (nth 3 noPosData)) " Typenschilder."))))))

          ;; Erst jetzt Modul C: Materialpositionen addieren.
          (foreach record noPosTotals
            (setq posList
              (JX17-Add (car record) (cdr record) posList)))

          ;; Originale feste Positionen aus V1.1.
          (setq posList (JX17-Ensure "49" 0 posList))
          (setq posList (JX17-Set "100" 1 posList))
          (setq posList (JX17-Set "105" 0 posList))
          (setq posList (JX17-Set "200" 1 posList))

          (setq fileName
            (getfiled "Gemeinsame CSV speichern"
                      "Stuecklisten_Export_REVXX.csv" "csv" 1))
          (if fileName
            (if (JX17-WriteCsv
                  fileName typList noPosRows posList warnings)
              (alert
                (strcat "Gemeinsamer Export erfolgreich erstellt:\n\n"
                        fileName))
              (alert "CSV-Datei konnte nicht geoeffnet werden."))
            (princ "\nSpeichern abgebrochen.")))))
  (princ)

(princ "\nJUSTEXPORT V1.18 STABIL/FREIGEGEBEN geladen. Befehl: JUSTEXPORT")
(princ)
