(vl-load-com)

;;; ============================================================
;;; JUSTEXPORT V1.19
;;; Ein Befehl, eine Datei, eine gemeinsame CSV.
;;;
;;; Modul A: regulaere Auswertung nach JUSTEXPORT V1.1
;;; Modul B: Befestigungen ohne POS nach JUSTEXPORTSONDER V0.5
;;; Modul C: Zusammenfuehrung erst nach Abschluss beider Module
;;;
;;; Aenderungen gegenueber V1.18:
;;; 1. Festwerte 100/105/200 ueberschreiben gezaehlte Mengen nicht
;;;    mehr stillschweigend: es wird eine Warnung ausgegeben.
;;; 2. Beschreibungen ohne POS behalten ihre Originalschreibweise
;;;    (vorher GROSSBUCHSTABEN durch strcase im Zeilenschluessel).
;;; 3. CSV-Felder mit Semikolon oder Anfuehrungszeichen werden
;;;    CSV-konform maskiert.
;;; 4. Modul A nutzt denselben STUECKLISTE-Parser (JX19-ParseParts)
;;;    wie Modul B, inklusive Attribut-Trim.
;;; 5. STUECKLISTE-Pruefhinweis erscheint auch als Marker in der
;;;    CSV-Zeile, nicht nur auf der Konsole.
;;; 6. Warnungen erscheinen direkt nach der Auswertung, vor dem
;;;    Speicherdialog, also auch bei Speicherabbruch.
;;; Zusaetzlich: Enter bei der Ja/Nein-Abfrage waehlt Vorgabe Nein,
;;; Abbruch der FP-Auswahl meldet klarer Text statt Alert, unbenutzte
;;; Lokale entfernt, JUSTNR-Sortierung mit alphabetischem Tie-Break.
;;; ============================================================

(defun JX19-Split (text separator / position result)
  (while (setq position (vl-string-search separator text))
    (setq result (cons (substr text 1 position) result))
    (setq text (substr text (+ position (strlen separator) 1))))
  (reverse (cons text result)))

(defun JX19-Add (key value data / old)
  (if (setq old (assoc key data))
    (subst (cons key (+ value (cdr old))) old data)
    (cons (cons key value) data)))

(defun JX19-Set (key value data / old)
  (if (setq old (assoc key data))
    (subst (cons key value) old data)
    (cons (cons key value) data)))

(defun JX19-Ensure (key value data)
  (if (assoc key data) data (cons (cons key value) data)))

(defun JX19-Name (object)
  (if (vlax-property-available-p object 'EffectiveName)
    (vla-get-EffectiveName object)
    (vla-get-Name object)))

(defun JX19-Trim (text)
  (vl-string-trim " " (if text text "")))

(defun JX19-Integer (text / clean index character valid)
  (setq clean (JX19-Trim text))
  (setq index 1 valid (/= clean ""))
  (while (and valid (<= index (strlen clean)))
    (setq character (substr clean index 1))
    (if (not (wcmatch character "#")) (setq valid nil))
    (setq index (1+ index)))
  (if valid (atoi clean) nil))

(defun JX19-Attribute (object tag / value attribute)
  (setq value nil tag (strcase tag))
  (if (and (vlax-property-available-p object 'HasAttributes)
           (= :vlax-true (vla-get-HasAttributes object)))
    (foreach attribute (vlax-invoke object 'GetAttributes)
      (if (and (null value)
               (= (strcase (vla-get-TagString attribute)) tag))
        (setq value (JX19-Trim (vla-get-TextString attribute))))))
  value)

(defun JX19-ParseParts (text / result item equalPosition position quantity)
  (setq result nil)
  (if text
    (foreach item (JX19-Split text ";")
      (setq item (JX19-Trim item))
      (setq equalPosition (vl-string-search "=" item))
      (if equalPosition
        (progn
          (setq position
            (JX19-Trim (substr item 1 equalPosition)))
          (setq quantity
            (JX19-Integer (substr item (+ equalPosition 2))))
          (if (and (JX19-Integer position) quantity (> quantity 0))
            (setq result (JX19-Add position quantity result)))))))
  result)

;; Enter waehlt die Vorgabe Nein.
(defun JX19-Choice (/ value)
  (setq value nil)
  (while (not (member value '(1 2)))
    (setq value (getint "\nAuswahl [1=Ja/2=Nein] <2>: "))
    (if (null value) (setq value 2)))
  value)

(defun JX19-Cartridges (millilitres)
  (if (> millilitres 0)
    (fix (/ (+ millilitres 499.0) 500.0))
    0))

(defun JX19-MlPositionP (position)
  (or (= position "99") (= position "103")))

(defun JX19-ExportQuantity (record)
  (cond
    ((= (car record) "105") "3 je Konsole")
    ((JX19-MlPositionP (car record))
     (strcat (itoa (cdr record)) " ml"))
    (T (itoa (cdr record)))))

(defun JX19-ExportCartridges (record)
  (if (JX19-MlPositionP (car record))
    (itoa (JX19-Cartridges (cdr record)))
    ""))

(defun JX19-ExportNote (position)
  (cond
    ((= position "49") "geschaetzte Mengen und Moertel nicht vergessen")
    ((= position "99") "Hilti-HIT-HY200A")
    ((= position "100") "Immer als Z Position in der Stueckliste angeben")
    ((= position "103") "HIT-RE500-V3")
    ((= position "105") "Es sind pro Roboterkonsole 3 Saecke anzugeben")
    ((= position "200") "Immer als Z Position in der Stueckliste angeben")
    (T "")))

;; CSV-Maskierung fuer Felder mit ; oder ".
(defun JX19-EscapeQuotes (text)
  (if (vl-string-search "\"" text)
    (JX19-EscapeQuotes (vl-string-subst "\"\"" "\"" text))
    text))

(defun JX19-Field (text)
  (setq text (if text text ""))
  (if (or (vl-string-search ";" text) (vl-string-search "\"" text))
    (strcat "\"" (JX19-EscapeQuotes text) "\"")
    text))

;; Warnungen sichtbar machen, unabhaengig vom Speichern.
(defun JX19-PrintWarnings (warnings / record)
  (foreach record (reverse warnings)
    (princ (strcat "\n[JUSTEXPORT] " record))))

;;; ============================================================
;;; MODUL A - ORIGINALPROZESS V1.1
;;; Rueckgabe: (typList posList)
;;; ============================================================
(defun JX19-RunOriginal
  (selection document / blocks index entity object blockName
   blockDefinition nested typ justnr parts typList posList)
  (setq blocks (vla-get-Blocks document))
  (setq index 0 typList nil posList nil)
  (while (< index (sslength selection))
    (setq entity (ssname selection index))
    (setq object (vlax-ename->vla-object entity))
    (setq blockName (JX19-Name object))
    (if (wcmatch (strcase blockName) "FP[-_]*")
      (progn
        (setq blockDefinition (vla-Item blocks blockName))
        (vlax-for nested blockDefinition
          (if
            (and
              (= "AcDbBlockReference" (vla-get-ObjectName nested))
              (vlax-property-available-p nested 'HasAttributes)
              (= :vlax-true (vla-get-HasAttributes nested)))
            (progn
              (setq typ (JX19-Attribute nested "TYP")
                    justnr (JX19-Attribute nested "JUSTNR")
                    parts (JX19-ParseParts
                            (JX19-Attribute nested "STUECKLISTE")))
              (if (and typ justnr (/= typ "") (/= justnr ""))
                (setq typList
                  (JX19-Add (strcat justnr "|" typ) 1 typList)))
              (foreach part parts
                (setq posList
                  (JX19-Add (car part) (cdr part) posList))))))))
    ;; Index IMMER erhoehen, auch bei Nicht-FP-Bloecken.
    (setq index (1+ index)))
  (list typList posList))

;;; ============================================================
;;; MODUL B - BEFESTIGUNGEN OHNE POS, LOGIK V0.5
;;; Rueckgabe: (rows totals warnings found)
;;; rows: (GROSSKEY menge pruefflag originaltext)
;;; ============================================================
(defun JX19-ReadNoPos
  (object / description amount parts warning)
  (if (/= (strcase (JX19-Name object))
          "TYPENSCHILD_JUSTIERTYPEN_OHNE_NUMMER")
    nil
    (progn
      (setq description (JX19-Attribute object "BEZ.DEUTSCH"))
      (setq amount (JX19-Integer (JX19-Attribute object "MENGE")))
      (setq parts
        (JX19-ParseParts (JX19-Attribute object "STUECKLISTE")))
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

(defun JX19-AddNoPosRow
  (description amount check rows / key old)
  (setq key (strcase description))
  (setq old (assoc key rows))
  (if old
    (subst
      (list key (+ (cadr old) amount)
            (or (caddr old) check)
            (nth 3 old))
      old rows)
    (cons (list key amount check description) rows)))

(defun JX19-RunNoPos
  (selection / index object item description amount parts warning
   part rows totals warnings found)
  (setq index 0 rows nil totals nil warnings nil found 0)
  (if selection
    (repeat (sslength selection)
      (setq object
        (vlax-ename->vla-object (ssname selection index)))
      (setq item (JX19-ReadNoPos object))
      (if item
        (progn
          (setq description (nth 0 item)
                amount (nth 1 item)
                parts (nth 2 item)
                warning (nth 3 item)
                found (1+ found))
          (setq rows
            (JX19-AddNoPosRow
              description amount
              (or (= amount 0) (and (> amount 0) (null parts)))
              rows))
          (if warning
            (setq warnings (cons warning warnings)))
          (if (and (> amount 0) parts)
            (foreach part parts
              (setq totals
                (JX19-Add
                  (car part)
                  (* amount (cdr part))
                  totals))))))
      (setq index (1+ index))))
  (list rows totals warnings found))

(defun JX19-SortNoPosRows (rows)
  (vl-sort rows
    '(lambda (a b)
       (< (strcase (car a)) (strcase (car b))))))

;;; ============================================================
;;; MODUL C - NUR ZUSAMMENFUEHRUNG UND GEMEINSAME CSV
;;; ============================================================
(defun JX19-WriteCsv
  (fileName typList noPosRows posList / file record
   quantityText cartridgeText noteText parts rowNote)
  (setq file (open fileName "w"))
  (if (null file)
    nil
    (progn
      (write-line "JUSTIEREINRICHTUNGEN" file)
      (write-line "JUSTNR;TYP;ANZAHL" file)

      ;; Nummerierte Typen: Sortierung numerisch nach JUSTNR,
      ;; bei Gleichstand alphabetisch.
      (foreach record
        (vl-sort typList
          '(lambda (a b / an bn at bt)
             (setq an (atoi (car (JX19-Split (car a) "|")))
                   bn (atoi (car (JX19-Split (car b) "|")))
                   at (cadr (JX19-Split (car a) "|"))
                   bt (cadr (JX19-Split (car b) "|")))
             (if (= an bn) (< at bt) (< an bn))))
        (setq parts (JX19-Split (car record) "|"))
        (write-line
          (strcat
            (JX19-Field (car parts)) ";"
            (JX19-Field (cadr parts)) ";"
            (itoa (cdr record)))
          file))

      ;; Befestigungen ohne POS, mit Originalschreibweise.
      (foreach record (JX19-SortNoPosRows noPosRows)
        (setq rowNote
          (cond
            ((= (cadr record) 0) "MENGE PRUEFEN")
            ((caddr record) "STUECKLISTE PRUEFEN")
            (T (itoa (cadr record)))))
        (write-line
          (strcat ";"
            (JX19-Field (nth 3 record)) ";"
            rowNote)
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
        (setq quantityText (JX19-ExportQuantity record))
        (setq cartridgeText (JX19-ExportCartridges record))
        (setq noteText (JX19-ExportNote (car record)))
        (write-line
          (strcat
            (car record) ";"
            quantityText ";"
            cartridgeText ";"
            noteText)
          file))

      (close file)
      T)))

(defun c:JUSTEXPORT
  (/ selection document originalData typList posList choice
   noPosP1 noPosP2 noPosSelection noPosData noPosRows noPosTotals
   warnings record fixed counted fileName)

  ;; Modul A zuerst, interaktive Auswahl wie JUSTNUM/JUSTSYNC.
  (prompt "\nFP-Bloecke waehlen: ")
  (setq selection (ssget '((0 . "INSERT"))))
  (if (not selection)
    (princ "\n[JUSTEXPORT] FP-Auswahl abgebrochen oder leer.")
    (progn
      (setq document
        (vla-get-ActiveDocument (vlax-get-acad-object)))
      (setq originalData (JX19-RunOriginal selection document))
      (setq typList (nth 0 originalData)
            posList (nth 1 originalData))
      (princ
        (strcat "\n[JUSTEXPORT] Originalprozess fertig: "
                (itoa (length typList)) " Typzeilen."))

      ;; Modul B nur bei Ja.
      (setq noPosRows nil noPosTotals nil warnings nil)
      (setq choice (JX19-Choice))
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
              (setq noPosData (JX19-RunNoPos noPosSelection))
              (setq noPosRows (nth 0 noPosData)
                    noPosTotals (nth 1 noPosData)
                    warnings (nth 2 noPosData))
              (princ
                (strcat "\n[JUSTEXPORT] Prozess Befestigungen ohne POS fertig: "
                        (itoa (nth 3 noPosData)) " Typenschilder."))))))

      ;; Erst jetzt Modul C: Materialpositionen addieren.
      (foreach record noPosTotals
        (setq posList
          (JX19-Add (car record) (cdr record) posList)))

      ;; Festwerte 100/105/200: Ueberschreiben nur mit Warnung.
      (foreach fixed '(("100" . 1) ("105" . 0) ("200" . 1))
        (setq counted (cdr (assoc (car fixed) posList)))
        (if (and counted (/= counted (cdr fixed)))
          (setq warnings
            (cons
              (strcat "Position " (car fixed)
                      ": gezaehlte Menge " (itoa counted)
                      " wurde durch den Festwert "
                      (itoa (cdr fixed)) " ersetzt.")
              warnings))))

      ;; Originale feste Positionen aus V1.1.
      (setq posList (JX19-Ensure "49" 0 posList))
      (setq posList (JX19-Set "100" 1 posList))
      (setq posList (JX19-Set "105" 0 posList))
      (setq posList (JX19-Set "200" 1 posList))

      ;; Warnungen vor dem Speicherdialog ausgeben.
      (JX19-PrintWarnings warnings)

      (setq fileName
        (getfiled "Gemeinsame CSV speichern"
                  "Stuecklisten_Export_REVXX.csv" "csv" 1))
      (if fileName
        (if (JX19-WriteCsv
              fileName typList noPosRows posList)
          (alert
            (strcat "Gemeinsamer Export erfolgreich erstellt:\n\n"
                    fileName))
          (alert "CSV-Datei konnte nicht geoeffnet werden. Eventuell ist sie noch in Excel geoeffnet."))
        (princ "\nSpeichern abgebrochen."))
      (princ))))

(princ "\nJUSTEXPORT V1.19 geladen. Befehl: JUSTEXPORT")
(princ)
