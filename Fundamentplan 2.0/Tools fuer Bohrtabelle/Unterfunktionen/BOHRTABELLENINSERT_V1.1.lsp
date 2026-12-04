(vl-load-com)

;; ============================================================
;; BOHRTABELLENINSERT V1.1
;;
;; 1 = Tabelle absetzen
;; 2 = Tabelleneinstellung
;;
;; Voraussetzung: BOHREXPORT V1.11 muss geladen sein.
;; Verwendet dieselbe DWG-Revisionshistorie FP_BOHRREV_HISTORY.
;; Performance:
;; - Attribute je Block nur einmal lesen (BEX-AnalyseBlock)
;; - Filterung aus RAM-Cache
;; - raeumlicher GEHOERT_ZU-Index aus BOHREXPORT V1.11
;; - unterdrueckte Tabellenregeneration waehrend der Befuellung
;; - nur ein abschliessendes REGEN
;; ============================================================

(defun BT-GetReal (name default / wert)
  (setq wert (getenv name)) (if wert (atof wert) default))
(defun BT-GetInt (name default / wert)
  (setq wert (getenv name)) (if wert (atoi wert) default))
(defun BT-SaveReal (name wert) (setenv name (rtos wert 2 8)))
(defun BT-SaveInt (name wert) (setenv name (itoa wert)))

(defun BT-AskPositiveReal (meldung vorgabe / wert fertig)
  (setq fertig nil)
  (while (not fertig)
    (setq wert (getreal (strcat "\n" meldung " <" (rtos vorgabe 2 2) ">: ")))
    (cond ((null wert) (setq wert vorgabe fertig T))
          ((> wert 0.0) (setq fertig T))
          (T (princ "\nBitte einen Wert groesser als 0 eingeben."))))
  wert)

(defun BT-AskColumns (vorgabe / wert fertig)
  (setq fertig nil)
  (while (not fertig)
    (setq wert (getint (strcat "\nAnzahl Tabellen nebeneinander [1-3] <"
                               (itoa vorgabe) ">: ")))
    (cond ((null wert) (setq wert vorgabe fertig T))
          ((and (>= wert 1) (<= wert 3)) (setq fertig T))
          (T (princ "\nBitte 1, 2 oder 3 eingeben."))))
  wert)

(defun BT-ShowPreview (pMin pMax / ent)
  (setq ent
    (entmakex
      (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") '(100 . "AcDbPolyline")
            '(90 . 4) '(70 . 1) '(62 . 3)
            (cons 10 (list (car pMin) (cadr pMin)))
            (cons 10 (list (car pMax) (cadr pMin)))
            (cons 10 (list (car pMax) (cadr pMax)))
            (cons 10 (list (car pMin) (cadr pMax))))))
  (if ent
    (progn (redraw ent 3)
           (getstring T "\nMarkierte Flaeche pruefen. ENTER zum Speichern: ")
           (entdel ent) (redraw))))

(defun BT-MainSet
  (/ *error* old layoutName p1 p2 pMin pMax pageWidth pageHeight
   columnsPerPage textHeight rowHeight titleHeight headerHeight tableGap pageGap
   tableWidth usableDataHeight rowsPerTable rowsPerPage)
  (defun *error* (msg)
    (if old (setvar "CMDECHO" old))
    (if (and msg (/= msg "Function cancelled") (/= msg "quit / exit abort"))
      (princ (strcat "\nFehler in Tabelleneinstellung: " msg))) (princ))
  (setq old (getvar "CMDECHO")) (setvar "CMDECHO" 0)
  (if (/= 0 (getvar "TILEMODE"))
    (princ "\nTabelleneinstellung muss auf einem Papierlayout ausgefuehrt werden.")
    (progn
      (setq layoutName (getvar "CTAB"))
      (princ (strcat "\nAktives Layout: " layoutName))
      (setq p1 (getpoint "\nErste Ecke der nutzbaren A0-Tabellenflaeche waehlen: "))
      (if p1 (setq p2 (getcorner p1 "\nGegenueberliegende Ecke waehlen: ")))
      (if (and p1 p2)
        (progn
          (setq pMin (list (min (car p1) (car p2)) (min (cadr p1) (cadr p2)) 0.0)
                pMax (list (max (car p1) (car p2)) (max (cadr p1) (cadr p2)) 0.0)
                pageWidth (- (car pMax) (car pMin))
                pageHeight (- (cadr pMax) (cadr pMin)))
          (if (or (<= pageWidth 0.0) (<= pageHeight 0.0))
            (princ "\nDie gewaehlte Flaeche besitzt keine gueltige Groesse.")
            (progn
              (BT-ShowPreview pMin pMax)
              (setq columnsPerPage (BT-AskColumns (BT-GetInt "FP_BOHRTAB_COLUMNS_PER_PAGE" 2))
                    textHeight (BT-AskPositiveReal "Texthoehe" (BT-GetReal "FP_BOHRTAB_TEXT_HEIGHT" 3.5))
                    rowHeight (BT-AskPositiveReal "Hoehe einer Datenzeile" (BT-GetReal "FP_BOHRTAB_ROW_HEIGHT" 7.0))
                    titleHeight (BT-AskPositiveReal "Hoehe der Titelzeile" (BT-GetReal "FP_BOHRTAB_TITLE_HEIGHT" 10.0))
                    headerHeight (BT-AskPositiveReal "Hoehe der Spaltenkopfzeile" (BT-GetReal "FP_BOHRTAB_HEADER_HEIGHT" 10.0))
                    tableGap (BT-AskPositiveReal "Abstand zwischen Tabellen" (BT-GetReal "FP_BOHRTAB_TABLE_GAP" 10.0))
                    pageGap (BT-AskPositiveReal "Abstand zwischen Seitengruppen im Modell" (BT-GetReal "FP_BOHRTAB_PAGE_GAP" 200.0))
                    tableWidth (/ (- pageWidth (* (1- columnsPerPage) tableGap)) columnsPerPage)
                    usableDataHeight (- pageHeight titleHeight headerHeight)
                    rowsPerTable (max 1 (fix (/ usableDataHeight rowHeight)))
                    rowsPerPage (* rowsPerTable columnsPerPage))
              (BT-SaveReal "FP_BOHRTAB_PAGE_WIDTH" pageWidth)
              (BT-SaveReal "FP_BOHRTAB_PAGE_HEIGHT" pageHeight)
              (BT-SaveReal "FP_BOHRTAB_TABLE_WIDTH" tableWidth)
              (BT-SaveReal "FP_BOHRTAB_TEXT_HEIGHT" textHeight)
              (BT-SaveReal "FP_BOHRTAB_ROW_HEIGHT" rowHeight)
              (BT-SaveReal "FP_BOHRTAB_TITLE_HEIGHT" titleHeight)
              (BT-SaveReal "FP_BOHRTAB_HEADER_HEIGHT" headerHeight)
              (BT-SaveReal "FP_BOHRTAB_TABLE_GAP" tableGap)
              (BT-SaveReal "FP_BOHRTAB_PAGE_GAP" pageGap)
              (BT-SaveInt "FP_BOHRTAB_COLUMNS_PER_PAGE" columnsPerPage)
              (BT-SaveInt "FP_BOHRTAB_ROWS_PER_TABLE" rowsPerTable)
              (BT-SaveInt "FP_BOHRTAB_ROWS_PER_PAGE" rowsPerPage)
              (setenv "FP_BOHRTAB_SOURCE_LAYOUT" layoutName)
              (princ (strcat "\nGespeichert: " (rtos pageWidth 2 2) " x "
                             (rtos pageHeight 2 2) ", Tabellen/Seite: "
                             (itoa columnsPerPage) ", Zeilen/Tabelle: "
                             (itoa rowsPerTable))))))
        (princ "\nTabelleneinstellung wurde ohne Speicherung beendet."))))
  (setvar "CMDECHO" old) (princ))

(defun BT-CeilDiv (anzahl teiler)
  (if (and (> anzahl 0) (> teiler 0)) (fix (/ (+ anzahl teiler -1) teiler)) 0))
(defun BT-ListSlice (liste startIndex anzahl / i rest ergebnis)
  (setq i 0 rest liste ergebnis nil)
  (while (and rest (< i startIndex)) (setq rest (cdr rest) i (1+ i)))
  (setq i 0)
  (while (and rest (< i anzahl))
    (setq ergebnis (cons (car rest) ergebnis) rest (cdr rest) i (1+ i)))
  (reverse ergebnis))
(defun BT-Pad3 (nummer / text)
  (setq text (itoa nummer))
  (while (< (strlen text) 3) (setq text (strcat "0" text))) text)
(defun BT-TryInvoke (obj method args)
  (vl-catch-all-apply 'vlax-invoke (append (list obj method) args)))
(defun BT-TryPut (obj property value)
  (vl-catch-all-apply 'vlax-put-property (list obj property value)))
(defun BT-SetCellText (tableObj row col text)
  (BT-TryInvoke tableObj 'SetText (list row col (if text text ""))))
(defun BT-SetCellAlignment (tableObj row col alignment)
  (BT-TryInvoke tableObj 'SetCellAlignment (list row col alignment)))
(defun BT-SetRowHeight (tableObj row height)
  (BT-TryInvoke tableObj 'SetRowHeight (list row height)))
(defun BT-SetColumnWidth (tableObj col width)
  (BT-TryInvoke tableObj 'SetColumnWidth (list col width)))
(defun BT-SetColumnWidths (tableObj tableWidth)
  (BT-SetColumnWidth tableObj 0 (* tableWidth 0.10))
  (BT-SetColumnWidth tableObj 1 (* tableWidth 0.40))
  (BT-SetColumnWidth tableObj 2 (* tableWidth 0.12))
  (BT-SetColumnWidth tableObj 3 (* tableWidth 0.12))
  (BT-SetColumnWidth tableObj 4 (* tableWidth 0.12))
  (BT-SetColumnWidth tableObj 5 (* tableWidth 0.14)))

(defun BT-CreateTable
  (modelSpace insertionPoint tableData tableNumber totalTables pageNumber
   tableWidth textHeight rowHeight titleHeight headerHeight
   / rowCount tableObj row ds titleText)
  (setq rowCount (+ 2 (length tableData))
        tableObj (vla-AddTable modelSpace (vlax-3d-point insertionPoint)
                               rowCount 6 rowHeight (/ tableWidth 6.0)))
  (BT-TryPut tableObj 'RegenerateTableSuppressed :vlax-true)
  (BT-SetColumnWidths tableObj tableWidth)
  (BT-SetRowHeight tableObj 0 titleHeight)
  (BT-SetRowHeight tableObj 1 headerHeight)
  (setq row 2)
  (repeat (length tableData) (BT-SetRowHeight tableObj row rowHeight) (setq row (1+ row)))
  (BT-TryInvoke tableObj 'SetTextHeight (list 1 textHeight))
  (BT-TryInvoke tableObj 'SetTextHeight (list 2 textHeight))
  (BT-TryInvoke tableObj 'SetTextHeight (list 4 textHeight))
  (BT-TryInvoke tableObj 'MergeCells (list 0 0 0 5))
  (setq titleText (strcat "BOHRTABELLE " (BT-Pad3 tableNumber) "/"
                          (BT-Pad3 totalTables) "   SEITE " (BT-Pad3 pageNumber)))
  (BT-SetCellText tableObj 0 0 titleText)
  (BT-SetCellAlignment tableObj 0 0 5)
  (BT-SetCellText tableObj 1 0 "POS")
  (BT-SetCellText tableObj 1 1 "BEZEICHNUNG")
  (BT-SetCellText tableObj 1 2 "X")
  (BT-SetCellText tableObj 1 3 "Y")
  (BT-SetCellText tableObj 1 4 "Z")
  (BT-SetCellText tableObj 1 5 "GEHOERT_ZU")
  (setq row 0)
  (while (< row 6) (BT-SetCellAlignment tableObj 1 row 5) (setq row (1+ row)))
  (setq row 2)
  (foreach ds tableData
    (BT-SetCellText tableObj row 0 (itoa (nth 0 ds)))
    (BT-SetCellText tableObj row 1 (nth 1 ds))
    (BT-SetCellText tableObj row 2 (BEX-NumDE (nth 2 ds)))
    (BT-SetCellText tableObj row 3 (BEX-NumDE (nth 3 ds)))
    (BT-SetCellText tableObj row 4 (BEX-NumDE (nth 4 ds)))
    (BT-SetCellText tableObj row 5 (nth 6 ds))
    (BT-SetCellAlignment tableObj row 0 5)
    (BT-SetCellAlignment tableObj row 1 4)
    (BT-SetCellAlignment tableObj row 2 5)
    (BT-SetCellAlignment tableObj row 3 5)
    (BT-SetCellAlignment tableObj row 4 5)
    (BT-SetCellAlignment tableObj row 5 5)
    (setq row (1+ row)))
  (BT-TryPut tableObj 'RegenerateTableSuppressed :vlax-false)
  (vla-Update tableObj)
  tableObj)

(defun BT-MainInsert
  (/ *error* old acadObjekt document modelSpace pageWidth pageHeight tableWidth
   textHeight rowHeight titleHeight headerHeight tableGap pageGap columnsPerPage
   rowsPerTable pEcke1 pEcke2 ssBereich ssLinien filterArt filterTag listenName
   filterListe filterWert zielWert auswahl i j ent obj ln analyse rohDaten
   exportRohDaten alleDaten exportDaten p0UCS p0 verbindungen tol cellSize spatial
   p1 p2 pos1 pos2 ds verbindung text insertionUCS insertionWCS insertionPoint
   totalRecords totalTables totalPages tableNumber pageIndex slotIndex startIndex
   tableData createdTables revisionHistory currentMax startZeit)
  (defun *error* (msg)
    (if old (setvar "CMDECHO" old))
    (BEX-ReleaseSpatialIndex spatial)
    (if (and msg (/= msg "Function cancelled") (/= msg "quit / exit abort"))
      (princ (strcat "\nFehler in Tabelle absetzen: " msg))) (princ))
  (setq old (getvar "CMDECHO") spatial nil startZeit (getvar "MILLISECS"))
  (setvar "CMDECHO" 0)
  (if (/= 1 (getvar "TILEMODE"))
    (princ "\nTabelle absetzen muss im Modellbereich ausgefuehrt werden.")
    (progn
      (setq pageWidth (BT-GetReal "FP_BOHRTAB_PAGE_WIDTH" 0.0)
            pageHeight (BT-GetReal "FP_BOHRTAB_PAGE_HEIGHT" 0.0)
            tableWidth (BT-GetReal "FP_BOHRTAB_TABLE_WIDTH" 0.0)
            textHeight (BT-GetReal "FP_BOHRTAB_TEXT_HEIGHT" 3.5)
            rowHeight (BT-GetReal "FP_BOHRTAB_ROW_HEIGHT" 7.0)
            titleHeight (BT-GetReal "FP_BOHRTAB_TITLE_HEIGHT" 10.0)
            headerHeight (BT-GetReal "FP_BOHRTAB_HEADER_HEIGHT" 10.0)
            tableGap (BT-GetReal "FP_BOHRTAB_TABLE_GAP" 10.0)
            pageGap (BT-GetReal "FP_BOHRTAB_PAGE_GAP" 200.0)
            columnsPerPage (BT-GetInt "FP_BOHRTAB_COLUMNS_PER_PAGE" 0)
            rowsPerTable (BT-GetInt "FP_BOHRTAB_ROWS_PER_TABLE" 0))
      (if (or (<= pageWidth 0.0) (<= pageHeight 0.0) (<= tableWidth 0.0)
              (<= columnsPerPage 0) (<= rowsPerTable 0))
        (princ "\nKeine Tabelleneinstellungen vorhanden. Zuerst Funktion 2 ausfuehren.")
        (progn
          (setq acadObjekt (vlax-get-acad-object)
                document (vla-get-ActiveDocument acadObjekt)
                modelSpace (vla-get-ModelSpace document)
                pEcke1 (getpoint "\nErste Ecke des Exportbereichs waehlen: "))
          (if pEcke1 (setq pEcke2 (getcorner pEcke1 "\nGegenueberliegende Ecke waehlen: ")))
          (if (and pEcke1 pEcke2)
            (progn
              (setq ssBereich (ssget "_W" pEcke1 pEcke2 '((0 . "INSERT") (66 . 1))))
              (if ssBereich
                (progn
                  (initget "Bezeichnung Station")
                  (setq filterArt (getkword "\nFiltern nach [Bezeichnung/Station] <Bezeichnung>: "))
                  (if (null filterArt) (setq filterArt "Bezeichnung"))
                  (if (= filterArt "Station")
                    (setq filterTag "STATIONSBEZEICHNUNG" listenName "Stationen")
                    (setq filterTag "BEZEICHNUNG" listenName "Bezeichnungen"))
                  ;; Einmaliger Attribut-Cache.
                  (princ "\nBohrpunktdaten werden einmalig eingelesen ...")
                  (setq rohDaten nil filterListe nil i 0)
                  (repeat (sslength ssBereich)
                    (setq ent (ssname ssBereich i)
                          obj (vlax-ename->vla-object ent)
                          analyse (BEX-AnalyseBlock obj))
                    (if analyse
                      (progn
                        (setq rohDaten (cons analyse rohDaten)
                              filterWert (if (= filterTag "STATIONSBEZEICHNUNG")
                                            (nth 2 analyse) (nth 1 analyse)))
                        (if (/= (BEX-TrimText filterWert) "")
                          (setq filterListe
                            (BEX-AddUniqueString
                              (BEX-CleanCsvText (BEX-TrimText filterWert))
                              filterListe)))))
                    (setq i (1+ i)))
                  (if (and rohDaten filterListe)
                    (progn
                      (setq filterListe (acad_strlsort filterListe))
                      (princ (strcat "\nGefundene " listenName ":\n0 - ALLE"))
                      (setq i 1)
                      (foreach filterWert filterListe
                        (princ (strcat "\n" (itoa i) " - " filterWert))
                        (setq i (1+ i)))
                      (setq auswahl
                        (getint (strcat "\nNummer waehlen [0-"
                                       (itoa (length filterListe)) "]: ")))
                      (if (and auswahl (>= auswahl 0) (<= auswahl (length filterListe)))
                        (progn
                          (setq zielWert (if (> auswahl 0)
                                           (nth (1- auswahl) filterListe) nil)
                                exportRohDaten nil)
                          (foreach ds rohDaten
                            (setq filterWert (if (= filterTag "STATIONSBEZEICHNUNG")
                                                (nth 2 ds) (nth 1 ds)))
                            (if (or (null zielWert)
                                    (= (BEX-CleanCsvText filterWert) zielWert))
                              (setq exportRohDaten (cons ds exportRohDaten))))
                          (if exportRohDaten
                            (progn
                              (setq p0UCS (getpoint "\nNullpunkt waehlen: "))
                              (if p0UCS
                                (progn
                                  (setq p0 (trans p0UCS 1 0)
                                        revisionHistory (BEX-ReadRevisionHistory)
                                        currentMax (BEX-GetStoredBohrMax))
                                  (if rohDaten
                                    (if currentMax
                                      (setq currentMax
                                        (max currentMax (apply 'max (mapcar 'car rohDaten))))
                                      (setq currentMax (apply 'max (mapcar 'car rohDaten)))))
                                  ;; Exakt dasselbe REV-Menue und dieselbe Historie wie BOHREXPORT V1.11.
                                  (setq revisionHistory
                                    (BEX-PrepareRevisionHistory revisionHistory currentMax))
                                  (setq alleDaten
                                    (mapcar
                                      '(lambda (dat / punkt)
                                         (setq punkt (nth 4 dat))
                                         (list (nth 0 dat) (nth 3 dat)
                                               (- (car punkt) (car p0))
                                               (- (cadr punkt) (cadr p0))
                                               (- (caddr punkt) (caddr p0)) punkt))
                                      rohDaten))
                                  (setq exportDaten
                                    (mapcar
                                      (function
                                        (lambda (dat / punkt)
                                          (setq punkt (nth 4 dat))
                                          (list
                                            (nth 0 dat)
                                            (BEX-AppendRevision
                                              (nth 3 dat)
                                              (BEX-GetRevisionForPos
                                                (nth 0 dat) revisionHistory))
                                            (- (car punkt) (car p0))
                                            (- (cadr punkt) (cadr p0))
                                            (- (caddr punkt) (caddr p0))
                                            punkt)))
                                      exportRohDaten))
                                  (setq alleDaten (vl-sort alleDaten
                                    '(lambda (a b) (< (nth 0 a) (nth 0 b))))
                                        exportDaten (vl-sort exportDaten
                                    '(lambda (a b) (< (nth 0 a) (nth 0 b)))))
                                  ;; Schneller raeumlicher GEHOERT_ZU-Index.
                                  (setq verbindungen nil tol 0.5 cellSize tol)
                                  (princ "\nRaeumlicher Index wird aufgebaut ...")
                                  (setq spatial (BEX-BuildSpatialIndex alleDaten cellSize))
                                  (setq ssLinien
                                    (ssget "_X" '((0 . "LINE") (-4 . "<OR")
                                      (8 . "LG65_Mittellinien") (8 . "LG65_Bandenden")
                                      (-4 . "OR>"))))
                                  (if ssLinien
                                    (progn
                                      (setq j 0)
                                      (repeat (sslength ssLinien)
                                        (setq ln (vlax-ename->vla-object (ssname ssLinien j))
                                              p1 (vlax-get ln 'StartPoint)
                                              p2 (vlax-get ln 'EndPoint)
                                              pos1 (if spatial
                                                (BEX-GetNearestPosIndexed p1 spatial cellSize tol)
                                                (BEX-GetNearestPos p1 alleDaten tol))
                                              pos2 (if spatial
                                                (BEX-GetNearestPosIndexed p2 spatial cellSize tol)
                                                (BEX-GetNearestPos p2 alleDaten tol)))
                                        (if (and pos1 pos2 (/= pos1 pos2))
                                          (progn
                                            (setq verbindungen
                                              (BEX-AddConnection verbindungen pos1 pos2))
                                            (setq verbindungen
                                              (BEX-AddConnection verbindungen pos2 pos1))))
                                        (setq j (1+ j)))))
                                  (BEX-ReleaseSpatialIndex spatial) (setq spatial nil)
                                  (setq exportDaten
                                    (mapcar
                                      '(lambda (dat / verbindung text)
                                         (setq text "")
                                         (if (setq verbindung (assoc (nth 0 dat) verbindungen))
                                           (setq text
                                             (vl-string-right-trim "|"
                                               (apply 'strcat
                                                 (mapcar '(lambda (nr)
                                                   (strcat (itoa nr) "|"))
                                                   (cdr verbindung))))))
                                         (append dat (list text)))
                                      exportDaten))
                                  (setq insertionUCS
                                    (getpoint "\nEinfuegepunkt fuer die erste Tabellengruppe im Modell waehlen: "))
                                  (if insertionUCS
                                    (progn
                                      (setq insertionWCS (trans insertionUCS 1 0)
                                            totalRecords (length exportDaten)
                                            totalTables (BT-CeilDiv totalRecords rowsPerTable)
                                            totalPages (BT-CeilDiv totalTables columnsPerPage)
                                            tableNumber 1 createdTables 0)
                                      (while (<= tableNumber totalTables)
                                        (setq pageIndex (fix (/ (1- tableNumber) columnsPerPage))
                                              slotIndex (rem (1- tableNumber) columnsPerPage)
                                              startIndex (* (1- tableNumber) rowsPerTable)
                                              tableData (BT-ListSlice exportDaten startIndex rowsPerTable)
                                              insertionPoint
                                                (list
                                                  (+ (car insertionWCS)
                                                     (* pageIndex (+ pageWidth pageGap))
                                                     (* slotIndex (+ tableWidth tableGap)))
                                                  (cadr insertionWCS)
                                                  (caddr insertionWCS)))
                                        (BT-CreateTable modelSpace insertionPoint tableData
                                          tableNumber totalTables (1+ pageIndex)
                                          tableWidth textHeight rowHeight titleHeight headerHeight)
                                        (setq createdTables (1+ createdTables)
                                              tableNumber (1+ tableNumber)))
                                      (vla-Regen document acAllViewports)
                                      (princ (strcat "\nBohrpunkte: " (itoa totalRecords)
                                                     " | Tabellen: " (itoa createdTables)
                                                     " | A0-Seitengruppen: " (itoa totalPages)))
                                      (princ (strcat "\nLaufzeit: "
                                        (rtos (/ (- (getvar "MILLISECS") startZeit) 1000.0) 2 1)
                                        " Sekunden."))
                                      (princ "\nKeine POS und keine Attribute wurden veraendert."))
                                    (princ "\nKein Einfuegepunkt gewaehlt.")))
                                (princ "\nKein Nullpunkt gewaehlt.")))
                            (princ "\nKeine Bohrpunkte entsprechen dem Filter.")))
                        (princ "\nUngueltige Filterauswahl.")))
                    (princ "\nKeine gueltigen Bohrpunkte oder Filterwerte gefunden.")))
                (princ "\nKeine Blockreferenzen im gewaehlten Bereich gefunden.")))
            (princ "\nBereichsauswahl abgebrochen."))))))
  (setvar "CMDECHO" old)
  (BEX-ReleaseSpatialIndex spatial)
  (princ))

(defun c:BOHRTABELLENINSERT (/ auswahl)
  (vl-load-com)
  (princ "\n\n==========================================")
  (princ "\n BOHRTABELLENINSERT V1.1")
  (princ "\n==========================================")
  (princ "\n1 = Tabelle absetzen")
  (princ "\n2 = Tabelleneinstellung")
  (setq auswahl nil)
  (while (not (member auswahl '(1 2)))
    (setq auswahl (getint "\n\nFunktion waehlen [1-2]: "))
    (if (and auswahl (not (member auswahl '(1 2))))
      (princ "\nBitte eine Zahl zwischen 1 und 2 eingeben.")))
  (cond
    ((= auswahl 1)
     (if (= 1 (getvar "TILEMODE"))
       (BT-MainInsert)
       (princ "\nTabelle absetzen muss im Modellbereich ausgefuehrt werden.")))
    ((= auswahl 2)
     (if (= 0 (getvar "TILEMODE"))
       (BT-MainSet)
       (princ "\nTabelleneinstellung muss auf einem Papierlayout ausgefuehrt werden."))))
  (princ))

(princ "\nBOHRTABELLENINSERT V1.1 geladen.")
(princ "\nVoraussetzung: BOHREXPORT V1.11 geladen.")
(princ "\nBefehl: BOHRTABELLENINSERT")
(princ)
