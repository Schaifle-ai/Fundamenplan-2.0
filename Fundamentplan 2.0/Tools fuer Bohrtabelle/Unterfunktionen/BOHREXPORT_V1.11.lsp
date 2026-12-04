(vl-load-com)

;; ============================================================
;; BOHREXPORT V1.11
;;
;; Basis: BOHREXPORT V1.10; letzte gespeicherte Revision wird vor Neueingabe angezeigt
;; Performanceoptimierungen fuer grosse Zeichnungen:
;; - Mechanical-kompatibler Rasterindex ohne FLOOR
;; - VARIANT-Werte aus Scripting.Dictionary werden sicher entpackt
;; - Dictionary-Schluessel werden explizit per Add angelegt
;; - NIL/VARIANT-Rueckgaben werden vor Zahlenoperationen abgefangen
;; - Revisionshistorie wird zeichnungsbezogen in FP_BOHRREV_HISTORY gespeichert
;; - REV0 wird dauerhaft fuer den Erstbestand gespeichert
;; - nur zwei Revisionsfunktionen: Historie verwenden / neue Revision
;; - fruehere Revisionen bleiben bei neuen Gesamtexporten erhalten
;; - keine REV-Attribute an Bohrpunkten erforderlich
;; - Attribute jedes Bohrpunktblocks nur einmal lesen
;; - Filterung aus temporaerem RAM-Cache
;; - GEHOERT_ZU ueber raeumlichen Koordinatenindex
;; - pro Linienendpunkt nur maximal 9 Rasterzellen pruefen
;; - keine vollstaendige Suche durch alle Bohrpunkte je Endpunkt
;;
;; Fachlogik unveraendert:
;; - freie Bereichsauswahl
;; - Filter BEZEICHNUNG / STATIONSBEZEICHNUNG
;; - 0 = ALLE
;; - Nullpunkt frei innerhalb oder ausserhalb des Bereichs
;; - relative Koordinaten immer im WKS
;; - POS-Sortierung
;; - LG65_Mittellinien / LG65_Bandenden
;; - CSV: POS;BEZEICHNUNG;X;Y;Z;GEHOERT_ZU
;; - manuelle Revision nur fuer den aktuellen Export
;; - keine Aenderung der DWG oder der Bohrpunkte
;;
;; Revisionslogik:
;; - erster gespeicherter Bereich ist dauerhaft REV0
;; - spaetere Bereiche werden fortlaufend als neue Revision erfasst
;; - jede neue Gesamtliste rekonstruiert alle gespeicherten Revisionen
;; - keine REV-Attribute an Bohrpunkten erforderlich
;; ============================================================

(defun BEX-TrimText (txt)
  (if txt (vl-string-trim " \t\r\n" txt) ""))

(defun BEX-CleanCsvText (txt)
  (if txt (vl-string-subst "_" ";" txt) ""))

;; Zweiparametrig fuer BOHRTABELLENINSERT-Kompatibilitaet.
(defun BEX-BuildExportBezeichnung (bezeichnung stationsbezeichnung / bez station)
  (setq bez (BEX-TrimText bezeichnung)
        station (BEX-TrimText stationsbezeichnung))
  (if (/= station "") (strcat bez " " station) bez))

(defun BEX-AppendRevision (exportBezeichnung revision / basis rev)
  (setq basis (BEX-TrimText exportBezeichnung)
        rev (BEX-TrimText revision))
  (if (/= rev "") (strcat basis " " rev) basis))

(defun BEX-SplitText (text separator / position result rest)
  (setq result nil rest text)
  (while (setq position (vl-string-search separator rest))
    (setq result (cons (substr rest 1 position) result)
          rest (substr rest (+ position (strlen separator) 1))))
  (reverse (cons rest result)))

(defun BEX-GetXrecordEntity (key / daten)
  (setq daten (dictsearch (namedobjdict) key))
  (if daten (cdr (assoc -1 daten)) nil))

;; Einheitliche Historie, kein BASE-Sonderfall mehr:
;; ("REV" "REV0" 1 179)
;; ("REV" "REV1" 180 195)
(defun BEX-ReadRevisionHistory (/ ent daten eintrag teile history)
  (setq history nil ent (BEX-GetXrecordEntity "FP_BOHRREV_HISTORY"))
  (if (and ent (entget ent))
    (progn
      (setq daten (entget ent))
      (foreach eintrag daten
        (if (= (car eintrag) 1)
          (progn
            (setq teile (BEX-SplitText (cdr eintrag) "|"))
            (if (and (= (length teile) 4) (= (car teile) "REV"))
              (setq history
                (append history
                  (list
                    (list "REV" (cadr teile)
                          (atoi (nth 2 teile))
                          (atoi (nth 3 teile)))))))))))
  history))

(defun BEX-HistoryToDxf (history / item result)
  (setq result nil)
  (foreach item history
    (if (= (car item) "REV")
      (setq result
        (append result
          (list
            (cons 1
              (strcat "REV|" (nth 1 item) "|"
                      (itoa (nth 2 item)) "|"
                      (itoa (nth 3 item)))))))))
  result)

(defun BEX-SaveRevisionHistory (history / nod ent daten neu erg)
  (setq nod (namedobjdict)
        ent (BEX-GetXrecordEntity "FP_BOHRREV_HISTORY"))
  (if (and ent (entget ent))
    (progn
      (setq daten (entget ent)
            neu
              (append
                (vl-remove-if '(lambda (x) (= (car x) 1)) daten)
                (BEX-HistoryToDxf history))
            erg (entmod neu))
      (if erg (progn (entupd ent) T) nil))
    (progn
      (setq ent
        (entmakex
          (append
            (list '(0 . "XRECORD") '(100 . "AcDbXrecord") '(280 . 1))
            (BEX-HistoryToDxf history))))
      (if ent
        (if (dictadd nod "FP_BOHRREV_HISTORY" ent) T nil)
        nil))))

(defun BEX-GetStoredBohrMax (/ ent daten eintrag)
  (setq ent (BEX-GetXrecordEntity "FP_BOHRNUM_MAX"))
  (if (and ent (setq daten (entget ent))
           (setq eintrag (assoc 1 daten)))
    (atoi (cdr eintrag))
    nil))

(defun BEX-GetHistoryLastEnd (history / item ende)
  (setq ende 0)
  (foreach item history
    (if (and (= (car item) "REV") (> (nth 3 item) ende))
      (setq ende (nth 3 item))))
  ende)

(defun BEX-HistoryHasRevision (history revision / item gefunden)
  (setq gefunden nil)
  (foreach item history
    (if (and (= (car item) "REV")
             (= (strcase (nth 1 item)) (strcase revision)))
      (setq gefunden T)))
  gefunden)

(defun BEX-GetRevisionForPos (pos history / item revision)
  (setq revision "")
  (foreach item history
    (if (and (= (car item) "REV")
             (>= pos (nth 2 item))
             (<= pos (nth 3 item)))
      (setq revision (nth 1 item))))
  revision)

(defun BEX-PrintRevisionHistory (history / item)
  (if history
    (progn
      (princ "\nGespeicherte Revisionshistorie:")
      (foreach item history
        (if (= (car item) "REV")
          (princ
            (strcat "\n" (nth 1 item) ": POS "
                    (itoa (nth 2 item)) "-" (itoa (nth 3 item)))))))
    (princ "\nNoch keine Revisionshistorie in der DWG vorhanden.")))

(defun BEX-AskYesNo (meldung / wert fertig)
  (setq fertig nil wert nil)
  (while (not fertig)
    (setq wert (getint meldung))
    (cond
      ((member wert '(1 2)) (setq fertig T))
      (T (princ "\nBitte 1 oder 2 eingeben."))))
  wert)

(defun BEX-AskIntegerRange (meldung minimum maximum / wert fertig)
  (setq fertig nil wert nil)
  (while (not fertig)
    (setq wert (getint meldung))
    (cond
      ((null wert)
       (princ "\nEingabe erforderlich."))
      ((or (< wert minimum) (> wert maximum))
       (princ
         (strcat "\nBitte eine Zahl von " (itoa minimum)
                 " bis " (itoa maximum) " eingeben.")))
      (T
       (setq fertig T))))
  wert)

(defun BEX-GetLastRevisionName (history / item letzte)
  ;; Liefert die zuletzt gespeicherte Revisionsbezeichnung.
  ;; Die Historie ist chronologisch aufgebaut, daher gewinnt
  ;; der letzte REV-Eintrag.
  (setq letzte "")
  (foreach item history
    (if (= (car item) "REV")
      (setq letzte (nth 1 item))))
  letzte)

(defun BEX-AskNewRevisionName (history / revision letzte)
  (setq revision ""
        letzte (BEX-GetLastRevisionName history))

  (if (/= letzte "")
    (princ
      (strcat
        "\nLetzte gespeicherte Revision: "
        letzte)))

  (while (= revision "")
    (setq revision
      (BEX-CleanCsvText
        (BEX-TrimText
          (getstring T
            "\nNeue Revisionsbezeichnung eingeben: "))))

    (cond
      ((= revision "")
       (princ
         "\nDie Revisionsbezeichnung darf nicht leer sein."))

      ((BEX-HistoryHasRevision history revision)
       (princ
         "\nDiese Revisionsbezeichnung ist bereits vorhanden.")
       (setq revision ""))))

  revision)

(defun BEX-PrepareRevisionHistory
       (history currentMax / wahl fertig rev0End lastEnd start revision)
  ;; Genau zwei Funktionen:
  ;; 1 = gespeicherte Historie verwenden
  ;; 2 = neue Revision erfassen
  ;;
  ;; Beim ersten Einsatz von Funktion 2:
  ;; - Ende von REV0 abfragen
  ;; - REV0 = POS 1 bis rev0End speichern
  ;; - falls currentMax groesser ist, im selben Ablauf direkt
  ;;   die neue Revisionsbezeichnung abfragen und den Restbereich speichern.

  (BEX-PrintRevisionHistory history)
  (princ "\n\nRevisionsausgabe:")
  (princ "\n1 = Gespeicherte Historie verwenden")
  (princ "\n2 = Neue Revision erfassen")

  (setq fertig nil wahl nil)
  (while (not fertig)
    (setq wahl (getint "\nAuswahl [1-2] <1>: "))
    (cond
      ((null wahl)
       (setq wahl 1 fertig T))
      ((member wahl '(1 2))
       (setq fertig T))
      (T
       (princ "\nUngueltige Auswahl. Bitte 1 oder 2 eingeben."))))

  (cond
    ;; --------------------------------------------------------
    ;; 1 = vorhandene Historie nur lesen
    ;; --------------------------------------------------------
    ((= wahl 1)
     (if history
       history
       (progn
         (princ
           "\nKeine gespeicherte Historie vorhanden. Zuerst REV0 ueber Funktion 2 erfassen.")
         nil)))

    ;; --------------------------------------------------------
    ;; 2 = neue Revision erfassen
    ;; --------------------------------------------------------
    ((= wahl 2)

     ;; -------------------------------------------------------
     ;; ERSTEINRICHTUNG
     ;; -------------------------------------------------------
     (if (null history)
       (progn
         (princ
           (strcat
             "\nAktueller historischer Bohrnummernstand: "
             (itoa currentMax)))

         (setq rev0End
           (BEX-AskIntegerRange
             "\nLetzte POS der Erstvergabe REV0 eingeben: "
             1
             currentMax))

         (setq history
           (list
             (list "REV" "REV0" 1 rev0End)))

         (if (BEX-SaveRevisionHistory history)
           (princ
             (strcat
               "\nGespeichert: REV0 fuer POS 1-"
               (itoa rev0End)
               "."))
           (princ
             "\nWARNUNG: REV0 konnte nicht gespeichert werden."))

         ;; Sind bereits neue POS oberhalb von REV0 vorhanden,
         ;; folgt im selben Ablauf sofort die Eingabe fuer REV1/REVx.
         (if (< rev0End currentMax)
           (progn
             (setq start (1+ rev0End))
             (princ
               (strcat
                 "\nNeue POS fuer eine weitere Revision erkannt: "
                 (itoa start)
                 "-"
                 (itoa currentMax)))

             (setq revision
               (BEX-AskNewRevisionName history))

             (setq history
               (append history
                 (list
                   (list "REV" revision start currentMax))))

             (if (BEX-SaveRevisionHistory history)
               (princ
                 (strcat
                   "\nGespeichert: " revision " fuer POS "
                   (itoa start) "-" (itoa currentMax) "."))
               (princ
                 "\nWARNUNG: Neue Revision konnte nicht gespeichert werden.")))

           (princ
             "\nREV0 wurde gespeichert. Aktuell sind keine weiteren POS fuer eine neue Revision vorhanden."))

         history)

       ;; -----------------------------------------------------
       ;; BESTEHENDE HISTORIE: NAECHSTEN BEREICH ERFASSEN
       ;; -----------------------------------------------------
       (progn
         (setq lastEnd (BEX-GetHistoryLastEnd history)
               start (1+ lastEnd))

         (if (> start currentMax)
           (progn
             (princ
               (strcat
                 "\nKeine neuen POS vorhanden. Letztes Revisionsende: "
                 (itoa lastEnd)
                 ", aktueller Maximalstand: "
                 (itoa currentMax)
                 "."))
             history)

           (progn
             (princ
               (strcat
                 "\nNeue POS fuer die naechste Revision: "
                 (itoa start)
                 "-"
                 (itoa currentMax)))

             (setq revision
               (BEX-AskNewRevisionName history))

             (setq history
               (append history
                 (list
                   (list "REV" revision start currentMax))))

             (if (BEX-SaveRevisionHistory history)
               (princ
                 (strcat
                   "\nGespeichert: " revision " fuer POS "
                   (itoa start) "-" (itoa currentMax) "."))
               (princ
                 "\nWARNUNG: Revisionshistorie konnte nicht gespeichert werden."))

             history)))))))

(defun BEX-AddUniqueString (wert liste)
  (if (member wert liste) liste (cons wert liste)))

(defun BEX-NumDE (n)
  (vl-string-translate "." "," (rtos n 2 1)))

;; ============================================================
;; KOMPATIBLE HILFSFUNKTIONEN
;; Diese Namen werden auch von BOHRTABELLENINSERT verwendet.
;; ============================================================

(defun BEX-GetAttrValue (obj tag / att val attribute)
  (setq val nil tag (strcase tag))
  (if (= :vlax-true (vla-get-HasAttributes obj))
    (progn
      (setq attribute
        (vl-catch-all-apply 'vlax-invoke (list obj 'GetAttributes)))
      (if (not (vl-catch-all-error-p attribute))
        (foreach att attribute
          (if (= (strcase (vla-get-TagString att)) tag)
            (setq val (vla-get-TextString att)))))))
  val)

(defun BEX-HatBohrAttribute (obj / pos bez)
  (setq pos (BEX-GetAttrValue obj "POS")
        bez (BEX-GetAttrValue obj "BEZEICHNUNG"))
  (and pos bez
       (/= (BEX-TrimText pos) "")
       (/= (BEX-TrimText bez) "")))

(defun BEX-PasstZumFilter (obj filterTag zielWert / wert)
  (if (null zielWert)
    T
    (progn
      (setq wert (BEX-GetAttrValue obj filterTag))
      (and wert (= (BEX-TrimText wert) zielWert)))))

(defun BEX-AddConnection (lst pos1 pos2 / eintrag)
  (setq eintrag (assoc pos1 lst))
  (if eintrag
    (if (not (member pos2 (cdr eintrag)))
      (subst
        (cons pos1 (append (cdr eintrag) (list pos2)))
        eintrag
        lst)
      lst)
    (cons (cons pos1 (list pos2)) lst)))

;; Alte lineare Hilfsfunktion bleibt fuer Kompatibilitaet vorhanden.
(defun BEX-GetNearestPos (pt daten tol / ds dspt abstand minabstand erg)
  (setq minabstand nil erg nil)
  (foreach ds daten
    (setq dspt (nth 5 ds)
          abstand
            (distance
              (list (car pt) (cadr pt) 0.0)
              (list (car dspt) (cadr dspt) 0.0)))
    (if (and (<= abstand tol)
             (or (null minabstand) (< abstand minabstand)))
      (setq minabstand abstand erg (nth 0 ds))))
  erg)

;; ============================================================
;; BOHRPUNKTATTRIBUTE EINMAL LESEN
;; Rueckgabe:
;; 0 POS als Integer
;; 1 BEZEICHNUNG
;; 2 STATIONSBEZEICHNUNG
;; 3 Exportbezeichnung
;; 4 absoluter WKS-Punkt
;; ============================================================

(defun BEX-AnalyseBlock (obj / attribute att tag pos bez station pt)
  (setq pos nil bez nil station "")
  (if (= :vlax-true (vla-get-HasAttributes obj))
    (progn
      (setq attribute
        (vl-catch-all-apply 'vlax-invoke (list obj 'GetAttributes)))
      (if (not (vl-catch-all-error-p attribute))
        (foreach att attribute
          (setq tag (strcase (vla-get-TagString att)))
          (cond
            ((= tag "POS")
             (setq pos (BEX-TrimText (vla-get-TextString att))))
            ((= tag "BEZEICHNUNG")
             (setq bez (BEX-TrimText (vla-get-TextString att))))
            ((= tag "STATIONSBEZEICHNUNG")
             (setq station (BEX-TrimText (vla-get-TextString att)))))))))
  (if (and pos (/= pos "") bez (/= bez ""))
    (progn
      (setq pt (vlax-get obj 'InsertionPoint))
      (list
        (atoi pos)
        bez
        station
        (BEX-CleanCsvText (BEX-BuildExportBezeichnung bez station))
        pt))
    nil))

;; ============================================================
;; RAEUMLICHER INDEX FUER GEHOERT_ZU
;; Windows/AutoCAD: Scripting.Dictionary
;; Rastergroesse = Toleranz 0.5
;; Dictionary-Wert = Liste der Kandidatendatensaetze einer Zelle
;; ============================================================

(defun BEX-FloorInt (wert / ganz)
  ;; Kompatibler FLOOR-Ersatz fuer AutoLISP/Mechanical.
  ;; FIX schneidet gegen 0 ab. Bei negativen Nicht-Ganzzahlen
  ;; muss daher um 1 nach unten korrigiert werden.
  (setq ganz (fix wert))
  (if (and (< wert 0.0) (/= wert ganz))
    (1- ganz)
    ganz))

(defun BEX-GridCoord (wert cellSize)
  (BEX-FloorInt (/ wert cellSize)))

(defun BEX-GridKey (ix iy)
  (strcat (itoa ix) "|" (itoa iy)))

(defun BEX-DictCreate (/ erg)
  (setq erg
    (vl-catch-all-apply 'vlax-create-object (list "Scripting.Dictionary")))
  (if (vl-catch-all-error-p erg) nil erg))

(defun BEX-DictUnwrap (wert)
  ;; Scripting.Dictionary kann Werte als VARIANT zurueckgeben.
  ;; Fuer Vergleiche/Rechnen deshalb zuerst entpacken.
  (if (= (type wert) 'VARIANT)
    (vlax-variant-value wert)
    wert))

(defun BEX-DictExists (dict key / erg wert)
  (setq erg
    (vl-catch-all-apply 'vlax-invoke-method (list dict 'Exists key)))
  (if (vl-catch-all-error-p erg)
    nil
    (progn
      (setq wert (BEX-DictUnwrap erg))
      (cond
        ((null wert) nil)
        ((numberp wert) (/= wert 0))
        ((= wert :vlax-true) T)
        (T nil)))))

(defun BEX-DictGet (dict key / erg wert)
  (setq erg
    (vl-catch-all-apply 'vlax-get-property (list dict 'Item key)))
  (if (vl-catch-all-error-p erg)
    nil
    (progn
      (setq wert (BEX-DictUnwrap erg))
      wert)))

(defun BEX-DictSet (dict key value / erg)
  ;; Neue Schluessel explizit mit Add erzeugen. Erst bestehende
  ;; Schluessel werden ueber Item aktualisiert. Das vermeidet NIL-
  ;; Rueckgaben bei Scripting.Dictionary in AutoCAD Mechanical.
  (if (BEX-DictExists dict key)
    (setq erg
      (vl-catch-all-apply 'vlax-put-property
        (list dict 'Item key value)))
    (setq erg
      (vl-catch-all-apply 'vlax-invoke-method
        (list dict 'Add key value))))
  (not (vl-catch-all-error-p erg)))

;; Scripting.Dictionary kann keine LISP-Listen sicher als Item speichern.
;; Daher erhält jeder Punkt einen eindeutigen Schlüssel aus Zelle + Index.
;; Ein zweites Dictionary speichert je Rasterzelle die fortlaufende Anzahl.

(defun BEX-BuildSpatialIndex
       (daten cellSize / indexDict countDict ds pt ix iy cellKey count pointKey)
  (setq indexDict (BEX-DictCreate)
        countDict (BEX-DictCreate))
  (if (and indexDict countDict)
    (progn
      (foreach ds daten
        (setq pt (nth 5 ds)
              ix (BEX-GridCoord (car pt) cellSize)
              iy (BEX-GridCoord (cadr pt) cellSize)
              cellKey (BEX-GridKey ix iy))
        (if (BEX-DictExists countDict cellKey)
          (progn
            (setq count (BEX-DictGet countDict cellKey))
            (if (numberp count)
              (setq count (1+ count))
              (setq count 1)))
          (setq count 1))
        (BEX-DictSet countDict cellKey count)
        (setq pointKey (strcat cellKey "#" (itoa count)))
        ;; Wert: POS|X|Y
        (BEX-DictSet
          indexDict
          pointKey
          (strcat
            (itoa (nth 0 ds)) "|"
            (rtos (car pt) 2 8) "|"
            (rtos (cadr pt) 2 8))))
      (list indexDict countDict))
    (progn
      (if indexDict (vlax-release-object indexDict))
      (if countDict (vlax-release-object countDict))
      nil)))

(defun BEX-Split3 (text / p1 p2 a b c rest)
  (setq p1 (vl-string-search "|" text))
  (if p1
    (progn
      (setq a (substr text 1 p1)
            rest (substr text (+ p1 2))
            p2 (vl-string-search "|" rest))
      (if p2
        (setq b (substr rest 1 p2)
              c (substr rest (+ p2 2))))))
  (if (and a b c) (list a b c) nil))

(defun BEX-GetNearestPosIndexed
       (pt spatial cellSize tol / indexDict countDict ix iy dx dy key count n
        encoded parts pos x y dist minDist result)
  (setq indexDict (car spatial)
        countDict (cadr spatial)
        ix (BEX-GridCoord (car pt) cellSize)
        iy (BEX-GridCoord (cadr pt) cellSize)
        minDist nil
        result nil
        dx -1)
  (while (<= dx 1)
    (setq dy -1)
    (while (<= dy 1)
      (setq key (BEX-GridKey (+ ix dx) (+ iy dy)))
      (if (BEX-DictExists countDict key)
        (progn
          (setq count (BEX-DictGet countDict key)
                n 1)
          (if (not (numberp count)) (setq count 0))
          (while (<= n count)
            (setq encoded
              (BEX-DictGet indexDict (strcat key "#" (itoa n)))
                  parts (if encoded (BEX-Split3 encoded) nil))
            (if parts
              (progn
                (setq pos (atoi (nth 0 parts))
                      x (atof (nth 1 parts))
                      y (atof (nth 2 parts))
                      dist
                        (distance
                          (list (car pt) (cadr pt) 0.0)
                          (list x y 0.0)))
                (if (and (<= dist tol)
                         (or (null minDist) (< dist minDist)))
                  (setq minDist dist result pos))))
            (setq n (1+ n)))))
      (setq dy (1+ dy)))
    (setq dx (1+ dx)))
  result)

(defun BEX-ReleaseSpatialIndex (spatial)
  (if spatial
    (progn
      (if (car spatial) (vlax-release-object (car spatial)))
      (if (cadr spatial) (vlax-release-object (cadr spatial))))))

;; ============================================================
;; HAUPTBEFEHL
;; ============================================================

(defun c:BOHREXPORT
  (/ *error* pEcke1 pEcke2 p0 p0UCS fn fp ssBereich ssLinien i j ent obj ln
     filterArt filterTag listenName filterListe filterWert auswahl zielWert
     rohDaten alleDaten exportDaten verbindungen p1 p2 pos1 pos2 tol cellSize
     ds eintrag gehoertZu analyse spatial startZeit revisionHistory currentMax revText)

  (vl-load-com)

  (defun *error* (meldung)
    (if fp (close fp))
    (BEX-ReleaseSpatialIndex spatial)
    (if (and meldung
             (/= (strcase meldung) "FUNCTION CANCELLED")
             (/= (strcase meldung) "QUIT / EXIT ABORT"))
      (princ (strcat "\nFehler in BOHREXPORT: " meldung)))
    (princ))

  (setq fp nil spatial nil startZeit (getvar "MILLISECS"))
  (prompt "\nBOHREXPORT V1.11 - Performanceoptimierung fuer grosse Bohrlisten")

  (setq pEcke1 (getpoint "\nErste Ecke des Exportbereichs waehlen: "))
  (if pEcke1
    (progn
      (setq pEcke2
        (getcorner pEcke1 "\nGegenueberliegende Ecke waehlen: "))
      (if pEcke2
        (progn
          (setq ssBereich
            (ssget "_W" pEcke1 pEcke2 '((0 . "INSERT") (66 . 1))))
          (if ssBereich
            (progn
              (initget "Bezeichnung Station")
              (setq filterArt
                (getkword
                  "\nFiltern nach [Bezeichnung/Station] <Bezeichnung>: "))
              (if (null filterArt) (setq filterArt "Bezeichnung"))
              (if (= filterArt "Station")
                (setq filterTag "STATIONSBEZEICHNUNG"
                      listenName "Stationen")
                (setq filterTag "BEZEICHNUNG"
                      listenName "Bezeichnungen"))

              ;; Attribute je Block genau einmal lesen.
              (princ "\nBohrpunktdaten werden einmalig eingelesen ...")
              (setq rohDaten nil filterListe nil i 0)
              (repeat (sslength ssBereich)
                (setq ent (ssname ssBereich i)
                      obj (vlax-ename->vla-object ent)
                      analyse (BEX-AnalyseBlock obj))
                (if analyse
                  (progn
                    (setq rohDaten (cons analyse rohDaten)
                          filterWert
                            (if (= filterTag "STATIONSBEZEICHNUNG")
                              (nth 2 analyse)
                              (nth 1 analyse)))
                    (if (/= (BEX-TrimText filterWert) "")
                      (setq filterListe
                        (BEX-AddUniqueString
                          (BEX-CleanCsvText (BEX-TrimText filterWert))
                          filterListe)))))
                (setq i (1+ i)))

              (if rohDaten
                (if filterListe
                  (progn
                    (setq filterListe (acad_strlsort filterListe))
                    (princ (strcat "\nGefundene " listenName ":"))
                    (princ "\n0 - ALLE")
                    (setq i 1)
                    (foreach filterWert filterListe
                      (princ (strcat "\n" (itoa i) " - " filterWert))
                      (setq i (1+ i)))
                    (setq auswahl
                      (getint
                        (strcat "\nNummer waehlen [0-"
                                (itoa (length filterListe)) "]: ")))
                    (if (and auswahl
                             (>= auswahl 0)
                             (<= auswahl (length filterListe)))
                      (progn
                        (setq zielWert
                          (if (> auswahl 0)
                            (nth (1- auswahl) filterListe)
                            nil)
                              exportDaten nil)
                        ;; Nur Cache filtern.
                        (foreach ds rohDaten
                          (setq filterWert
                            (if (= filterTag "STATIONSBEZEICHNUNG")
                              (nth 2 ds)
                              (nth 1 ds)))
                          (if (or (null zielWert)
                                  (= (BEX-CleanCsvText filterWert) zielWert))
                            (setq exportDaten (cons ds exportDaten))))

                        (if exportDaten
                          (progn
                            (princ
                              (strcat "\nExportierte Bohrpunkte: "
                                      (itoa (length exportDaten))))
                            (setq p0UCS (getpoint "\nNullpunkt waehlen: "))
                            (if p0UCS
                              (progn
                                (setq p0 (trans p0UCS 1 0)
                                      revisionHistory (BEX-ReadRevisionHistory)
                                      currentMax (BEX-GetStoredBohrMax))

                                ;; Revisionsende darf sich nicht nur auf den
                                ;; gespeicherten Zaehler verlassen. Wenn in der
                                ;; aktuellen Auswahl bereits hoehere POS vorhanden
                                ;; sind, muss der hoechste tatsaechliche POS-Wert
                                ;; verwendet werden. So wird z. B. nach REV0 1-94
                                ;; der Bereich 95-282 korrekt als REV1 erkannt.
                                (if rohDaten
                                  (if currentMax
                                    (setq currentMax
                                      (max
                                        currentMax
                                        (apply 'max (mapcar 'car rohDaten))))
                                    (setq currentMax
                                      (apply 'max (mapcar 'car rohDaten)))))

                                (princ
                                  (strcat
                                    "\nHoechste fuer die Revision erkannte POS: "
                                    (itoa currentMax)))

                                (setq revisionHistory
                                  (BEX-PrepareRevisionHistory
                                    revisionHistory currentMax))

                                ;; Alle Daten relativ umrechnen.
                                (setq alleDaten
                                  (mapcar
                                    '(lambda (dat / punkt)
                                       (setq punkt (nth 4 dat))
                                       (list
                                         (nth 0 dat)
                                         (nth 3 dat)
                                         (- (car punkt) (car p0))
                                         (- (cadr punkt) (cadr p0))
                                         (- (caddr punkt) (caddr p0))
                                         punkt))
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
                                              (nth 0 dat)
                                              revisionHistory))
                                          (- (car punkt) (car p0))
                                          (- (cadr punkt) (cadr p0))
                                          (- (caddr punkt) (caddr p0))
                                          punkt)))
                                    exportDaten))

                                (setq alleDaten
                                  (vl-sort alleDaten
                                    '(lambda (a b) (< (nth 0 a) (nth 0 b)))))
                                (setq exportDaten
                                  (vl-sort exportDaten
                                    '(lambda (a b) (< (nth 0 a) (nth 0 b)))))

                                (setq fn
                                  (getfiled "CSV speichern"
                                            "Bohrungsliste.csv" "csv" 1))
                                (if fn
                                  (progn
                                    (setq tol 0.5 cellSize tol verbindungen nil)
                                    (princ "\nRaeumlicher Index wird aufgebaut ...")
                                    (setq spatial
                                      (BEX-BuildSpatialIndex alleDaten cellSize))

                                    (if spatial
                                      (progn
                                        (setq ssLinien
                                          (ssget "_X"
                                            '((0 . "LINE")
                                              (-4 . "<OR")
                                              (8 . "LG65_Mittellinien")
                                              (8 . "LG65_Bandenden")
                                              (-4 . "OR>"))))
                                        (if ssLinien
                                          (progn
                                            (princ
                                              (strcat "\nVerbindungslinien: "
                                                      (itoa (sslength ssLinien))))
                                            (setq j 0)
                                            (repeat (sslength ssLinien)
                                              (setq ln
                                                (vlax-ename->vla-object
                                                  (ssname ssLinien j))
                                                    p1 (vlax-get ln 'StartPoint)
                                                    p2 (vlax-get ln 'EndPoint)
                                                    pos1
                                                      (BEX-GetNearestPosIndexed
                                                        p1 spatial cellSize tol)
                                                    pos2
                                                      (BEX-GetNearestPosIndexed
                                                        p2 spatial cellSize tol))
                                              (if (and pos1 pos2 (/= pos1 pos2))
                                                (progn
                                                  (setq verbindungen
                                                    (BEX-AddConnection
                                                      verbindungen pos1 pos2))
                                                  (setq verbindungen
                                                    (BEX-AddConnection
                                                      verbindungen pos2 pos1))))
                                              (setq j (1+ j)))))
                                        (BEX-ReleaseSpatialIndex spatial)
                                        (setq spatial nil))
                                      ;; Sicherer Fallback, falls Dictionary fehlt.
                                      (progn
                                        (princ
                                          "\nWARNUNG: Raumindex nicht verfuegbar. Lineare Suche wird verwendet.")
                                        (setq ssLinien
                                          (ssget "_X"
                                            '((0 . "LINE")
                                              (-4 . "<OR")
                                              (8 . "LG65_Mittellinien")
                                              (8 . "LG65_Bandenden")
                                              (-4 . "OR>"))))
                                        (if ssLinien
                                          (progn
                                            (setq j 0)
                                            (repeat (sslength ssLinien)
                                              (setq ln
                                                (vlax-ename->vla-object
                                                  (ssname ssLinien j))
                                                    p1 (vlax-get ln 'StartPoint)
                                                    p2 (vlax-get ln 'EndPoint)
                                                    pos1 (BEX-GetNearestPos p1 alleDaten tol)
                                                    pos2 (BEX-GetNearestPos p2 alleDaten tol))
                                              (if (and pos1 pos2 (/= pos1 pos2))
                                                (progn
                                                  (setq verbindungen
                                                    (BEX-AddConnection
                                                      verbindungen pos1 pos2))
                                                  (setq verbindungen
                                                    (BEX-AddConnection
                                                      verbindungen pos2 pos1))))
                                              (setq j (1+ j)))))))

                                    ;; CSV schreiben.
                                    (setq fp (open fn "w"))
                                    (if fp
                                      (progn
                                        (write-line
                                          "POS;BEZEICHNUNG;X;Y;Z;GEHOERT_ZU"
                                          fp)
                                        (foreach ds exportDaten
                                          (setq gehoertZu "")
                                          (if (setq eintrag
                                                (assoc (nth 0 ds) verbindungen))
                                            (setq gehoertZu
                                              (vl-string-right-trim
                                                "|"
                                                (apply 'strcat
                                                  (mapcar
                                                    '(lambda (nr)
                                                       (strcat (itoa nr) "|"))
                                                    (cdr eintrag))))))
                                          (write-line
                                            (strcat
                                              (itoa (nth 0 ds)) ";"
                                              (nth 1 ds) ";"
                                              (BEX-NumDE (nth 2 ds)) ";"
                                              (BEX-NumDE (nth 3 ds)) ";"
                                              (BEX-NumDE (nth 4 ds)) ";"
                                              gehoertZu)
                                            fp))
                                        (close fp)
                                        (setq fp nil)
                                        (princ
                                          (strcat "\nExport erstellt: " fn))
                                        (princ
                                          (strcat "\nLaufzeit: "
                                            (rtos
                                              (/ (- (getvar "MILLISECS") startZeit)
                                                 1000.0)
                                              2 1)
                                            " Sekunden.")))
                                      (princ
                                        "\nCSV-Datei konnte nicht geoeffnet werden.")))
                                  (princ "\nSpeichern abgebrochen.")))
                              (princ "\nBOHREXPORT abgebrochen.")))
                          (princ
                            "\nKeine Bohrpunkte entsprechen dem gewaehlten Filter.")))
                      (princ "\nUngueltige Filterauswahl.")))
                  (if (= filterArt "Station")
                    (princ
                      "\nKeine befuellten STATIONSBEZEICHNUNGEN gefunden.")
                    (princ
                      "\nKeine befuellten BEZEICHNUNGEN gefunden.")))
                (princ
                  "\nIm Bereich wurden keine Bloecke mit befuelltem POS und BEZEICHNUNG gefunden.")))
            (princ
              "\nIm gewaehlten Bereich wurden keine attributierten Blockreferenzen gefunden.")))
        (princ "\nBereichsauswahl abgebrochen.")))
    (princ "\nBOHREXPORT abgebrochen."))

  (BEX-ReleaseSpatialIndex spatial)
  (princ))

(princ "\nBOHREXPORT V1.11 geladen.")
(princ "\nBefehl: BOHREXPORT")
(princ)
