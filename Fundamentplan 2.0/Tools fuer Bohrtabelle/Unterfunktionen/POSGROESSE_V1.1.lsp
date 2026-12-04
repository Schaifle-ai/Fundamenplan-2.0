(vl-load-com)

;; ============================================================
;; POSGROESSE V1.1
;;
;; Basis: POSGROESSE V1.0
;; Performanceoptimierungen:
;; - Blockattribute je Bohrpunkt nur einmal lesen
;; - echtes POS-Attributobjekt im RAM-Cache merken
;; - Filterung ausschliesslich aus dem RAM-Cache
;; - TEMP_POS-Layer nur einmal zeichnungsweit durchsuchen
;; - TEMP_POS-TEXT / LINE1 / LINE2 nach Ursprungsblock-Handle indexieren
;; - direkter Zugriff auf das gecachte POS-Attribut
;; - nur ein Block-Update je betroffenem Bohrpunkt
;; - nur ein abschliessendes REGEN
;;
;; Fachlogik unveraendert:
;; - Filter BEZEICHNUNG / STATIONSBEZEICHNUNG
;; - 0 = ALLE
;; - echte POS-Texthoehe wird angepasst
;; - vorhandene vollstaendige TEMP_POS-Anzeige wird angepasst
;; - TEMP_POS-TEXT erhaelt neue Texthoehe
;; - Fahnenlaenge = neue POS-Hoehe * 1.5
;; - Bohrpunktanschluss und TEMP_POS-Textposition bleiben fest
;; - nur der Knickpunkt wird neu berechnet
;; - kein ATTSYNC
;; - POS-Wert, andere Attribute und Geometrie bleiben unveraendert
;; ============================================================

(defun PG:TextTrim (wert)
  (if wert (vl-string-trim " \t\r\n" wert) ""))

(defun PG:TextGleich-P (wert1 wert2)
  (= (strcase (PG:TextTrim wert1))
     (strcase (PG:TextTrim wert2))))

(defun PG:PointToList (wert)
  (cond
    ((= (type wert) 'VARIANT)
     (vlax-safearray->list (vlax-variant-value wert)))
    ((= (type wert) 'SAFEARRAY)
     (vlax-safearray->list wert))
    ((listp wert) wert)
    (T nil)))

(defun PG:AddUnique (wert liste / vorhanden eintrag)
  (setq vorhanden nil)
  (foreach eintrag liste
    (if (PG:TextGleich-P wert eintrag)
      (setq vorhanden T)))
  (if vorhanden liste (cons wert liste)))

(defun PG:GetInteger (meldung minimum maximum / eingabe fertig)
  (setq eingabe nil fertig nil)
  (while (not fertig)
    (setq eingabe (getint meldung))
    (cond
      ((null eingabe)
       (princ "\nEingabe erforderlich."))
      ((or (< eingabe minimum) (> eingabe maximum))
       (princ
         (strcat "\nBitte eine Zahl von " (itoa minimum)
                 " bis " (itoa maximum) " eingeben.")))
      (T (setq fertig T))))
  eingabe)

;; ============================================================
;; BOHRPUNKT EINMAL ANALYSIEREN
;;
;; Rueckgabe:
;; 0 = Blockobjekt
;; 1 = POS-Attributobjekt
;; 2 = POS-Wert
;; 3 = BEZEICHNUNG
;; 4 = STATIONSBEZEICHNUNG
;; 5 = Block-Handle
;; ============================================================

(defun PG:AnalyseBlock
       (obj / atts att tag posAtt pos bez station handle ergebnis)
  (setq posAtt nil pos nil bez nil station nil handle nil ergebnis nil)

  (if
    (and obj
         (= (vla-get-ObjectName obj) "AcDbBlockReference")
         (= :vlax-true (vla-get-HasAttributes obj)))
    (progn
      (setq atts
        (vl-catch-all-apply 'vlax-invoke (list obj 'GetAttributes)))
      (if (not (vl-catch-all-error-p atts))
        (progn
          (foreach att atts
            (setq tag (strcase (vla-get-TagString att)))
            (cond
              ((= tag "POS")
               (setq posAtt att pos (vla-get-TextString att)))
              ((= tag "BEZEICHNUNG")
               (setq bez (vla-get-TextString att)))
              ((= tag "STATIONSBEZEICHNUNG")
               (setq station (vla-get-TextString att)))))
          (if
            (and posAtt pos (/= (PG:TextTrim pos) "")
                 bez (/= (PG:TextTrim bez) ""))
            (progn
              (setq handle (vla-get-Handle obj))
              (setq ergebnis
                (list obj posAtt pos bez station (strcase handle)))))))))

  ergebnis)

(defun PG:CacheFilterValue (datensatz filterTag)
  (if (= filterTag "STATIONSBEZEICHNUNG")
    (nth 4 datensatz)
    (nth 3 datensatz)))

;; ============================================================
;; FP_TEMP_POS-XDATA LESEN
;; Rueckgabe: (BLOCKHANDLE OBJEKTART)
;; ============================================================

(defun PG:GetTempPosXData
       (ename / daten xdata appdaten werte blockHandle objektArt)
  (setq blockHandle nil objektArt nil)
  (if (and ename (entget ename))
    (progn
      (setq daten (entget ename '("FP_TEMP_POS"))
            xdata (assoc -3 daten))
      (if xdata
        (progn
          (setq appdaten (cadr xdata))
          (if
            (and appdaten
                 (= (strcase (car appdaten)) "FP_TEMP_POS"))
            (progn
              (setq werte (cdr appdaten))
              (if (and (car werte) (= (caar werte) 1000))
                (setq blockHandle (cdar werte)))
              (if (and (cadr werte) (= (car (cadr werte)) 1000))
                (setq objektArt (cdr (cadr werte))))))))))
  (if (and blockHandle objektArt)
    (list (strcase blockHandle) (strcase objektArt))
    nil))

;; ============================================================
;; TEMP_POS-INDEX EINMAL AUFBAUEN
;;
;; Eintrag:
;; (HANDLE TEXT-OBJEKT LINE1-OBJEKT LINE2-OBJEKT)
;; ============================================================

(defun PG:TempIndexSet
       (index handle art obj / eintrag neu)
  (setq eintrag (assoc handle index))
  (if eintrag
    (progn
      (setq neu (list handle (nth 1 eintrag) (nth 2 eintrag) (nth 3 eintrag)))
      (cond
        ((= art "TEXT")  (setq neu (list handle obj (nth 2 neu) (nth 3 neu))))
        ((= art "LINE1") (setq neu (list handle (nth 1 neu) obj (nth 3 neu))))
        ((= art "LINE2") (setq neu (list handle (nth 1 neu) (nth 2 neu) obj))))
      (subst neu eintrag index))
    (cond
      ((= art "TEXT")  (cons (list handle obj nil nil) index))
      ((= art "LINE1") (cons (list handle nil obj nil) index))
      ((= art "LINE2") (cons (list handle nil nil obj) index))
      (T index))))

(defun PG:BuildTempPosIndex
       (doc / modelSpace obj layerName ename xdata handle art index)
  (setq index nil modelSpace (vla-get-ModelSpace doc))

  (vlax-for obj modelSpace
    (setq layerName
      (vl-catch-all-apply 'vla-get-Layer (list obj)))
    (if
      (and
        (not (vl-catch-all-error-p layerName))
        (= (strcase layerName) "TEMP_POS"))
      (progn
        (setq ename (vlax-vla-object->ename obj)
              xdata (PG:GetTempPosXData ename))
        (if xdata
          (progn
            (setq handle (car xdata)
                  art (cadr xdata))
            (if (member art '("TEXT" "LINE1" "LINE2"))
              (setq index
                (PG:TempIndexSet index handle art obj))))))))

  index)

;; ============================================================
;; ECHTE POS-HOEHE DIREKT SETZEN
;; Nur ein Block-Update.
;; ============================================================

(defun PG:SetCachedPosHeight
       (datensatz neueHoehe / obj posAtt ergebnis)
  (setq obj (nth 0 datensatz)
        posAtt (nth 1 datensatz))
  (setq ergebnis
    (vl-catch-all-apply 'vla-put-Height (list posAtt neueHoehe)))
  (if (vl-catch-all-error-p ergebnis)
    nil
    (progn
      (vla-Update obj)
      T)))

;; ============================================================
;; GECACHTE TEMP_POS-ANZEIGE ANPASSEN
;; Rueckgabe 1 = angepasst, 0 = unvollstaendig/nicht vorhanden
;; ============================================================

(defun PG:UpdateIndexedTempPos
       (datensatz tempIndex neueHoehe
        / eintrag blockObj textObj line1Obj line2Obj blockPunkt textPunkt
          kniePunkt deltaX fahnenLaenge ergText ergLine1 ergLine2 ergLine2End)

  (setq eintrag (assoc (nth 5 datensatz) tempIndex))

  (if eintrag
    (setq textObj (nth 1 eintrag)
          line1Obj (nth 2 eintrag)
          line2Obj (nth 3 eintrag)))

  (if
    (and textObj line1Obj line2Obj
         (= (vla-get-ObjectName textObj) "AcDbText")
         (= (vla-get-ObjectName line1Obj) "AcDbLine")
         (= (vla-get-ObjectName line2Obj) "AcDbLine"))
    (progn
      (setq blockObj (nth 0 datensatz)
            blockPunkt (PG:PointToList (vla-get-InsertionPoint blockObj))
            textPunkt (PG:PointToList (vla-get-InsertionPoint textObj)))

      (if (and blockPunkt textPunkt)
        (progn
          (setq fahnenLaenge (* neueHoehe 1.5)
                deltaX (- (car textPunkt) (car blockPunkt))
                kniePunkt
                  (if (>= deltaX 0.0)
                    (list (- (car textPunkt) fahnenLaenge)
                          (cadr textPunkt)
                          (if (caddr textPunkt) (caddr textPunkt) 0.0))
                    (list (+ (car textPunkt) fahnenLaenge)
                          (cadr textPunkt)
                          (if (caddr textPunkt) (caddr textPunkt) 0.0))))

          (setq ergText
            (vl-catch-all-apply 'vla-put-Height (list textObj neueHoehe))
                ergLine1
            (vl-catch-all-apply 'vla-put-EndPoint
              (list line1Obj (vlax-3d-point kniePunkt)))
                ergLine2
            (vl-catch-all-apply 'vla-put-StartPoint
              (list line2Obj (vlax-3d-point kniePunkt)))
                ergLine2End
            (vl-catch-all-apply 'vla-put-EndPoint
              (list line2Obj (vlax-3d-point textPunkt))))

          (if
            (and
              (not (vl-catch-all-error-p ergText))
              (not (vl-catch-all-error-p ergLine1))
              (not (vl-catch-all-error-p ergLine2))
              (not (vl-catch-all-error-p ergLine2End)))
            (progn
              ;; Kein Einzel-Update pro Objekt; abschliessendes REGEN reicht.
              1)
            0))
        0))
    0))

;; ============================================================
;; HAUPTBEFEHL
;; ============================================================

(defun c:POSGROESSE
       (/ *error* doc undoGestartet startZeit p1 p2 ss filterart filtertag
        listenname wertliste wert auswahl ziel i ent obj datensatz cache kandidaten
        neueHoehe tempIndex echtePosGeaendert tempPosGeaendert ohneTempPos
        uebersprungen gesamt)

  (vl-load-com)
  (setq doc
    (vla-get-ActiveDocument (vlax-get-acad-object))
        undoGestartet nil
        startZeit (getvar "MILLISECS"))

  (defun *error* (meldung)
    (if undoGestartet
      (progn
        (vl-catch-all-apply 'vla-EndUndoMark (list doc))
        (setq undoGestartet nil)))
    (sssetfirst nil nil)
    (if
      (and meldung
           (not
             (member
               (strcase meldung)
               '("FUNCTION CANCELLED" "QUIT / EXIT ABORT"))))
      (princ (strcat "\nFehler in POSGROESSE: " meldung)))
    (princ))

  (princ "\n\n====================================")
  (princ "\n          POSGROESSE V1.1")
  (princ "\n====================================")
  (princ "\nAendert echtes POS und vorhandene TEMP_POS-Anzeigen.")
  (princ "\nEs wird kein ATTSYNC ausgefuehrt.")

  (setq p1 (getpoint "\nErste Ecke waehlen: "))
  (if p1
    (setq p2 (getcorner p1 "\nGegenueberliegende Ecke waehlen: ")))

  (cond
    ((not (and p1 p2))
     (princ "\nPOSGROESSE abgebrochen."))

    (T
     (setq ss
       (ssget "_W" p1 p2 '((0 . "INSERT") (66 . 1))))

     (cond
       ((null ss)
        (princ "\nKeine attributierten Bloecke im Bereich gefunden."))

       (T
        (initget "Bezeichnung Station")
        (setq filterart
          (getkword
            "\nFiltern nach [Bezeichnung/Station] <Bezeichnung>: "))
        (if (null filterart)
          (setq filterart "Bezeichnung"))

        (if (= filterart "Station")
          (setq filtertag "STATIONSBEZEICHNUNG"
                listenname "Stationen")
          (setq filtertag "BEZEICHNUNG"
                listenname "Bezeichnungen"))

        ;; ----------------------------------------------------
        ;; ATTRIBUTE EINMAL LESEN
        ;; ----------------------------------------------------
        (princ "\nBohrpunktdaten werden einmalig eingelesen ...")
        (setq cache nil wertliste nil i 0)

        (repeat (sslength ss)
          (setq ent (ssname ss i)
                obj (vlax-ename->vla-object ent)
                datensatz (PG:AnalyseBlock obj))

          (if datensatz
            (progn
              (setq cache (cons datensatz cache)
                    wert (PG:CacheFilterValue datensatz filtertag))
              (if (and wert (/= (PG:TextTrim wert) ""))
                (setq wertliste
                  (PG:AddUnique (PG:TextTrim wert) wertliste)))))

          (setq i (1+ i)))

        (cond
          ((null wertliste)
           (if (= filterart "Station")
             (princ "\nKeine befuellten STATIONSBEZEICHNUNGEN gefunden.")
             (princ "\nKeine Bohrpunkte mit POS und BEZEICHNUNG gefunden.")))

          (T
           (setq wertliste (acad_strlsort wertliste))
           (princ (strcat "\n\nGefundene " listenname ":"))
           (princ "\n0 - ALLE")
           (setq i 1)

           (foreach wert wertliste
             (princ (strcat "\n" (itoa i) " - " wert))
             (setq i (1+ i)))

           (setq auswahl
             (PG:GetInteger
               (strcat "\nNummer waehlen [0-"
                       (itoa (length wertliste)) "]: ")
               0
               (length wertliste)))

           (setq ziel
             (if (> auswahl 0)
               (nth (1- auswahl) wertliste)
               nil))

           ;; -------------------------------------------------
           ;; PASSENDE PUNKTE NUR AUS CACHE
           ;; -------------------------------------------------
           (setq kandidaten nil)
           (foreach datensatz cache
             (setq wert (PG:CacheFilterValue datensatz filtertag))
             (if
               (or
                 (null ziel)
                 (and wert (PG:TextGleich-P wert ziel)))
               (setq kandidaten (cons datensatz kandidaten))))

           (setq kandidaten (reverse kandidaten)
                 gesamt (length kandidaten))

           (cond
             ((= gesamt 0)
              (princ "\nKeine passenden Bohrpunkte gefunden."))

             (T
              (princ
                (strcat "\n" (itoa gesamt) " Bohrpunkte ausgewaehlt."))

              (initget 7)
              (setq neueHoehe
                (getreal "\nNeue POS-Texthoehe eingeben: "))

              (if (null neueHoehe)
                (princ "\nKeine Texthoehe eingegeben.")
                (progn
                  ;; TEMP_POS nur einmal zeichnungsweit indexieren.
                  (princ "\nTEMP_POS-Zuordnungen werden einmalig indexiert ...")
                  (setq tempIndex (PG:BuildTempPosIndex doc))

                  (vla-StartUndoMark doc)
                  (setq undoGestartet T
                        echtePosGeaendert 0
                        tempPosGeaendert 0
                        ohneTempPos 0
                        uebersprungen 0
                        i 0)

                  (foreach datensatz kandidaten
                    (if (PG:SetCachedPosHeight datensatz neueHoehe)
                      (setq echtePosGeaendert (1+ echtePosGeaendert))
                      (setq uebersprungen (1+ uebersprungen)))

                    (if (= 1 (PG:UpdateIndexedTempPos
                               datensatz tempIndex neueHoehe))
                      (setq tempPosGeaendert (1+ tempPosGeaendert))
                      (setq ohneTempPos (1+ ohneTempPos)))

                    (setq i (1+ i))
                    (if (= 0 (rem i 500))
                      (princ
                        (strcat "\nBearbeitet: " (itoa i)
                                " / " (itoa gesamt)))))

                  (vla-EndUndoMark doc)
                  (setq undoGestartet nil)
                  (sssetfirst nil nil)
                  (vla-Regen doc acAllViewports)

                  (princ
                    (strcat
                      "\nPOS-Texthoehe bei "
                      (itoa echtePosGeaendert)
                      " Bohrpunkt(en) auf "
                      (rtos neueHoehe 2 2)
                      " gesetzt."))

                  (princ
                    (strcat
                      "\nTEMP_POS-Faehnchen angepasst: "
                      (itoa tempPosGeaendert)))

                  (if (> ohneTempPos 0)
                    (princ
                      (strcat
                        "\nBohrpunkte ohne vollstaendige TEMP_POS-Anzeige: "
                        (itoa ohneTempPos))))

                  (if (> uebersprungen 0)
                    (princ
                      (strcat
                        "\nEchtes POS nicht aenderbar: "
                        (itoa uebersprungen))))

                  (princ
                    (strcat
                      "\nLaufzeit: "
                      (rtos
                        (/ (- (getvar "MILLISECS") startZeit) 1000.0)
                        2
                        1)
                      " Sekunden."))

                  (princ "\nKein ATTSYNC wurde ausgefuehrt.")))))))))))

  (princ))

(princ "\nPOSGROESSE V1.1 geladen.")
(princ "\nBefehl: POSGROESSE")
(princ)
