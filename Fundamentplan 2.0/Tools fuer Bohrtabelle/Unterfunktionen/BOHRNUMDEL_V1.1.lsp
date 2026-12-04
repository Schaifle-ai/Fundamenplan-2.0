(vl-load-com)

;; ============================================================
;; BOHRNUMDEL V1.1
;;
;; Basis: BOHRNUMDEL V1.0
;; Performanceoptimierungen:
;; - Blockattribute je Bohrpunkt nur einmal lesen
;; - POS-Attributobjekt direkt im RAM-Cache merken
;; - Filterung ausschliesslich aus dem RAM-Cache
;; - TEMP_POS-Layer nur einmal zeichnungsweit durchsuchen
;; - TEMP_POS-Objekte nach Ursprungsblock-Handle indexieren
;; - POS und Sichtbarkeit ohne erneutes GetAttributes bearbeiten
;; - nur ein Block-Update je betroffenem Bohrpunkt
;; - nur ein abschliessendes REGEN
;;
;; Fachlogik unveraendert:
;; - Filter BEZEICHNUNG / STATIONSBEZEICHNUNG
;; - 0 = ALLE
;; - nur befuellte POS loeschen
;; - zugehoerige TEMP_POS-Objekte ueber FP_TEMP_POS bereinigen
;; - echtes POS nach TEMP_POS-Bereinigung wieder sichtbar schalten
;; - kein ATTSYNC
;; - BEZEICHNUNG, STATIONSBEZEICHNUNG, X/Y/Z und Geometrie unveraendert
;; - FP_BOHRNUM_MAX wird nicht veraendert
;; ============================================================

(defun BND-Trim (wert)
  (if wert (vl-string-trim " \t\r\n" wert) ""))

(defun BND-TextGleich-P (wert1 wert2)
  (= (strcase (BND-Trim wert1))
     (strcase (BND-Trim wert2))))

(defun BND-GetInteger (meldung minimum maximum / eingabe fertig)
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
      (T
       (setq fertig T))))
  eingabe)

(defun BND-AddUniqueString (wert liste / vorhanden eintrag)
  (setq vorhanden nil)
  (foreach eintrag liste
    (if (BND-TextGleich-P wert eintrag)
      (setq vorhanden T)))
  (if vorhanden liste (cons wert liste)))

;; ============================================================
;; EINMALIGE BOHRPUNKTANALYSE
;;
;; Rueckgabe:
;; 0 = Blockobjekt
;; 1 = POS-Attributobjekt
;; 2 = POS-Wert
;; 3 = BEZEICHNUNG
;; 4 = STATIONSBEZEICHNUNG
;; 5 = Block-Handle
;; ============================================================

(defun BND-AnalyseBlock
       (obj / atts att tag posAtt pos bez station handle ergebnis)
  (setq posAtt nil pos nil bez nil station nil handle nil ergebnis nil)

  (if
    (and
      obj
      (= (vla-get-ObjectName obj) "AcDbBlockReference")
      (= :vlax-true (vla-get-HasAttributes obj)))

    (progn
      (setq atts
        (vl-catch-all-apply
          'vlax-invoke
          (list obj 'GetAttributes)))

      (if (not (vl-catch-all-error-p atts))
        (progn
          (foreach att atts
            (setq tag (strcase (vla-get-TagString att)))
            (cond
              ((= tag "POS")
               (setq posAtt att
                     pos (vla-get-TextString att)))
              ((= tag "BEZEICHNUNG")
               (setq bez (vla-get-TextString att)))
              ((= tag "STATIONSBEZEICHNUNG")
               (setq station (vla-get-TextString att)))))

          (if
            (and
              posAtt
              bez
              (/= (BND-Trim bez) ""))
            (progn
              (setq handle (vla-get-Handle obj))
              (setq ergebnis
                (list obj posAtt pos bez station (strcase handle)))))))))

  ergebnis)

(defun BND-CacheFilterValue (datensatz filterTag)
  (if (= filterTag "STATIONSBEZEICHNUNG")
    (nth 4 datensatz)
    (nth 3 datensatz)))

;; ============================================================
;; FP_TEMP_POS XDATA
;; Rueckgabe: (BLOCKHANDLE OBJEKTART)
;; ============================================================

(defun BND-GetTempPosXData
       (ename / daten xdata appDaten werte blockHandle objektArt)
  (setq blockHandle nil objektArt nil)

  (if (and ename (entget ename))
    (progn
      (setq daten (entget ename '("FP_TEMP_POS"))
            xdata (assoc -3 daten))

      (if xdata
        (progn
          (setq appDaten (cadr xdata))
          (if
            (and
              appDaten
              (= (strcase (car appDaten)) "FP_TEMP_POS"))
            (progn
              (setq werte (cdr appDaten))
              (if
                (and (car werte) (= (caar werte) 1000))
                (setq blockHandle (cdar werte)))
              (if
                (and (cadr werte) (= (car (cadr werte)) 1000))
                (setq objektArt (cdr (cadr werte))))))))))

  (if (and blockHandle objektArt)
    (list (strcase blockHandle) (strcase objektArt))
    nil))

;; ============================================================
;; TEMP_POS-INDEX EINMAL AUFBAUEN
;;
;; Rueckgabe als Assoziationsliste:
;; (HANDLE ENAME ENAME ...)
;;
;; Nur TEXT / LINE1 / LINE2 auf Layer TEMP_POS werden aufgenommen.
;; ============================================================

(defun BND-TempIndexAdd (index handle ename / eintrag)
  (setq eintrag (assoc handle index))
  (if eintrag
    (subst
      (cons handle (cons ename (cdr eintrag)))
      eintrag
      index)
    (cons (list handle ename) index)))

(defun BND-BuildTempPosIndex
       (doc / modelSpace obj layerName ename xdata handle objektArt index)
  (setq index nil
        modelSpace (vla-get-ModelSpace doc))

  (vlax-for obj modelSpace
    (setq layerName
      (vl-catch-all-apply 'vla-get-Layer (list obj)))

    (if
      (and
        (not (vl-catch-all-error-p layerName))
        (= (strcase layerName) "TEMP_POS"))
      (progn
        (setq ename (vlax-vla-object->ename obj)
              xdata (BND-GetTempPosXData ename))

        (if xdata
          (progn
            (setq handle (car xdata)
                  objektArt (cadr xdata))
            (if (member objektArt '("TEXT" "LINE1" "LINE2"))
              (setq index
                (BND-TempIndexAdd index handle ename))))))))

  index)

(defun BND-DeleteIndexedTempPos
       (tempIndex blockHandle / eintrag ename ergebnis anzahl)
  (setq anzahl 0
        eintrag (assoc (strcase blockHandle) tempIndex))

  (if eintrag
    (foreach ename (cdr eintrag)
      (if (and ename (entget ename))
        (progn
          (setq ergebnis
            (vl-catch-all-apply 'entdel (list ename)))
          (if
            (and
              (not (vl-catch-all-error-p ergebnis))
              (null (entget ename)))
            (setq anzahl (1+ anzahl)))))))

  anzahl)

;; ============================================================
;; POS DIREKT UEBER GECACHTES ATTRIBUT LEEREN
;;
;; Bei TEMP_POS-Bereinigung wird POS wieder sichtbar geschaltet.
;; Nur ein Block-Update am Ende.
;; ============================================================

(defun BND-ClearCachedPos
       (datensatz tempGefunden / obj posAtt ergebnis sichtErgebnis)
  (setq obj (nth 0 datensatz)
        posAtt (nth 1 datensatz))

  (setq ergebnis
    (vl-catch-all-apply
      'vla-put-TextString
      (list posAtt "")))

  (if (vl-catch-all-error-p ergebnis)
    nil
    (progn
      (if tempGefunden
        (progn
          (setq sichtErgebnis
            (vl-catch-all-apply
              'vla-put-Invisible
              (list posAtt :vlax-false)))
          ;; Sichtbarkeitsfehler verhindert das POS-Leeren nicht.
          ))
      (vla-Update obj)
      T)))

;; ============================================================
;; HAUPTBEFEHL
;; ============================================================

(defun c:BOHRNUMDEL
       (/ *error* doc undoOffen startZeit p1 p2 ss i ent obj datensatz cache
        filterArt filterTag listenName filterListe filterWert auswahl zielWert
        kandidaten tempIndex tempVorhanden anzahlTemp cnt tempPunkteBereinigt
        tempObjekteGeloescht gesamt)

  (vl-load-com)

  (setq doc
    (vla-get-ActiveDocument
      (vlax-get-acad-object)))

  (setq undoOffen nil
        startZeit (getvar "MILLISECS"))

  (defun *error* (meldung)
    (if undoOffen
      (progn
        (vl-catch-all-apply 'vla-EndUndoMark (list doc))
        (setq undoOffen nil)))

    (if
      (and
        meldung
        (not
          (member
            (strcase meldung)
            '("FUNCTION CANCELLED" "QUIT / EXIT ABORT"))))
      (princ
        (strcat "\nFehler in BOHRNUMDEL: " meldung)))
    (princ))

  (princ "\n\n====================================")
  (princ "\n          BOHRNUMDEL V1.1")
  (princ "\n====================================")
  (princ "\nLoescht POS und bereinigt zugehoerige TEMP_POS-Objekte.")
  (princ "\nKein ATTSYNC. FP_BOHRNUM_MAX bleibt unveraendert.")

  (setq p1
    (getpoint "\nErste Ecke des Bereichs waehlen: "))

  (if p1
    (setq p2
      (getcorner p1 "\nGegenueberliegende Ecke waehlen: ")))

  (cond
    ((not (and p1 p2))
     (princ "\nBOHRNUMDEL abgebrochen."))

    (T
     (setq ss
       (ssget
         "_W"
         p1
         p2
         '((0 . "INSERT") (66 . 1))))

     (cond
       ((null ss)
        (princ
          "\nIm gewaehlten Bereich wurden keine attributierten Blockreferenzen gefunden."))

       (T
        (initget "Bezeichnung Station")
        (setq filterArt
          (getkword
            "\nFiltern nach [Bezeichnung/Station] <Bezeichnung>: "))
        (if (null filterArt)
          (setq filterArt "Bezeichnung"))

        (if (= filterArt "Station")
          (setq filterTag "STATIONSBEZEICHNUNG"
                listenName "Stationen")
          (setq filterTag "BEZEICHNUNG"
                listenName "Bezeichnungen"))

        ;; ----------------------------------------------------
        ;; BLOCKE EINMAL ANALYSIEREN
        ;; ----------------------------------------------------
        (princ "\nBohrpunktdaten werden einmalig eingelesen ...")
        (setq cache nil
              filterListe nil
              i 0)

        (repeat (sslength ss)
          (setq ent (ssname ss i)
                obj (vlax-ename->vla-object ent)
                datensatz (BND-AnalyseBlock obj))

          (if datensatz
            (progn
              (setq cache (cons datensatz cache)
                    filterWert
                      (BND-CacheFilterValue datensatz filterTag))

              (if
                (and
                  filterWert
                  (/= (BND-Trim filterWert) ""))
                (setq filterListe
                  (BND-AddUniqueString
                    (BND-Trim filterWert)
                    filterListe)))))

          (setq i (1+ i)))

        (cond
          ((null filterListe)
           (if (= filterArt "Station")
             (princ
               "\nKeine befuellten STATIONSBEZEICHNUNGEN gefunden.")
             (princ
               "\nKeine Bohrpunktbloecke mit POS und BEZEICHNUNG gefunden.")))

          (T
           (setq filterListe (acad_strlsort filterListe))
           (princ (strcat "\nGefundene " listenName ":"))
           (princ "\n0 - ALLE")
           (setq i 1)

           (foreach filterWert filterListe
             (princ
               (strcat "\n" (itoa i) " - " filterWert))
             (setq i (1+ i)))

           (setq auswahl
             (BND-GetInteger
               (strcat
                 "\nNummer waehlen [0-"
                 (itoa (length filterListe))
                 "]: ")
               0
               (length filterListe)))

           (setq zielWert
             (if (> auswahl 0)
               (nth (1- auswahl) filterListe)
               nil))

           ;; -------------------------------------------------
           ;; PASSENDE NUMMERIERTE BOHRPUNKTE NUR AUS CACHE
           ;; -------------------------------------------------
           (setq kandidaten nil)
           (foreach datensatz cache
             (setq filterWert
               (BND-CacheFilterValue datensatz filterTag))

             (if
               (and
                 (/= (BND-Trim (nth 2 datensatz)) "")
                 (or
                   (null zielWert)
                   (and
                     filterWert
                     (BND-TextGleich-P filterWert zielWert))))
               (setq kandidaten
                 (cons datensatz kandidaten))))

           (setq kandidaten (reverse kandidaten)
                 gesamt (length kandidaten))

           (princ
             (strcat
               "\nZu bearbeitende nummerierte Bohrpunkte: "
               (itoa gesamt)))

           ;; -------------------------------------------------
           ;; TEMP_POS NUR EINMAL ZEICHNUNGSWEIT INDEXIEREN
           ;; -------------------------------------------------
           (princ "\nTEMP_POS-Zuordnungen werden einmalig indexiert ...")
           (setq tempIndex
             (BND-BuildTempPosIndex doc))

           ;; -------------------------------------------------
           ;; AENDERUNGEN
           ;; -------------------------------------------------
           (vla-StartUndoMark doc)
           (setq undoOffen T
                 cnt 0
                 tempPunkteBereinigt 0
                 tempObjekteGeloescht 0)

           (foreach datensatz kandidaten
             (setq anzahlTemp
               (BND-DeleteIndexedTempPos
                 tempIndex
                 (nth 5 datensatz)))

             (setq tempVorhanden (> anzahlTemp 0))

             (if
               (BND-ClearCachedPos
                 datensatz
                 tempVorhanden)
               (progn
                 (setq cnt (1+ cnt))

                 (if tempVorhanden
                   (progn
                     (setq tempPunkteBereinigt
                       (1+ tempPunkteBereinigt))
                     (setq tempObjekteGeloescht
                       (+ tempObjekteGeloescht anzahlTemp))))

                 (if (= 0 (rem cnt 500))
                   (princ
                     (strcat
                       "\nBearbeitet: "
                       (itoa cnt)
                       " / "
                       (itoa gesamt)))))))

           (vla-EndUndoMark doc)
           (setq undoOffen nil)

           (vla-Regen doc acAllViewports)

           ;; -------------------------------------------------
           ;; ERGEBNIS
           ;; -------------------------------------------------
           (if (null zielWert)
             (princ
               (strcat
                 "\nBohrnummern aller gueltigen Bohrpunkte geloescht: "
                 (itoa cnt)))
             (princ
               (strcat
                 "\nBohrnummern mit "
                 filterTag
                 " \""
                 zielWert
                 "\" geloescht: "
                 (itoa cnt))))

           (princ
             (strcat
               "\nBohrpunkte mit TEMP_POS bereinigt: "
               (itoa tempPunkteBereinigt)))

           (princ
             (strcat
               "\nTEMP_POS-Objekte geloescht: "
               (itoa tempObjekteGeloescht)))

           (princ
             (strcat
               "\nLaufzeit: "
               (rtos
                 (/ (- (getvar "MILLISECS") startZeit) 1000.0)
                 2
                 1)
               " Sekunden."))

           (princ "\nKein ATTSYNC wurde ausgefuehrt.")
           (princ "\nFP_BOHRNUM_MAX wurde nicht veraendert.")))))))

  (princ))

(princ "\nBOHRNUMDEL V1.1 geladen.")
(princ "\nBefehl: BOHRNUMDEL")
(princ)
