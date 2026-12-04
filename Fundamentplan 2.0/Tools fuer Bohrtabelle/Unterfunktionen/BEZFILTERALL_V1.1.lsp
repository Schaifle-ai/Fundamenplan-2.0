(vl-load-com)

;; ============================================================
;; BEZFILTERALL V1.1
;;
;; Basis: BEZFILTERALL V1.0
;;
;; Aenderungen:
;; - Die bisherige dumme Linienauswahl aus dem gesamten Fenster
;;   wurde durch eine bohrpunktbezogene Linienermittlung ersetzt.
;; - Linienabfrage bei BEZEICHNUNG nur fuer:
;;     0 = ALLE
;;     Bandmitte
;;     Bandende
;;     Roboterkonsole
;;     Stationsmitte
;; - Beim Filter STATIONSBEZEICHNUNG wird die Linienabfrage immer
;;   angeboten, auch bei 0 = ALLE.
;; - Bei "Linien mitnehmen? = Nein" wird keine Liniengeometrie
;;   untersucht. Das verbessert die Performance bei grossen Mengen.
;; - Bei "Ja" werden nur LINE-Objekte auf
;;     LG65_Mittellinien / LG65_Bandenden
;;   aufgenommen, deren Start- UND Endpunkt innerhalb 0.5 mm einem
;;   tatsaechlich gefilterten Bohrpunkt zugeordnet werden koennen.
;;
;; Sicherheitsregeln:
;; - Keine Zeichnungsobjekte werden veraendert.
;; - POS muss nicht vorhanden oder befuellt sein.
;; - Filterung weiterhin nach BEZEICHNUNG oder STATIONSBEZEICHNUNG.
;; - 0 = ALLE bleibt erhalten.
;; ============================================================

;; ------------------------------------------------------------
;; GRUNDFUNKTIONEN
;; ------------------------------------------------------------

(defun BF:Trim (wert)
  (if wert (vl-string-trim " \t\r\n" wert) "")
)

(defun BF:TextEqual-P (a b)
  (= (strcase (BF:Trim a)) (strcase (BF:Trim b)))
)

(defun BF:GetEname (obj)
  (cond
    ((= (type obj) 'ENAME) obj)
    ((= (type obj) 'VLA-OBJECT) (vlax-vla-object->ename obj))
    (T nil)
  )
)

(defun BF:GetAttrValue (ent tag / att ed wert)
  (setq ent (BF:GetEname ent)
        wert nil)
  (if (and ent
           (= (cdr (assoc 0 (entget ent))) "INSERT")
           (= (cdr (assoc 66 (entget ent))) 1))
    (progn
      (setq att (entnext ent))
      (while (and att
                  (= "ATTRIB" (cdr (assoc 0 (setq ed (entget att))))))
        (if (= (strcase (cdr (assoc 2 ed))) (strcase tag))
          (setq wert (cdr (assoc 1 ed)))
        )
        (setq att (entnext att))
      )
    )
  )
  wert
)

(defun GetBez (ent)
  (BF:GetAttrValue ent "BEZEICHNUNG")
)

(defun BF:GetStation (ent)
  (BF:GetAttrValue ent "STATIONSBEZEICHNUNG")
)

(defun BF:HatFilterAttribut (ent tag / wert)
  (setq wert (BF:GetAttrValue ent tag))
  (and wert (/= (BF:Trim wert) ""))
)

(defun BF:AddUnique (wert liste)
  (if (member wert liste) liste (cons wert liste))
)

(defun BF:GetInteger (meldung minimum maximum / eingabe fertig)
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
      (T (setq fertig T))
    )
  )
  eingabe
)

(defun BF:InSelectionSet-P (ent sel / index gefunden)
  (setq index 0 gefunden nil)
  (if (and ent sel)
    (while (and (< index (sslength sel)) (not gefunden))
      (if (= ent (ssname sel index)) (setq gefunden T))
      (setq index (1+ index))
    )
  )
  gefunden
)

(defun BF:AddToSelection (ent sel)
  (if (and ent (entget ent) (not (BF:InSelectionSet-P ent sel)))
    (ssadd ent sel)
  )
  sel
)

;; ------------------------------------------------------------
;; BOHRPUNKTE FILTERN
;; ------------------------------------------------------------

(defun BF:SelectAll (ss tag / i ent sel)
  (setq sel (ssadd) i 0)
  (while (< i (sslength ss))
    (setq ent (ssname ss i))
    (if (BF:HatFilterAttribut ent tag) (ssadd ent sel))
    (setq i (1+ i))
  )
  sel
)

(defun BF:SelectByAttribute (ss tag ziel / i ent wert sel)
  (setq sel (ssadd) i 0)
  (while (< i (sslength ss))
    (setq ent (ssname ss i))
    (if (BF:HatFilterAttribut ent tag)
      (progn
        (setq wert (BF:GetAttrValue ent tag))
        (if (and wert (BF:TextEqual-P wert ziel))
          (ssadd ent sel)
        )
      )
    )
    (setq i (1+ i))
  )
  sel
)

;; ------------------------------------------------------------
;; PUNKTDATEN DER GEFILTERTEN BOHRPUNKTE
;; ------------------------------------------------------------

(defun BF:GetInsertionPointWCS (ent / obj erg pt)
  (setq obj (vlax-ename->vla-object ent)
        erg (vl-catch-all-apply 'vlax-get (list obj 'InsertionPoint)))
  (if (not (vl-catch-all-error-p erg))
    (progn
      (setq pt (if (= (type erg) 'VARIANT) (vlax-variant-value erg) erg))
      (if (= (type pt) 'SAFEARRAY) (setq pt (vlax-safearray->list pt)))
      pt
    )
    nil
  )
)

(defun BF:SelectionPoints (sel / i ent pt result)
  (setq i 0 result nil)
  (while (< i (sslength sel))
    (setq ent (ssname sel i)
          pt (BF:GetInsertionPointWCS ent))
    (if pt (setq result (cons pt result)))
    (setq i (1+ i))
  )
  result
)

;; ------------------------------------------------------------
;; MECHANICAL-KOMPATIBLER RASTERINDEX
;; ------------------------------------------------------------

(defun BF:FloorInt (wert / ganz)
  (setq ganz (fix wert))
  (if (and (< wert 0.0) (/= wert ganz)) (1- ganz) ganz)
)

(defun BF:GridCoord (wert cellSize)
  (BF:FloorInt (/ wert cellSize))
)

(defun BF:GridKey (ix iy)
  (strcat (itoa ix) "|" (itoa iy))
)

(defun BF:DictCreate (/ erg)
  (setq erg
    (vl-catch-all-apply 'vlax-create-object (list "Scripting.Dictionary")))
  (if (vl-catch-all-error-p erg) nil erg)
)

(defun BF:DictUnwrap (wert)
  (if (= (type wert) 'VARIANT) (vlax-variant-value wert) wert)
)

(defun BF:DictExists (dict key / erg wert)
  (setq erg
    (vl-catch-all-apply 'vlax-invoke-method (list dict 'Exists key)))
  (if (vl-catch-all-error-p erg)
    nil
    (progn
      (setq wert (BF:DictUnwrap erg))
      (cond
        ((null wert) nil)
        ((numberp wert) (/= wert 0))
        ((= wert :vlax-true) T)
        (T nil)
      )
    )
  )
)

(defun BF:DictGet (dict key / erg)
  (setq erg
    (vl-catch-all-apply 'vlax-get-property (list dict 'Item key)))
  (if (vl-catch-all-error-p erg) nil (BF:DictUnwrap erg))
)

(defun BF:DictSet (dict key value / erg)
  (if (BF:DictExists dict key)
    (setq erg
      (vl-catch-all-apply 'vlax-put-property (list dict 'Item key value)))
    (setq erg
      (vl-catch-all-apply 'vlax-invoke-method (list dict 'Add key value)))
  )
  (not (vl-catch-all-error-p erg))
)

(defun BF:BuildPointIndex (punkte cellSize / index countDict pt ix iy key count itemKey)
  (setq index (BF:DictCreate)
        countDict (BF:DictCreate))
  (if (and index countDict)
    (progn
      (foreach pt punkte
        (setq ix (BF:GridCoord (car pt) cellSize)
              iy (BF:GridCoord (cadr pt) cellSize)
              key (BF:GridKey ix iy))
        (if (BF:DictExists countDict key)
          (progn
            (setq count (BF:DictGet countDict key))
            (if (numberp count)
              (setq count (1+ count))
              (setq count 1)
            )
          )
          (setq count 1)
        )
        (BF:DictSet countDict key count)
        (setq itemKey (strcat key "#" (itoa count)))
        (BF:DictSet index itemKey
          (strcat (rtos (car pt) 2 8) "|" (rtos (cadr pt) 2 8)))
      )
      (list index countDict)
    )
    (progn
      (if index (vlax-release-object index))
      (if countDict (vlax-release-object countDict))
      nil
    )
  )
)

(defun BF:SplitXY (text / p)
  (setq p (vl-string-search "|" text))
  (if p
    (list (atof (substr text 1 p))
          (atof (substr text (+ p 2))))
    nil
  )
)

(defun BF:PointMatchesIndexed-P
       (pt spatial cellSize tol / index countDict ix iy dx dy key count n encoded xy dist gefunden)
  (setq index (car spatial)
        countDict (cadr spatial)
        ix (BF:GridCoord (car pt) cellSize)
        iy (BF:GridCoord (cadr pt) cellSize)
        dx -1
        gefunden nil)
  (while (and (<= dx 1) (not gefunden))
    (setq dy -1)
    (while (and (<= dy 1) (not gefunden))
      (setq key (BF:GridKey (+ ix dx) (+ iy dy)))
      (if (BF:DictExists countDict key)
        (progn
          (setq count (BF:DictGet countDict key)
                n 1)
          (if (not (numberp count)) (setq count 0))
          (while (and (<= n count) (not gefunden))
            (setq encoded (BF:DictGet index (strcat key "#" (itoa n)))
                  xy (if encoded (BF:SplitXY encoded) nil))
            (if xy
              (progn
                (setq dist
                  (distance
                    (list (car pt) (cadr pt) 0.0)
                    (list (car xy) (cadr xy) 0.0)))
                (if (<= dist tol) (setq gefunden T))
              )
            )
            (setq n (1+ n))
          )
        )
      )
      (setq dy (1+ dy))
    )
    (setq dx (1+ dx))
  )
  gefunden
)

(defun BF:PointMatchesLinear-P (pt punkte tol / test gefunden)
  (setq gefunden nil)
  (foreach test punkte
    (if (<=
          (distance
            (list (car pt) (cadr pt) 0.0)
            (list (car test) (cadr test) 0.0))
          tol)
      (setq gefunden T)
    )
  )
  gefunden
)

(defun BF:ReleasePointIndex (spatial)
  (if spatial
    (progn
      (if (car spatial) (vlax-release-object (car spatial)))
      (if (cadr spatial) (vlax-release-object (cadr spatial)))
    )
  )
)

;; ------------------------------------------------------------
;; ENTSCHEIDUNG, OB DIE LINIENABFRAGE ERSCHEINT
;; ------------------------------------------------------------

(defun BF:BezeichnungMitLinienabfrage-P (auswahl ziel)
  (or (= auswahl 0)
      (BF:TextEqual-P ziel "Bandmitte")
      (BF:TextEqual-P ziel "Bandende")
      (BF:TextEqual-P ziel "Roboterkonsole")
      (BF:TextEqual-P ziel "Stationsmitte"))
)

(defun BF:LinienabfrageNoetig-P (filterart auswahl ziel)
  (if (= filterart "Station")
    T
    (BF:BezeichnungMitLinienabfrage-P auswahl ziel)
  )
)

;; ------------------------------------------------------------
;; INTELLIGENTE LINIENERMITTLUNG
;;
;; Eine Linie wird nur aufgenommen, wenn Start- UND Endpunkt
;; einem Punkt der gefilterten Bohrpunktauswahl entsprechen.
;; ------------------------------------------------------------

(defun BF:AddRelatedLines
       (p1 p2 sel / punkte tol cellSize spatial linienSS i ent obj start ende startOK endeOK anzahl)
  (setq punkte (BF:SelectionPoints sel)
        tol 0.5
        cellSize tol
        spatial nil
        anzahl 0)

  (if punkte
    (progn
      (setq spatial (BF:BuildPointIndex punkte cellSize))
      (if (null spatial)
        (princ "\nHinweis: Raumindex nicht verfuegbar. Lineare Punktsuche wird verwendet.")
      )

      ;; Nur Linien im urspruenglich gewaehlt Bereich untersuchen.
      (setq linienSS
        (ssget "_W" p1 p2
          '((0 . "LINE")
            (-4 . "<OR")
            (8 . "LG65_Mittellinien")
            (8 . "LG65_Bandenden")
            (-4 . "OR>"))))

      (if linienSS
        (progn
          (setq i 0)
          (while (< i (sslength linienSS))
            (setq ent (ssname linienSS i)
                  obj (vlax-ename->vla-object ent)
                  start (vlax-get obj 'StartPoint)
                  ende (vlax-get obj 'EndPoint))

            (if spatial
              (setq startOK (BF:PointMatchesIndexed-P start spatial cellSize tol)
                    endeOK  (BF:PointMatchesIndexed-P ende spatial cellSize tol))
              (setq startOK (BF:PointMatchesLinear-P start punkte tol)
                    endeOK  (BF:PointMatchesLinear-P ende punkte tol))
            )

            (if (and startOK endeOK)
              (if (not (BF:InSelectionSet-P ent sel))
                (progn
                  (ssadd ent sel)
                  (setq anzahl (1+ anzahl))
                )
              )
            )
            (setq i (1+ i))
          )
        )
      )
      (BF:ReleasePointIndex spatial)
    )
  )
  (list sel anzahl)
)

(defun BF:OptionalRelatedLines (p1 p2 sel / wahl)
  (princ "\n\nLinien mitnehmen?")
  (princ "\n1 = Ja")
  (princ "\n2 = Nein")
  (setq wahl (BF:GetInteger "\nAuswahl [1-2]: " 1 2))
  (if (= wahl 1)
    (BF:AddRelatedLines p1 p2 sel)
    (list sel 0)
  )
)

;; ------------------------------------------------------------
;; FINALE AUSWAHL
;; ------------------------------------------------------------

(defun BF:SetFinalSelection (sel bohrpunktAnzahl linienAnzahl)
  (if (and sel (> (sslength sel) 0))
    (progn
      (sssetfirst nil sel)
      (princ (strcat "\n\nBohrpunkte ausgewaehlt: " (itoa bohrpunktAnzahl)))
      (princ (strcat "\nLinien zusaetzlich ausgewaehlt: " (itoa linienAnzahl)))
      (princ (strcat "\nObjekte insgesamt ausgewaehlt: " (itoa (sslength sel))))
    )
    (princ "\nKeine passenden Objekte gefunden.")
  )
  (princ)
)

;; ------------------------------------------------------------
;; HAUPTBEFEHL
;; ------------------------------------------------------------

(defun c:BEZFILTERALL
       (/ *error* p1 p2 ss filterart filtertag listenname wertliste wert i ent
          auswahl ziel sel bohrpunktAnzahl linienErgebnis linienAnzahl
          linienAbfrage spatial)

  (vl-load-com)
  (setq spatial nil)

  (defun *error* (meldung)
    (BF:ReleasePointIndex spatial)
    (if (and meldung
             (/= (strcase meldung) "FUNCTION CANCELLED")
             (/= (strcase meldung) "QUIT / EXIT ABORT"))
      (princ (strcat "\nFehler in BEZFILTERALL: " meldung))
    )
    (princ)
  )

  (princ "\n\n====================================")
  (princ "\n        BEZFILTERALL V1.1")
  (princ "\n====================================")
  (princ "\nIntelligente bohrpunktbezogene Linienauswahl.")

  (setq p1 (getpoint "\nErste Ecke waehlen: "))
  (if p1
    (setq p2 (getcorner p1 "\nGegenueberliegende Ecke waehlen: "))
  )

  (cond
    ((not (and p1 p2))
     (princ "\nBEZFILTERALL abgebrochen."))

    (T
     (setq ss (ssget "_W" p1 p2 '((0 . "INSERT"))))
     (cond
       ((null ss)
        (princ "\nKeine Bloecke im gewaehlten Bereich gefunden."))

       (T
        (initget "Bezeichnung Station")
        (setq filterart
          (getkword "\nFiltern nach [Bezeichnung/Station] <Bezeichnung>: "))
        (if (null filterart) (setq filterart "Bezeichnung"))

        (if (= filterart "Station")
          (setq filtertag "STATIONSBEZEICHNUNG" listenname "Stationen")
          (setq filtertag "BEZEICHNUNG" listenname "Bezeichnungen")
        )

        (setq wertliste nil i 0)
        (while (< i (sslength ss))
          (setq ent (ssname ss i))
          (if (BF:HatFilterAttribut ent filtertag)
            (progn
              (setq wert (BF:Trim (BF:GetAttrValue ent filtertag)))
              (if (/= wert "")
                (setq wertliste (BF:AddUnique wert wertliste))
              )
            )
          )
          (setq i (1+ i))
        )

        (cond
          ((null wertliste)
           (if (= filterart "Station")
             (princ "\nKeine befuellten STATIONSBEZEICHNUNGEN gefunden.")
             (princ "\nKeine befuellten BEZEICHNUNGEN gefunden.")))

          (T
           (setq wertliste (acad_strlsort wertliste))
           (princ (strcat "\n\nGefundene " listenname ":"))
           (princ "\n0 - ALLE")
           (setq i 1)
           (foreach wert wertliste
             (princ (strcat "\n" (itoa i) " - " wert))
             (setq i (1+ i))
           )

           (setq auswahl
             (BF:GetInteger
               (strcat "\nNummer waehlen [0-" (itoa (length wertliste)) "]: ")
               0
               (length wertliste)))

           (if (= auswahl 0)
             (progn
               (setq ziel nil)
               (setq sel (BF:SelectAll ss filtertag))
             )
             (progn
               (setq ziel (nth (1- auswahl) wertliste))
               (setq sel (BF:SelectByAttribute ss filtertag ziel))
             )
           )

           (cond
             ((or (null sel) (= (sslength sel) 0))
              (princ "\nKeine passenden Bohrpunkte gefunden."))

             (T
              (setq bohrpunktAnzahl (sslength sel)
                    linienAnzahl 0
                    linienAbfrage
                      (BF:LinienabfrageNoetig-P filterart auswahl ziel))

              (if linienAbfrage
                (progn
                  (setq linienErgebnis (BF:OptionalRelatedLines p1 p2 sel)
                        sel (car linienErgebnis)
                        linienAnzahl (cadr linienErgebnis))
                )
                (princ "\nFuer diese Bezeichnung ist keine Linienermittlung vorgesehen.")
              )

              (BF:SetFinalSelection sel bohrpunktAnzahl linienAnzahl)
             )
           )
          )
        )
       )
     )
    )
  )
  (princ)
)

(princ "\nBEZFILTERALL V1.1 geladen.")
(princ "\nBefehl: BEZFILTERALL")
(princ)
