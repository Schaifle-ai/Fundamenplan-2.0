(vl-load-com)

;; ============================================================
;; POSMASK V0.4 TEST
- Basis: funktionierende POSMASK V0.3 TEST
;; Performanceoptimierung:
;; - kein DRAWORDER-Aufruf mehr pro einzelner Maske
;; - alle sichtbaren POS-/TEMP_POS-Texte werden gesammelt
;; - genau ein gemeinsamer DRAWORDER-Aufruf am Ende
;; - REGENMODE waehrend der Erzeugung deaktiviert
;; - nur ein abschliessendes REGEN
;; - Attribute weiterhin robust ueber ENTNEXT/ENTGET lesen
;; ============================================================

(defun PM-Trim (s) (if s (vl-string-trim " \t\r\n" s) ""))
(defun PM-TextEqual (a b) (= (strcase (PM-Trim a)) (strcase (PM-Trim b))))
(defun PM-GetInteger (msg lo hi / v ok)
  (setq ok nil)
  (while (not ok)
    (setq v (getint msg))
    (cond ((null v) (princ "\nEingabe erforderlich."))
          ((or (< v lo) (> v hi)) (princ (strcat "\nBitte " (itoa lo) " bis " (itoa hi) " eingeben.")))
          (T (setq ok T)))) v)
(defun PM-EnsureRegApp (app) (if (not (tblsearch "APPID" app)) (regapp app)))
(defun PM-EnsureLayer (doc name / layers layer)
  (setq layers (vla-get-Layers doc)
        layer (vl-catch-all-apply 'vla-Item (list layers name)))
  (if (vl-catch-all-error-p layer) (setq layer (vla-Add layers name)))
  (vl-catch-all-apply 'vla-put-Color (list layer 250)) layer)

;; Robust: Attribute ueber Entity-Kette lesen.
;; Rueckgabe: (blockObj posAttObj pos bez station handle)
(defun PM-AnalyseEname (en / ed aed att tag posAtt pos bez station obj res)
  (setq res nil posAtt nil pos nil bez nil station nil)
  (if (and en (= (type en) 'ENAME)
           (setq ed (entget en))
           (= (cdr (assoc 0 ed)) "INSERT")
           (= (cdr (assoc 66 ed)) 1))
    (progn
      (setq att (entnext en))
      (while (and att (setq aed (entget att)) (= (cdr (assoc 0 aed)) "ATTRIB"))
        (setq tag (strcase (cdr (assoc 2 aed))))
        (cond
          ((= tag "POS")
           (setq pos (cdr (assoc 1 aed))
                 posAtt (vlax-ename->vla-object att)))
          ((= tag "BEZEICHNUNG") (setq bez (cdr (assoc 1 aed))))
          ((= tag "STATIONSBEZEICHNUNG") (setq station (cdr (assoc 1 aed)))))
        (setq att (entnext att)))
      (if (and posAtt pos (/= (PM-Trim pos) "") bez (/= (PM-Trim bez) ""))
        (progn
          (setq obj (vlax-ename->vla-object en))
          (setq res (list obj posAtt pos bez station (strcase (cdr (assoc 5 ed))))))))) res)

(defun PM-FilterValue (ds tag) (if (= tag "STATIONSBEZEICHNUNG") (nth 4 ds) (nth 3 ds)))
(defun PM-AddUnique (v lst / found x)
  (setq found nil) (foreach x lst (if (PM-TextEqual v x) (setq found T)))
  (if found lst (cons v lst)))

(defun PM-GetTempXData (ename / data xd app vals h art)
  (if (and ename (= (type ename) 'ENAME) (entget ename))
    (progn
      (setq data (entget ename '("FP_TEMP_POS")) xd (assoc -3 data))
      (if xd (progn (setq app (cadr xd))
        (if (and app (= (strcase (car app)) "FP_TEMP_POS"))
          (progn (setq vals (cdr app))
            (if (and (car vals) (= (caar vals) 1000)) (setq h (strcase (cdar vals))))
            (if (and (cadr vals) (= (car (cadr vals)) 1000)) (setq art (strcase (cdr (cadr vals)))))))))))
  (if (and h art) (list h art) nil))

(defun PM-BuildTempTextIndex (doc / ms obj layer en xd idx)
  (setq idx nil ms (vla-get-ModelSpace doc))
  (vlax-for obj ms
    (setq layer (vl-catch-all-apply 'vla-get-Layer (list obj)))
    (if (and (not (vl-catch-all-error-p layer)) (= (strcase layer) "TEMP_POS"))
      (progn
        (setq en (vlax-vla-object->ename obj) xd (PM-GetTempXData en))
        (if (and xd (= (cadr xd) "TEXT") (= (vla-get-ObjectName obj) "AcDbText"))
          (setq idx (cons (cons (car xd) obj) idx)))))) idx)

(defun PM-SetMaskXData (ename handle / ed)
  (PM-EnsureRegApp "FP_POS_MASK")
  (if (and ename (setq ed (entget ename '("*"))))
    (progn
      (entmod (append ed (list (list -3 (list "FP_POS_MASK" (cons 1000 (strcase handle)))))))
      (entupd ename))))
(defun PM-GetMaskHandle (ename / data xd app vals)
  (if (and ename (= (type ename) 'ENAME) (entget ename))
    (progn
      (setq data (entget ename '("FP_POS_MASK")) xd (assoc -3 data))
      (if xd (progn (setq app (cadr xd))
        (if (and app (= (strcase (car app)) "FP_POS_MASK"))
          (progn (setq vals (cdr app))
            (if (and (car vals) (= (caar vals) 1000)) (strcase (cdar vals))))))))))
(defun PM-MaskIndexAdd (idx h en / a)
  (setq a (assoc h idx))
  (if a (subst (cons h (cons en (cdr a))) a idx) (cons (list h en) idx)))
(defun PM-BuildMaskIndex (/ ss i en h idx)
  (setq idx nil ss (ssget "_X" '((0 . "WIPEOUT") (8 . "FP_POS_MASK"))))
  (if ss (progn (setq i 0) (repeat (sslength ss)
    (setq en (ssname ss i) h (PM-GetMaskHandle en))
    (if h (setq idx (PM-MaskIndexAdd idx h en))) (setq i (1+ i))))) idx)
(defun PM-DeleteMaskEntry (entry / en n)
  (setq n 0) (if entry (foreach en (cdr entry)
    (if (and en (entget en)) (progn (entdel en) (setq n (1+ n)))))) n)

(defun PM-ObjectVisibleP (obj / inv)
  (cond ((vlax-property-available-p obj 'Invisible)
         (setq inv (vla-get-Invisible obj)) (= inv :vlax-false))
        ((vlax-property-available-p obj 'Visible) (= (vla-get-Visible obj) :vlax-true))
        (T T)))
(defun PM-GetVisibleTextObject (ds idx / a p)
  (setq a (assoc (nth 5 ds) idx))
  (if a (cdr a) (progn (setq p (nth 1 ds)) (if (PM-ObjectVisibleP p) p nil))))
(defun PM-GetHeight (obj / h)
  (setq h (vl-catch-all-apply 'vla-get-Height (list obj)))
  (if (or (vl-catch-all-error-p h) (not (numberp h))) 1.0 h))
(defun PM-GetBoundingBox (obj / mn mx r)
  (setq r (vl-catch-all-apply 'vla-GetBoundingBox (list obj 'mn 'mx)))
  (if (vl-catch-all-error-p r) nil
    (list (vlax-safearray->list mn) (vlax-safearray->list mx))))
(defun PM-MakePolyline (mn mx pad / x1 y1 x2 y2 z)
  (setq x1 (- (car mn) pad) y1 (- (cadr mn) pad) x2 (+ (car mx) pad) y2 (+ (cadr mx) pad)
        z (if (caddr mn) (caddr mn) 0.0))
  (entmakex (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") (cons 8 "FP_POS_MASK")
    '(100 . "AcDbPolyline") '(90 . 4) '(70 . 1) (cons 38 z)
    (cons 10 (list x1 y1)) (cons 10 (list x2 y1)) (cons 10 (list x2 y2)) (cons 10 (list x1 y2)))))
(defun PM-CreateWipeout (mn mx pad textObj handle / pl before after r maskEn)
  (setq pl (PM-MakePolyline mn mx pad))
  (if pl (progn
    (setq before (entlast)
          r (vl-catch-all-apply 'vl-cmdf (list "_.WIPEOUT" "_Polyline" pl "_Yes"))
          after (entlast))
    (if (and (not (vl-catch-all-error-p r)) after (/= after before)
             (entget after) (= (cdr (assoc 0 (entget after))) "WIPEOUT"))
      (progn
        (setq maskEn after)
        (entmod (subst (cons 8 "FP_POS_MASK") (assoc 8 (entget maskEn)) (entget maskEn)))
        (PM-SetMaskXData maskEn handle)
        maskEn)
      (progn (if (entget pl) (entdel pl)) nil))) nil))

(defun PM-MainCreate (/ doc p1 p2 ss i en ds cache filterArt filterTag listName values v choice target candidates tempIdx maskIdx textObj textEn textSS bbox height pad old made deleted skipped processed start)
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)) start (getvar "MILLISECS"))
  (PM-EnsureLayer doc "FP_POS_MASK") (PM-EnsureRegApp "FP_POS_MASK")
  (setq p1 (getpoint "\nErste Ecke des Bereichs waehlen: "))
  (if p1 (setq p2 (getcorner p1 "\nGegenueberliegende Ecke waehlen: ")))
  (if (not (and p1 p2)) (princ "\nPOSMASK abgebrochen.")
    (progn
      (setq ss (ssget "_W" p1 p2 '((0 . "INSERT") (66 . 1))))
      (if (null ss) (princ "\nKeine attributierten Bloecke gefunden.")
        (progn
          (initget "Bezeichnung Station")
          (setq filterArt (getkword "\nFiltern nach [Bezeichnung/Station] <Bezeichnung>: "))
          (if (null filterArt) (setq filterArt "Bezeichnung"))
          (if (= filterArt "Station")
            (setq filterTag "STATIONSBEZEICHNUNG" listName "Stationen")
            (setq filterTag "BEZEICHNUNG" listName "Bezeichnungen"))
          (setq cache nil values nil i 0)
          (repeat (sslength ss)
            (setq en (ssname ss i) ds (PM-AnalyseEname en))
            (if ds (progn (setq cache (cons ds cache) v (PM-FilterValue ds filterTag))
              (if (and v (/= (PM-Trim v) "")) (setq values (PM-AddUnique (PM-Trim v) values)))))
            (setq i (1+ i)))
          (if (null values) (princ "\nKeine gueltigen Bohrpunkte gefunden.")
            (progn
              (setq values (acad_strlsort values)) (princ (strcat "\nGefundene " listName ":\n0 - ALLE"))
              (setq i 1) (foreach v values (princ (strcat "\n" (itoa i) " - " v)) (setq i (1+ i)))
              (setq choice (PM-GetInteger (strcat "\nNummer waehlen [0-" (itoa (length values)) "]: ") 0 (length values))
                    target (if (> choice 0) (nth (1- choice) values) nil) candidates nil)
              (foreach ds cache (setq v (PM-FilterValue ds filterTag))
                (if (or (null target) (and v (PM-TextEqual v target))) (setq candidates (cons ds candidates))))
              (setq candidates (reverse candidates))
              (princ "\nTEMP_POS-Texte und vorhandene Masken werden indexiert ...")
              (setq tempIdx (PM-BuildTempTextIndex doc)
                    maskIdx (PM-BuildMaskIndex)
                    textSS (ssadd)
                    made 0 deleted 0 skipped 0 processed 0)
              (foreach ds candidates
                (setq old (assoc (nth 5 ds) maskIdx)
                      deleted (+ deleted (PM-DeleteMaskEntry old))
                      textObj (PM-GetVisibleTextObject ds tempIdx))
                (if textObj
                  (progn
                    (setq bbox (PM-GetBoundingBox textObj)
                          height (PM-GetHeight textObj)
                          pad (* height 0.20))
                    (if (and bbox
                             (PM-CreateWipeout
                               (car bbox) (cadr bbox) pad textObj (nth 5 ds)))
                      (progn
                        (setq made (1+ made)
                              textEn (vlax-vla-object->ename textObj))
                        (if (and textEn (entget textEn))
                          (ssadd textEn textSS)))
                      (setq skipped (1+ skipped))))
                  (setq skipped (1+ skipped)))
                (setq processed (1+ processed))
                (if (= 0 (rem processed 100))
                  (princ
                    (strcat "\nMasken erzeugt: "
                            (itoa processed) " / "
                            (itoa (length candidates))))))

              ;; Alle POS-/TEMP_POS-Texte gemeinsam nach vorne holen.
              ;; Dadurch entfaellt ein DRAWORDER-Befehl je Maske.
              (if (> (sslength textSS) 0)
                (vl-catch-all-apply
                  'vl-cmdf
                  (list "_.DRAWORDER" textSS "" "_Front")))

              (setvar "WIPEOUTFRAME" 0)
              (vla-Regen doc acAllViewports)
              (princ (strcat "\nPOS-Masken erzeugt: " (itoa made)))
              (princ (strcat "\nAlte Masken ersetzt/entfernt: " (itoa deleted)))
              (princ (strcat "\nUebersprungen: " (itoa skipped)))
              (princ (strcat "\nLaufzeit: " (rtos (/ (- (getvar "MILLISECS") start) 1000.0) 2 1) " Sekunden.")))))))))

(defun PM-MainDelete (/ p1 p2 ss i en h n)
  (setq p1 (getpoint "\nErste Ecke des Bereichs waehlen: "))
  (if p1 (setq p2 (getcorner p1 "\nGegenueberliegende Ecke waehlen: ")))
  (if (not (and p1 p2)) (princ "\nPOSMASK abgebrochen.")
    (progn
      (setq ss (ssget "_W" p1 p2 '((0 . "WIPEOUT") (8 . "FP_POS_MASK"))) n 0)
      (if ss (progn (setq i 0) (repeat (sslength ss)
        (setq en (ssname ss i) h (PM-GetMaskHandle en))
        (if h (progn (entdel en) (setq n (1+ n)))) (setq i (1+ i)))))
      (princ (strcat "\nPOS-Masken geloescht: " (itoa n))))))

(defun c:POSMASK (/ *error* oldEcho oldRegenMode doc undoOpen mode)
  (setq oldEcho (getvar "CMDECHO")
        oldRegenMode (getvar "REGENMODE")
        doc (vla-get-ActiveDocument (vlax-get-acad-object))
        undoOpen nil)
  (defun *error* (msg)
    (if undoOpen (vl-catch-all-apply 'vla-EndUndoMark (list doc)))
    (setvar "CMDECHO" oldEcho)
    (setvar "REGENMODE" oldRegenMode)
    (if (and msg (not (member (strcase msg) '("FUNCTION CANCELLED" "QUIT / EXIT ABORT"))))
      (princ (strcat "\nFehler in POSMASK: " msg))) (princ))
  (setvar "CMDECHO" 0)
  (setvar "REGENMODE" 0)
  (princ "\n\n====================================\n          POSMASK V0.4 TEST\n====================================")
  (princ "\n1 = Masken erzeugen / erneuern\n2 = Masken im Bereich loeschen")
  (setq mode (PM-GetInteger "\nAuswahl [1-2]: " 1 2))
  (vla-StartUndoMark doc) (setq undoOpen T)
  (cond ((= mode 1) (PM-MainCreate)) ((= mode 2) (PM-MainDelete)))
  (vla-EndUndoMark doc)
  (setq undoOpen nil)
  (setvar "REGENMODE" oldRegenMode)
  (setvar "CMDECHO" oldEcho)
  (vla-Regen doc acAllViewports)
  (princ))

(princ "\nPOSMASK V0.4 TEST geladen. Befehl: POSMASK")
(princ)
