(vl-load-com)

;; ============================================================
;; FPKONTUR V1.1 - STABIL / FREIGEGEBEN
;;
;; Aenderung gegenueber V1.0:
;; - Nur wirklich identische Linien werden global abgewiesen.
;; - Verschiedene Linien auf derselben Achse sind erlaubt, wenn
;;   andere Konturseiten dazwischenliegen.
;; - Eine neue Linie wird abgewiesen, wenn sie zur unmittelbar
;;   vorherigen Konturseite kollinear ist.
;; - Bei ENTER wird letzte Seite gegen erste Seite geprueft.
;;   Sind beide kollinear, wird nur die letzte Auswahl entfernt
;;   und die Auswahl fortgesetzt.
;; - Keine temporaeren Hilfsgeraden erforderlich.
;; - Direkte und verschachtelte LINE-Objekte bleiben erlaubt.
;; - Ergebnis: geschlossene LWPOLYLINE auf AM_4, BYLAYER.
;; ============================================================

(defun fpk11-make-layer (/ doc layers result)
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object))
        layers (vla-get-Layers doc)
        result (vl-catch-all-apply 'vla-Item (list layers "AM_4")))
  (if (vl-catch-all-error-p result)
    (vla-Add layers "AM_4")
    result))

(defun fpk11-vsub (a b) (mapcar '- a b))
(defun fpk11-cross2d (a b)
  (- (* (car a) (cadr b)) (* (cadr a) (car b))))
(defun fpk11-len2d (v)
  (sqrt (+ (* (car v) (car v)) (* (cadr v) (cadr v)))))
(defun fpk11-point-equal-p (a b tol)
  (and a b (<= (distance a b) tol)))

(defun fpk11-valid-matrix-p (m)
  (and m (listp m) (= (length m) 4)
       (listp (car m)) (= (length (car m)) 4)))

(defun fpk11-transform-point (p m / x y z)
  (setq x (car p) y (cadr p) z (if (caddr p) (caddr p) 0.0))
  (if (fpk11-valid-matrix-p m)
    (list
      (+ (* (nth 0 (nth 0 m)) x) (* (nth 1 (nth 0 m)) y)
         (* (nth 2 (nth 0 m)) z) (nth 3 (nth 0 m)))
      (+ (* (nth 0 (nth 1 m)) x) (* (nth 1 (nth 1 m)) y)
         (* (nth 2 (nth 1 m)) z) (nth 3 (nth 1 m)))
      (+ (* (nth 0 (nth 2 m)) x) (* (nth 1 (nth 2 m)) y)
         (* (nth 2 (nth 2 m)) z) (nth 3 (nth 2 m))))
    (list x y z)))

(defun fpk11-get-line-points (sel / ent data matrix)
  (setq ent (car sel) data (entget ent))
  (if (and data (= (cdr (assoc 0 data)) "LINE"))
    (progn
      (setq matrix (caddr sel))
      (list
        (fpk11-transform-point (cdr (assoc 10 data)) matrix)
        (fpk11-transform-point (cdr (assoc 11 data)) matrix)))
    nil))

(defun fpk11-same-line-p (a b tol / a1 a2 b1 b2)
  (setq a1 (car a) a2 (cadr a) b1 (car b) b2 (cadr b))
  (or
    (and (fpk11-point-equal-p a1 b1 tol)
         (fpk11-point-equal-p a2 b2 tol))
    (and (fpk11-point-equal-p a1 b2 tol)
         (fpk11-point-equal-p a2 b1 tol))))

(defun fpk11-duplicate-p (line lines / found item)
  (setq found nil)
  (foreach item lines
    (if (fpk11-same-line-p line item 1e-6) (setq found T)))
  found)

(defun fpk11-collinear-p (a b tol / p1 p2 q1 q2 u v w lu lv)
  (setq p1 (car a) p2 (cadr a) q1 (car b) q2 (cadr b)
        u (fpk11-vsub p2 p1) v (fpk11-vsub q2 q1)
        w (fpk11-vsub q1 p1) lu (fpk11-len2d u) lv (fpk11-len2d v))
  (and (> lu 1e-8) (> lv 1e-8)
       (<= (/ (abs (fpk11-cross2d u v)) (* lu lv)) 1e-8)
       (<= (/ (abs (fpk11-cross2d u w)) lu) tol)))

;; Schnittpunkt der unendlich verlaengerten Linien.
(defun fpk11-intersection (a b / p r q s rxs qp tval)
  (setq p (car a) r (fpk11-vsub (cadr a) (car a))
        q (car b) s (fpk11-vsub (cadr b) (car b))
        rxs (fpk11-cross2d r s)
        qp (fpk11-vsub q p))
  (if (> (abs rxs) 1e-12)
    (progn
      (setq tval (/ (fpk11-cross2d qp s) rxs))
      (list (+ (car p) (* tval (car r)))
            (+ (cadr p) (* tval (cadr r)))
            (if (caddr p) (caddr p) 0.0)))
    nil))

(defun fpk11-highlight (line)
  (grdraw (trans (car line) 0 1) (trans (cadr line) 0 1) 3 1))
(defun fpk11-redraw (lines / item)
  (redraw)
  (foreach item lines (fpk11-highlight item)))

(defun fpk11-drop-last (lst)
  (if (> (length lst) 1) (reverse (cdr (reverse lst))) nil))

(defun fpk11-signed-area (pts / total i a b n)
  (setq total 0.0 i 0 n (length pts))
  (while (< i n)
    (setq a (nth i pts) b (nth (rem (1+ i) n) pts))
    (setq total (+ total (- (* (car a) (cadr b)) (* (car b) (cadr a)))))
    (setq i (1+ i)))
  (/ total 2.0))

(defun fpk11-clockwise (pts)
  (if (> (fpk11-signed-area pts) 0.0) (reverse pts) pts))

(defun fpk11-make-polyline (pts / ent obj)
  (setq ent
    (entmakex
      (append
        (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") '(8 . "AM_4")
              '(62 . 256) '(100 . "AcDbPolyline")
              (cons 90 (length pts)) '(70 . 1))
        (mapcar '(lambda (p) (cons 10 (list (car p) (cadr p)))) pts))))
  (if ent
    (progn
      (setq obj (vlax-ename->vla-object ent))
      (vla-put-Layer obj "AM_4")
      (vla-put-Color obj 256)
      (vla-Update obj)))
  ent)

(defun fpk11-select (number / sel errno ent data)
  (setvar "ERRNO" 0)
  (setq sel
    (nentselp
      (strcat "\nKonturseite " (itoa number)
              " im Uhrzeigersinn waehlen <ENTER = Fertig>: ")))
  (setq errno (getvar "ERRNO"))
  (cond
    ((null sel) (if (= errno 52) (list "FERTIG") (list "FEHLKLICK")))
    (T
      (setq ent (car sel) data (if ent (entget ent) nil))
      (if (and data (= (cdr (assoc 0 data)) "LINE"))
        (list "LINE" sel)
        (list "UNGUELTIG")))))

(defun c:FPKONTUR
       (/ *error* oldError doc undoStarted lines number done result status sel line
          calculate pts i ip poly)
  (vl-load-com)
  (fpk11-make-layer)
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object))
        undoStarted nil lines nil number 1 done nil calculate nil
        oldError *error*)

  (defun *error* (msg)
    (redraw)
    (if undoStarted
      (vl-catch-all-apply 'vla-EndUndoMark (list doc)))
    (setq *error* oldError)
    (if (and msg (not (member (strcase msg)
                              '("FUNCTION CANCELLED" "QUIT / EXIT ABORT"))))
      (prompt (strcat "\nFehler in FPKONTUR: " msg)))
    (princ))

  (prompt "\n\n====================================")
  (prompt "\n          FPKONTUR V1.1")
  (prompt "\n====================================")
  (prompt "\nKonturseiten fortlaufend im Uhrzeigersinn waehlen.")
  (prompt "\nVerschiedene Linien auf derselben Achse sind erlaubt,")
  (prompt "\nsofern andere Konturseiten dazwischenliegen.")

  (while (not done)
    (fpk11-redraw lines)
    (setq result (fpk11-select number) status (car result))
    (cond
      ((= status "FERTIG")
        (cond
          ((< (length lines) 3)
            (prompt "\nZu wenig Konturseiten gewaehlt.") (setq done T))
          ((fpk11-collinear-p (last lines) (car lines) 1e-6)
            (setq lines (fpk11-drop-last lines)
                  number (max 1 (1- number)))
            (fpk11-redraw lines)
            (prompt "\nDie letzte Konturseite liegt auf derselben Achse wie die erste.")
            (prompt "\nDie vermutlich versehentliche letzte Auswahl wurde entfernt.")
            (prompt "\nBitte richtige letzte Konturseite waehlen oder erneut ENTER druecken."))
          (T (setq done T calculate T))))

      ((= status "FEHLKLICK")
        (prompt "\nKeine Konturseite getroffen. Auswahl bleibt erhalten."))

      ((= status "UNGUELTIG")
        (prompt "\nUngueltiger Klick: Nur LINE-Objekte sind zulaessig."))

      ((= status "LINE")
        (setq sel (cadr result) line (fpk11-get-line-points sel))
        (cond
          ((null line)
            (prompt "\nLinienpunkte konnten nicht ermittelt werden."))
          ((<= (distance (car line) (cadr line)) 1e-8)
            (prompt "\nDie Linie besitzt keine gueltige Laenge."))
          ((fpk11-duplicate-p line lines)
            (prompt "\nDiese Konturseite wurde bereits gewaehlt."))
          ((and lines (fpk11-collinear-p (last lines) line 1e-6))
            (prompt "\nDiese Linie liegt auf derselben Achse wie die vorherige Konturseite.")
            (prompt "\nBenachbarte kollineare Seiten besitzen keinen eindeutigen Eckpunkt.")
            (prompt "\nAuswahl wird ignoriert."))
          (T
            (setq lines (append lines (list line)))
            (fpk11-highlight line)
            (prompt (strcat "\nKonturseite " (itoa number) " uebernommen."))
            (setq number (1+ number)))))))

  (if calculate
    (progn
      (vla-StartUndoMark doc)
      (setq undoStarted T pts nil i 0)
      (while (< i (length lines))
        (setq ip
          (fpk11-intersection
            (nth i lines)
            (nth (rem (1+ i) (length lines)) lines)))
        (if ip
          (setq pts (append pts (list ip)))
          (prompt
            (strcat "\nKein eindeutiger Schnittpunkt zwischen Seite "
                    (itoa (1+ i)) " und Seite "
                    (itoa (1+ (rem (1+ i) (length lines)))) ".")))
        (setq i (1+ i)))

      (if (= (length pts) (length lines))
        (progn
          (setq pts (fpk11-clockwise pts)
                poly (fpk11-make-polyline pts))
          (if poly
            (progn
              (prompt "\nKontur erfolgreich erzeugt.")
              (prompt "\nLayer: AM_4 / Farbe: BYLAYER / Richtung: Uhrzeigersinn"))
            (prompt "\nKontur konnte nicht erzeugt werden.")))
        (prompt "\nKeine vollstaendige gueltige Kontur ermittelbar."))

      (vla-EndUndoMark doc)
      (setq undoStarted nil)
      (vla-Regen doc acAllViewports)))

  (redraw)
  (setq *error* oldError)
  (prompt "\nFPKONTUR abgeschlossen.")
  (princ))

(princ "\nBefehl geladen: FPKONTUR V1.1")
(princ)
