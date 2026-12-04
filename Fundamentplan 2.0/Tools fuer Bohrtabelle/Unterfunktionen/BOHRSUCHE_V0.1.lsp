; ================================================================
; BOHRSUCHE V0.1 - TESTVERSION / NICHT FREIGEGEBEN
; Fundamentplan 2.0 - eigenstaendiger Befehl
; Sucht ausschliesslich das echte Blockattribut POS.
; Keine Aenderungen an Blockdaten oder Zeichnungsobjekten.
; ================================================================
(vl-load-com)

(defun BS:GetPOS (ins / e d val done)
  (setq e (entnext ins) val nil done nil)
  (while (and e (not done))
    (setq d (entget e))
    (cond
      ((= (cdr (assoc 0 d)) "SEQEND") (setq done T))
      ((and (= (cdr (assoc 0 d)) "ATTRIB")
            (= (strcase (cdr (assoc 2 d))) "POS"))
       (setq val (cdr (assoc 1 d)) done T))
    )
    (if (not done) (setq e (entnext e)))
  )
  val
)

(defun BS:InRect (pt a b / x y)
  (setq x (car pt) y (cadr pt))
  (and (<= (min (car a) (car b)) x (max (car a) (car b)))
       (<= (min (cadr a) (cadr b)) y (max (cadr a) (cadr b))))
)

(defun c:BOHRSUCHE (/ *error* olderr p1 p2 target ss i ent ed pos ip matches
                      sel first pt viewheight doc)
  (setq olderr *error*)
  (defun *error* (msg)
    (setq *error* olderr)
    (if (and msg (not (wcmatch (strcase msg) "*CANCEL*,*QUIT*")))
      (princ (strcat "\nBOHRSUCHE: " msg)))
    (princ)
  )
  (princ "\nBOHRSUCHE V0.1 - POS im Fenster suchen (Testversion)")
  (setq p1 (getpoint "\nErste Ecke des Suchfensters waehlen: "))
  (if p1
    (progn
      (setq p2 (getcorner p1 "\nGegenueberliegende Ecke waehlen: "))
      (if p2
        (progn
          (setq target (getstring T "\nGesuchte Bohrnummer (POS) eingeben: "))
          (setq target (vl-string-trim " \t" target))
          (if (> (strlen target) 0)
            (progn
              ; Kandidaten im Kreuzungsfenster; tatsaechlich zaehlt
              ; ausschliesslich der Einfuegepunkt innerhalb des Fensters.
              (setq ss (ssget "_C" p1 p2 '((0 . "INSERT") (66 . 1))))
              (setq matches nil i 0)
              (if ss
                (while (< i (sslength ss))
                  (setq ent (ssname ss i)
                        ed (entget ent)
                        ip (cdr (assoc 10 ed))
                        pos (BS:GetPOS ent))
                  ; Block-Einfuegepunkt aus WKS in aktuelles BKS umrechnen.
                  (if (and ip pos
                           (BS:InRect (trans ip 0 1) p1 p2)
                           (= (strcase (vl-string-trim " \t" pos))
                              (strcase target)))
                    (setq matches (cons ent matches)))
                  (setq i (1+ i))
                )
              )
              (setq matches (reverse matches))
              (cond
                ((null matches)
                 (princ (strcat "\nKeine Bohrung mit POS '" target
                                "' im Suchfenster gefunden.")))
                (T
                 (setq sel (ssadd))
                 (foreach ent matches (ssadd ent sel))
                 (sssetfirst nil sel)
                 (setq first (car matches)
                       pt (trans (cdr (assoc 10 (entget first))) 0 1))
                 (princ (strcat "\nGefunden: " (itoa (length matches))
                                " Bohrpunkt(e) mit POS '" target "'."))
                 (if (> (length matches) 1)
                   (princ "\nACHTUNG: Mehrfachtreffer. Alle Treffer sind ausgewaehlt; Zoom auf ersten Treffer."))
                 ; Zoom erfolgt nur in der aktuellen Ansicht, keine DWG-Daten aendern.
                 (setq viewheight (getvar "VIEWSIZE"))
                 (command "_.ZOOM" "_C" pt (max 100.0 (* viewheight 0.15)))
                 (sssetfirst nil sel)
                 (princ "\nTreffer markiert. Mit ESC Auswahl aufheben.")
                )
              )
            )
            (princ "\nKeine POS eingegeben. Abbruch.")
          )
        )
        (princ "\nSuchfenster nicht vollstaendig definiert.")
      )
    )
    (princ "\nAbbruch.")
  )
  (setq *error* olderr)
  (princ)
)
(princ "\nBOHRSUCHE V0.1 geladen. Start: BOHRSUCHE")
(princ)
