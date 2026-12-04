;;; STLCHECK V1.1 TEST - eigenstaendige Prueffunktion
;;; Prueft direkte Blockreferenzen im Auswahlfenster (keine FP-GM-Rekursion).
;;; Aendert keine Zeichnungsobjekte. JUSTEXPORT bleibt unveraendert.
(vl-load-com)

(defun STC:digits (s / i ok c)
  (setq i 1 ok (> (strlen s) 0))
  (while (and ok (<= i (strlen s)))
    (setq c (ascii (substr s i 1)))
    (if (or (< c 48) (> c 57)) (setq ok nil))
    (setq i (1+ i)))
  ok)

(defun STC:trim (s) (vl-string-trim " \t\r\n" s))

(defun STC:split (s / p out)
  (setq out nil)
  (while (setq p (vl-string-search ";" s))
    (setq out (cons (substr s 1 p) out)
          s (substr s (+ p 2))))
  (reverse (cons s out)))

(defun STC:count-char (s ch / i n)
  (setq i 1 n 0)
  (while (<= i (strlen s))
    (if (= (substr s i 1) ch) (setq n (1+ n)))
    (setq i (1+ i)))
  n)

(defun STC:validate (s / parts item i pos qty errors lastpart)
  (setq errors nil parts (STC:split s) i 0)
  (if (vl-string-search ":" s)
    (setq errors (cons "Doppelpunkt ':' gefunden: als Trenner nur ';' verwenden." errors)))
  (if (vl-string-search "," s)
    (setq errors (cons "Komma ',' gefunden: als Trenner nur ';' verwenden." errors)))
  (setq lastpart (1- (length parts)))
  (foreach item parts
    (setq item (STC:trim item))
    (cond
      ((= item "")
       (if (/= i lastpart)
         (setq errors (cons "Leerer Eintrag / doppeltes Semikolon." errors))))
      ((/= (STC:count-char item "=") 1)
       (setq errors (cons (strcat "Ungueltiger Eintrag: [" item "] - erwartet POS=MENGE.") errors)))
      (T
       (setq pos (STC:trim (substr item 1 (vl-string-search "=" item)))
             qty (STC:trim (substr item (+ 2 (vl-string-search "=" item)))))
       (cond
         ((not (STC:digits pos))
          (setq errors (cons (strcat "Ungueltige POS: [" item "]") errors)))
         ((not (STC:digits qty))
          (setq errors (cons (strcat "Ungueltige Menge oder fehlendes Semikolon: [" item "]") errors)))
         ((<= (atoi qty) 0)
          (setq errors (cons (strcat "Menge muss groesser 0 sein: [" item "]") errors))))))
    (setq i (1+ i)))
  (reverse errors))

(defun STC:attr (obj tag / value att)
  (setq value nil)
  (if (= :vlax-true (vla-get-HasAttributes obj))
    (foreach att (vlax-invoke obj 'GetAttributes)
      (if (= (strcase (vla-get-TagString att)) tag)
        (setq value (vla-get-TextString att)))))
  value)

(defun c:STLCHECK (/ p1 p2 ss i en obj st typ errors err checked bad empty)
  (prompt "\nSTLCHECK V1.1 TEST - Stuecklistenformat pruefen")
  (setq p1 (getpoint "\nErste Ecke: "))
  (if p1
    (progn
      (setq p2 (getcorner p1 "\nGegenecke: "))
      (if p2
        (progn
          (setq ss (ssget "_C" p1 p2 '((0 . "INSERT")))
                checked 0 bad 0 empty 0 i 0)
          (if ss
            (progn
              (while (< i (sslength ss))
                (setq en (ssname ss i)
                      obj (vlax-ename->vla-object en))
                (if (= :vlax-true (vla-get-HasAttributes obj))
                  (progn
                    (setq st (STC:attr obj "STUECKLISTE"))
                    (if st
                      (progn
                        (setq checked (1+ checked)
                              typ (STC:attr obj "TYP"))
                        (if (or (null typ) (= (STC:trim typ) ""))
                          (setq typ "(TYP nicht vorhanden)"))
                        (if (= (STC:trim st) "")
                          (progn
                            (setq empty (1+ empty) bad (1+ bad))
                            (prompt (strcat "\nFEHLER | TYP: " typ " | Handle: " (vla-get-Handle obj) " | STUECKLISTE leer.")))
                          (progn
                            (setq errors (STC:validate st))
                            (if errors
                              (progn
                                (setq bad (1+ bad))
                                (prompt (strcat "\nFEHLER | TYP: " typ " | Handle: " (vla-get-Handle obj)))
                                (prompt (strcat "\n  STUECKLISTE: " st))
                                (foreach err errors (prompt (strcat "\n  - " err)))))))))))
                (setq i (1+ i)))
              (prompt (strcat "\nSTLCHECK abgeschlossen | Geprueft: " (itoa checked)
                              " | Fehlerhafte Bloecke: " (itoa bad)
                              " | Davon leer: " (itoa empty)))
              (if (= bad 0) (prompt "\nKeine Formatfehler gefunden.")))
            (prompt "\nKeine Blockreferenzen im Auswahlbereich.")))
        (prompt "\nAuswahl abgebrochen.")))
    (prompt "\nAuswahl abgebrochen."))
  (princ))

(prompt "\nSTLCHECK V1.1 TEST geladen. Befehl: STLCHECK")
(princ)
