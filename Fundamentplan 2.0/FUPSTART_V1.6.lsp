; FUPSTART V1.6 TEST - AutoCAD Mechanical 2025
; APPLOAD loads all approved modules; FUPSTART reloads them.
; Versions can be edited in the manifest below.
(vl-load-com)
(setq *fupstart-files* '(
"Tools fuer Bohrtabelle/Unterfunktionen/BEZFILTERALL_V1.1.lsp"
"Tools fuer Bohrtabelle/Unterfunktionen/BOHRSUCHE_V0.1.lsp"
"Tools fuer Bohrtabelle/Unterfunktionen/BOHREXPORT_V1.11.lsp"
"Tools fuer Bohrtabelle/Unterfunktionen/BOHRNUMADD_V1.9.lsp"
"Tools fuer Bohrtabelle/Unterfunktionen/BOHRNUMDEL_V1.1.lsp"
"Tools fuer Bohrtabelle/Unterfunktionen/BOHRPOSITION_V1.0.LSP"
"Tools fuer Bohrtabelle/Unterfunktionen/BOHRTABELLENINSERT_V1.1.lsp"
"Tools fuer Bohrtabelle/Unterfunktionen/POSGROESSE_V1.1.lsp"
"Tools fuer Bohrtabelle/Unterfunktionen/POSMASK_V0.4.lsp"
"Tools fuer Bohrtabelle/Unterfunktionen/STATIONSYNC_V1.1.lsp"
"Tools fuer Bohrtabelle/BOHRTABELLE_V1.3.lsp"
"Tools zur Stuecklistenerstellung/Unterfunktionen/JUSTCLEAN_V1.0.LSP"
"Tools zur Stuecklistenerstellung/Unterfunktionen/JUSTEXPORT_V1.18.lsp"
"Tools zur Stuecklistenerstellung/Unterfunktionen/JUSTGROESSE_V1.2.lsp"
"Tools zur Stuecklistenerstellung/Unterfunktionen/JUSTHIDE_V1.0.LSP"
"Tools zur Stuecklistenerstellung/Unterfunktionen/JUSTNUMM_V1.1.LSP"
"Tools zur Stuecklistenerstellung/Unterfunktionen/JUSTPOSITION_V1.0.LSP"
"Tools zur Stuecklistenerstellung/Unterfunktionen/JUSTSET_V1.0.LSP"
"Tools zur Stuecklistenerstellung/Unterfunktionen/JUSTSHOW_V1.5.lsp"
"Tools zur Stuecklistenerstellung/Unterfunktionen/JUSTSYNC_V1.1.LSP"
"Tools zur Stuecklistenerstellung/FPSTUECKLISTE_V1.0.lsp"
"Tools zur Vorlagenerstellung/Unterfunktionen/ATTRKOPIE_V1.0.LSP"
"Tools zur Vorlagenerstellung/Unterfunktionen/ATTSYNCMULTI_V1.0.lsp"
"Tools zur Vorlagenerstellung/Unterfunktionen/BEZCHECK_V1.0.LSP"
"Tools zur Vorlagenerstellung/Unterfunktionen/JEATTSYNC_V1.1.lsp"
"Tools zur Vorlagenerstellung/Unterfunktionen/JESTLSYNC_V1.0.LSP"
"Tools zur Vorlagenerstellung/Unterfunktionen/JETYPSYNC_V1.0.lsp"
"Tools zur Vorlagenerstellung/Unterfunktionen/STLCHECK_V1.1.lsp"
"Tools zur Vorlagenerstellung/FPVORLAGE_V1.1.lsp"
"Tools zur Zeichnungserstellung/Unterfunktionen/FPLAYOUT_V1.0.lsp"
"Tools zur Zeichnungserstellung/Unterfunktionen/FPLAYOUTCOPY_V1.0.LSP"
"Tools zur Zeichnungserstellung/Unterfunktionen/PDFEXPORT_V1.0.lsp"
"Tools zur Zeichnungserstellung/FPZEICHNUNG_V1.0.LSP"
"Tools zur Aufbereitung/Unterfunktionen/FPDETECT_V1.0.LSP"
"Tools zur Aufbereitung/Unterfunktionen/FPKONTUR_V1.1.lsp"
"Tools zur Aufbereitung/Unterfunktionen/FPVK_V1.2.lsp"
"Tools zur Aufbereitung/Unterfunktionen/FPFLAT_V0.13.lsp"
"Tools zur Aufbereitung/FPAUFBEREITEN_V1.2.lsp"
"Tool fuer alten Fundamentplan/Unterfunktionen/JUSTALTSYNC_V0.9.1.lsp"
"Tool fuer alten Fundamentplan/Unterfunktionen/JUSTNUMALT_V0.6.lsp"
"Tool fuer alten Fundamentplan/Unterfunktionen/LGBLOCK_V1.3.LSP"
"Tool fuer alten Fundamentplan/Unterfunktionen/LGFILTER_V1.1.lsp"
"Tool fuer alten Fundamentplan/Unterfunktionen/POSITIONSNUMMERDEL_V0.1.lsp"
"Tool fuer alten Fundamentplan/Unterfunktionen/FPBLOCKRENAME_V0.1.lsp"
"Tool fuer alten Fundamentplan/FPALT_V0.6.lsp"
))
; All 44 listed modules are loaded; individual module approval is separate.
(defun fupstart:root (/ p selected)
  ; Trust an existing saved directory; individual files are checked below.
  ; This avoids the false-negative check observed in V1.1/V1.2.
  (setq p (getenv "FUPSTART_ROOT"))
  (if (and (= (type p) 'STR) (> (strlen p) 0) (vl-file-directory-p p))
    p
    (progn
      (princ "\n[FUPSTART] Bitte Master-LISP im Fundamentplan-2.0-Hauptordner waehlen.")
      (setq selected (getfiled "FUPSTART Master waehlen" "" "lsp" 0))
      (if selected
        (progn
          (setq p (vl-filename-directory selected))
          (if (vl-file-directory-p p)
            (progn (setenv "FUPSTART_ROOT" p) p)
            nil))
        nil))))
(defun c:FUPSTART (/ root started ok bad file full result)
 (setq root (fupstart:root))
 (if root
  (progn
   (setq started (getvar "DATE") ok 0 bad 0)
   (princ (strcat "\n[FUPSTART V1.6 TEST] Basis: " root))
   (foreach file *fupstart-files*
    (setq full (strcat (vl-string-right-trim "\\/" root) "/" file))
    (cond
     ((not (findfile full)) (setq bad (1+ bad)) (princ (strcat "\n[FEHLT] " file)))
     (T (setq result (vl-catch-all-apply 'load (list full)))
      (if (vl-catch-all-error-p result)
       (progn (setq bad (1+ bad)) (princ (strcat "\n[FEHLER] " file ": " (vl-catch-all-error-message result))))
       (progn (setq ok (1+ ok)) (princ (strcat "\n[OK] " file))))))
   (princ (strcat "\n[FUPSTART] Geladen: " (itoa ok) " | Fehler/Fehlend: " (itoa bad)
                  " | Dauer: " (rtos (* 86400.0 (- (getvar "DATE") started)) 2 2) " s"))))
  (princ "\n[FUPSTART] Abgebrochen: kein gueltiger Basisordner."))
 (princ))
(defun c:FUPPFADNEU () (setenv "FUPSTART_ROOT" "") (princ "\n[FUPSTART] Pfad zurueckgesetzt.") (princ))
(c:FUPSTART)
(princ)
