;=========================================================
; FPVK V1.2
;
; Fundamentplan Verkettung
;
; Befehle:
; FPVKSET
; FPVK
;
; Layer:
; AM_4 = Rechtecke
; AM_7 = Mittellinie
;
; FPVKSET:
; 1 = Universelle Einstellung
; 2 = Grobverkettung
;
; Grobverkettung:
;
; Seite 1 = Links / Oben
; Seite 2 = Rechts / Unten
;
; Profilbreite = 31.3 mm
; Mit Kabelkanal = 65.0 mm
;
; Ausrichtung:
; Horizontal: W1 = Oben, W2 = Unten
; Vertikal:   W1 = Links, W2 = Rechts
;
;=========================================================

(vl-load-com)


;---------------------------------------------------------
; Standardwerte
;---------------------------------------------------------

(if (not *FPVK_DIR*)
  (setq *FPVK_DIR* "H")
)

(if (not *FPVK_W1*)
  (setq *FPVK_W1* 20.0)
)

(if (not *FPVK_W2*)
  (setq *FPVK_W2* 20.0)
)


;---------------------------------------------------------
; Feste Werte Grobverkettung
;---------------------------------------------------------

(setq *FPVK_GROB_PROFIL* 31.3)
(setq *FPVK_GROB_KABELKANAL* 65.0)


;---------------------------------------------------------
; Layer anlegen
;---------------------------------------------------------

(defun FPVK-MakeLayer (layname color)

  (if
    (not (tblsearch "LAYER" layname))

    (entmake
      (list
        '(0 . "LAYER")
        '(100 . "AcDbSymbolTableRecord")
        '(100 . "AcDbLayerTableRecord")
        (cons 2 layname)
        (cons 62 color)
        (cons 70 0)
      )
    )
  )
)


;---------------------------------------------------------
; Rechteck zeichnen
;---------------------------------------------------------

(defun FPVK_DrawRect
  (p1 p2 / x1 y1 x2 y2)

  (setq x1 (min (car p1) (car p2)))
  (setq y1 (min (cadr p1) (cadr p2)))

  (setq x2 (max (car p1) (car p2)))
  (setq y2 (max (cadr p1) (cadr p2)))

  (entmakex
    (list
      '(0 . "LWPOLYLINE")
      '(100 . "AcDbEntity")
      '(8 . "AM_4")
      '(100 . "AcDbPolyline")
      '(90 . 4)
      '(70 . 1)

      (cons 10 (list x1 y1))
      (cons 10 (list x2 y1))
      (cons 10 (list x2 y2))
      (cons 10 (list x1 y2))
    )
  )
)


;---------------------------------------------------------
; Mittellinie zeichnen
;---------------------------------------------------------

(defun FPVK_DrawCenterLine (p1 p2)

  (entmakex
    (list
      '(0 . "LINE")
      '(100 . "AcDbEntity")
      '(8 . "AM_7")
      '(100 . "AcDbLine")
      (cons 10 p1)
      (cons 11 p2)
    )
  )
)


;---------------------------------------------------------
; Verkettung erzeugen
;---------------------------------------------------------

(defun FPVK_Create
  (
    p1 p2
    /
    xmin xmax ymin ymax
    il ir ib it
    mid pA pB
  )

  (setq xmin (min (car p1) (car p2)))
  (setq xmax (max (car p1) (car p2)))

  (setq ymin (min (cadr p1) (cadr p2)))
  (setq ymax (max (cadr p1) (cadr p2)))

  ; Aussenrechteck
  (FPVK_DrawRect
    (list xmin ymin)
    (list xmax ymax)
  )

  ;-------------------------------------------------------
  ; Horizontal
  ;
  ; W1 = Oben
  ; W2 = Unten
  ;-------------------------------------------------------

  (if (= *FPVK_DIR* "H")

    (progn

      (setq il xmin)
      (setq ir xmax)

      (setq ib (+ ymin *FPVK_W2*))
      (setq it (- ymax *FPVK_W1*))

      (if (>= ib it)

        (prompt "\nFEHLER: Bandbreiten zu gross.")

        (progn

          (FPVK_DrawRect
            (list il ib)
            (list ir it)
          )

          (setq mid (/ (+ ib it) 2.0))

          (setq pA (list il mid))
          (setq pB (list ir mid))

          (FPVK_DrawCenterLine pA pB)
        )
      )
    )

    ;-----------------------------------------------------
    ; Vertikal
    ;
    ; W1 = Links
    ; W2 = Rechts
    ;-----------------------------------------------------

    (progn

      (setq il (+ xmin *FPVK_W1*))
      (setq ir (- xmax *FPVK_W2*))

      (setq ib ymin)
      (setq it ymax)

      (if (>= il ir)

        (prompt "\nFEHLER: Bandbreiten zu gross.")

        (progn

          (FPVK_DrawRect
            (list il ib)
            (list ir it)
          )

          (setq mid (/ (+ il ir) 2.0))

          (setq pA (list mid ib))
          (setq pB (list mid it))

          (FPVK_DrawCenterLine pA pB)
        )
      )
    )
  )
)


;=========================================================
; HILFSFUNKTIONEN
;=========================================================


;---------------------------------------------------------
; Robuste Zahlenauswahl
;---------------------------------------------------------

(defun FPVK-GetNumber
  (meldung minWert maxWert / eingabe)

  (setq eingabe nil)

  (while
    (not
      (and
        (numberp eingabe)
        (>= eingabe minWert)
        (<= eingabe maxWert)
      )
    )

    (setq eingabe
      (getint meldung)
    )

    (if
      (not
        (and
          (numberp eingabe)
          (>= eingabe minWert)
          (<= eingabe maxWert)
        )
      )

      (prompt
        (strcat
          "\nUngueltige Eingabe. Bitte "
          (itoa minWert)
          " bis "
          (itoa maxWert)
          " eingeben."
        )
      )
    )
  )

  eingabe
)


;---------------------------------------------------------
; Einstellungen anzeigen
;---------------------------------------------------------

(defun FPVK-PrintSettings ()

  (prompt
    (strcat
      "\nGespeichert: DIR="
      *FPVK_DIR*
      " W1="
      (rtos *FPVK_W1* 2 1)
      " W2="
      (rtos *FPVK_W2* 2 1)
    )
  )

  (if (= *FPVK_DIR* "H")

    (prompt
      (strcat
        "\nHorizontal:"
        "\nSeite 1 (Oben): "
        (rtos *FPVK_W1* 2 1)
        " mm"
        "\nSeite 2 (Unten): "
        (rtos *FPVK_W2* 2 1)
        " mm"
      )
    )

    (prompt
      (strcat
        "\nVertikal:"
        "\nSeite 1 (Links): "
        (rtos *FPVK_W1* 2 1)
        " mm"
        "\nSeite 2 (Rechts): "
        (rtos *FPVK_W2* 2 1)
        " mm"
      )
    )
  )
)


;=========================================================
; UNIVERSELLE EINSTELLUNG
;=========================================================

(defun FPVKSET-Universal
  (/ ausrichtung val)

  (prompt "\n")
  (prompt "\n----------------------------------------")
  (prompt "\nFPVKSET - Universelle Einstellung")
  (prompt "\n----------------------------------------")

  (prompt "\n1 = Horizontal")
  (prompt "\n2 = Vertikal")

  (setq ausrichtung
    (FPVK-GetNumber
      "\nAusrichtung auswaehlen: "
      1
      2
    )
  )

  (if (= ausrichtung 1)

    (setq *FPVK_DIR* "H")

    (setq *FPVK_DIR* "V")
  )

  ;-------------------------------------------------------
  ; Horizontal
  ;-------------------------------------------------------

  (if (= *FPVK_DIR* "H")

    (progn

      (setq val
        (getreal
          (strcat
            "\nBreite oben <"
            (rtos *FPVK_W1* 2 1)
            ">: "
          )
        )
      )

      (if val
        (setq *FPVK_W1* val)
      )

      (setq val
        (getreal
          (strcat
            "\nBreite unten <"
            (rtos *FPVK_W2* 2 1)
            ">: "
          )
        )
      )

      (if val
        (setq *FPVK_W2* val)
      )
    )

    ;-----------------------------------------------------
    ; Vertikal
    ;-----------------------------------------------------

    (progn

      (setq val
        (getreal
          (strcat
            "\nBreite links <"
            (rtos *FPVK_W1* 2 1)
            ">: "
          )
        )
      )

      (if val
        (setq *FPVK_W1* val)
      )

      (setq val
        (getreal
          (strcat
            "\nBreite rechts <"
            (rtos *FPVK_W2* 2 1)
            ">: "
          )
        )
      )

      (if val
        (setq *FPVK_W2* val)
      )
    )
  )

  (FPVK-PrintSettings)

  (princ)
)


;=========================================================
; GROBVERKETTUNG
;=========================================================

(defun FPVKSET-Grobverkettung
  (
    /
    kabelkanal
    ausrichtung
    wert1
    wert2
    beschreibung
  )

  (prompt "\n")
  (prompt "\n----------------------------------------")
  (prompt "\nFPVKSET V1.2 - GROBVERKETTUNG")
  (prompt "\n----------------------------------------")

  (prompt "\nProfilbreite: 31.3 mm")
  (prompt "\nMit Kabelkanal: 65.0 mm")

  ;-------------------------------------------------------
  ; Zuerst Kabelkanalposition
  ;-------------------------------------------------------

  (prompt "\n")
  (prompt "\nKabelkanal vorhanden?")
  (prompt "\n1 = Nein")
  (prompt "\n2 = Seite 1 (Links / Oben)")
  (prompt "\n3 = Seite 2 (Rechts / Unten)")
  (prompt "\n4 = Beidseitig")

  (setq kabelkanal
    (FPVK-GetNumber
      "\nAuswahl: "
      1
      4
    )
  )

  ;-------------------------------------------------------
  ; Feste Werte bestimmen
  ;-------------------------------------------------------

  (cond

    ; Kein Kabelkanal
    ((= kabelkanal 1)

      (setq wert1 *FPVK_GROB_PROFIL*)
      (setq wert2 *FPVK_GROB_PROFIL*)

      (setq beschreibung
        "Kein Kabelkanal"
      )
    )

    ; Kabelkanal Seite 1
    ((= kabelkanal 2)

      (setq wert1 *FPVK_GROB_KABELKANAL*)
      (setq wert2 *FPVK_GROB_PROFIL*)

      (setq beschreibung
        "Kabelkanal Seite 1"
      )
    )

    ; Kabelkanal Seite 2
    ((= kabelkanal 3)

      (setq wert1 *FPVK_GROB_PROFIL*)
      (setq wert2 *FPVK_GROB_KABELKANAL*)

      (setq beschreibung
        "Kabelkanal Seite 2"
      )
    )

    ; Kabelkanal beidseitig
    ((= kabelkanal 4)

      (setq wert1 *FPVK_GROB_KABELKANAL*)
      (setq wert2 *FPVK_GROB_KABELKANAL*)

      (setq beschreibung
        "Kabelkanal beidseitig"
      )
    )
  )

  ;-------------------------------------------------------
  ; Danach Ausrichtung
  ;-------------------------------------------------------

  (prompt "\n")
  (prompt "\nAusrichtung der Verkettung:")
  (prompt "\n1 = Horizontal")
  (prompt "\n2 = Vertikal")

  (setq ausrichtung
    (FPVK-GetNumber
      "\nAuswahl: "
      1
      2
    )
  )

  ;-------------------------------------------------------
  ; Werte uebernehmen
  ;-------------------------------------------------------

  (if (= ausrichtung 1)

    (setq *FPVK_DIR* "H")

    (setq *FPVK_DIR* "V")
  )

  (setq *FPVK_W1* wert1)
  (setq *FPVK_W2* wert2)

  (prompt
    (strcat
      "\nGrobverkettung eingestellt: "
      beschreibung
    )
  )

  (FPVK-PrintSettings)

  (princ)
)


;=========================================================
; FPVKSET
;=========================================================

(defun c:FPVKSET
  (/ auswahl)

  (prompt "\n")
  (prompt "\n----------------------------------------")
  (prompt "\nFPVKSET V1.2")
  (prompt "\n----------------------------------------")

  (prompt "\n1 = Universelle Einstellung")
  (prompt "\n2 = Grobverkettung")

  (setq auswahl
    (FPVK-GetNumber
      "\nAuswahl: "
      1
      2
    )
  )

  (cond

    ((= auswahl 1)
      (FPVKSET-Universal)
    )

    ((= auswahl 2)
      (FPVKSET-Grobverkettung)
    )
  )

  (princ)
)


;=========================================================
; FPVK
;=========================================================

(defun c:FPVK
  (/ p1 p2)

  (FPVK-MakeLayer "AM_4" 3)
  (FPVK-MakeLayer "AM_7" 4)

  (prompt "\n")
  (prompt "\n----------------------------------------")
  (prompt "\nFPVK V1.2")
  (prompt "\n----------------------------------------")

  (FPVK-PrintSettings)

  (while
    (setq p1
      (getpoint
        "\n1. Ecke waehlen <ESC=Ende>: "
      )
    )

    (progn

      (setq p2
        (getcorner
          p1
          "\nGegenecke waehlen: "
        )
      )

      (if p2
        (FPVK_Create p1 p2)
      )

      T
    )
  )

  (princ)
)


;=========================================================
; Ladehinweis
;=========================================================

(prompt "\nFPVK V1.2 geladen.")
(prompt "\nBefehle: FPVKSET, FPVK")
(princ)