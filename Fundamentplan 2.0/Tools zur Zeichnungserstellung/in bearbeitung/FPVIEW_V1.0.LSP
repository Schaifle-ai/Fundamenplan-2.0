(vl-load-com)

;; ============================================================
;; FPVIEW HORIZONTAL
;; AutoCAD Mechanical 2025
;;
;; Befehle:
;;
;; FPVIEWSET
;;   Speichert die nutzbare Papierfläche.
;;
;; FPVIEW
;;   Berechnet horizontale Detailbereiche und startet die
;;   kontrollierte Mechanical-Erzeugung.
;;
;; FPVIEWNEXT
;;   Nach jeder mit ENTER bestätigten Ansicht ausführen.
;;
;; FPVIEWABBRUCH
;;   Bricht den Ablauf kontrolliert ab.
;;
;; Voraussetzungen:
;;
;; - Layout1 ist die manuelle Übersichtsseite.
;; - Detailseiten beginnen mit Layout2.
;; - Master-Skalierbereich ist 1:20.
;; - Master besitzt bereits einen Viewport auf Layout1.
;; - Master liegt im Modell außerhalb der Anlage.
;; - Vor FPVIEW existieren 0 unzugeordnete Skalierbereiche.
;;
;; Ablauf pro Detailseite:
;;
;; 0 unzugeordnet
;; -> eine Skalierbereichskopie erzeugen
;; -> 1 unzugeordnet
;; -> AMVPORTAUTO
;; -> Benutzer bestätigt einmal mit ENTER
;; -> FPVIEWNEXT
;; -> 0 unzugeordnet
;; -> nächste Seite
;;
;; Schnittschutz:
;;
;; - Bohrpunktblöcke mit POS, BEZEICHNUNG,
;;   STATIONSBEZEICHNUNG
;; - Justiereinrichtungen mit JUSTNR oder TYP
;; - Objekte auf TEMP_JUSTNR
;;
;; Normale Anlagenblöcke dürfen geschnitten werden.
;; ============================================================


;; ============================================================
;; EINSTELLUNGEN
;; ============================================================

(setq *FPVIEW-MS* 20.0)
(setq *FPVIEW-PAPIERRAND* 10.0)
(setq *FPVIEW-SCHUTZRAND* 5.0)

(setq *FPVIEW-APP* "GENIUS_GENSCREG_15")

(setq *FPVIEW-ENV-X1* "FP_VIEW_X1")
(setq *FPVIEW-ENV-Y1* "FP_VIEW_Y1")
(setq *FPVIEW-ENV-X2* "FP_VIEW_X2")
(setq *FPVIEW-ENV-Y2* "FP_VIEW_Y2")


;; ============================================================
;; GLOBALE ABLAUFDATEN
;; ============================================================

(setq *FPVIEW-DOC* nil)
(setq *FPVIEW-MASTER* nil)
(setq *FPVIEW-BEREICHE* nil)
(setq *FPVIEW-LAYOUTS* nil)
(setq *FPVIEW-INDEX* 0)
(setq *FPVIEW-LAEUFT* nil)

(setq *FPVIEW-AKT-LAYOUT* nil)
(setq *FPVIEW-ALTE-VPS* nil)
(setq *FPVIEW-AKT-KOPIE* nil)


;; ============================================================
;; ALLGEMEINE HILFSFUNKTIONEN
;; ============================================================

(defun FPVIEW-LINIE ()
  (princ
    "\n------------------------------------------------------------"
  )
)

(defun FPVIEW-TEXT-REAL (wert)
  (if
    (and wert (/= wert ""))
    (atof wert)
    nil
  )
)

(defun FPVIEW-PMIN (p1 p2)
  (list
    (min (car p1) (car p2))
    (min (cadr p1) (cadr p2))
    0.0
  )
)

(defun FPVIEW-PMAX (p1 p2)
  (list
    (max (car p1) (car p2))
    (max (cadr p1) (cadr p2))
    0.0
  )
)

(defun FPVIEW-PUNKT-TEXT (p)
  (strcat
    (rtos (car p) 2 8)
    ","
    (rtos (cadr p) 2 8)
  )
)

(defun FPVIEW-RECT-SCHNITT-P (min1 max1 min2 max2)
  (and
    (<= (car min1) (car max2))
    (>= (car max1) (car min2))
    (<= (cadr min1) (cadr max2))
    (>= (cadr max1) (cadr min2))
  )
)


;; ============================================================
;; LAYOUTFUNKTIONEN
;; ============================================================

(defun FPVIEW-LAYOUT (doc name / erg)
  (setq erg
    (vl-catch-all-apply
      'vla-Item
      (list (vla-get-Layouts doc) name)
    )
  )

  (if
    (vl-catch-all-error-p erg)
    nil
    erg
  )
)

(defun FPVIEW-LAYOUT-P (doc name)
  (if (FPVIEW-LAYOUT doc name) T nil)
)

(defun FPVIEW-LAYER-P (doc name / erg)
  (setq erg
    (vl-catch-all-apply
      'vla-Item
      (list (vla-get-Layers doc) name)
    )
  )

  (not (vl-catch-all-error-p erg))
)


;; ============================================================
;; FPVIEWSET-FLÄCHE
;; ============================================================

(defun FPVIEW-FLAECHE-LADEN (/ x1 y1 x2 y2)
  (setq x1
    (FPVIEW-TEXT-REAL
      (getenv *FPVIEW-ENV-X1*)
    )
  )
  (setq y1
    (FPVIEW-TEXT-REAL
      (getenv *FPVIEW-ENV-Y1*)
    )
  )
  (setq x2
    (FPVIEW-TEXT-REAL
      (getenv *FPVIEW-ENV-X2*)
    )
  )
  (setq y2
    (FPVIEW-TEXT-REAL
      (getenv *FPVIEW-ENV-Y2*)
    )
  )

  (if
    (and x1 y1 x2 y2 (> x2 x1) (> y2 y1))
    (list
      (list x1 y1 0.0)
      (list x2 y2 0.0)
    )
    nil
  )
)

(defun FPVIEW-FLAECHENMITTE (f / p1 p2)
  (setq p1 (car f))
  (setq p2 (cadr f))

  (list
    (/ (+ (car p1) (car p2)) 2.0)
    (/ (+ (cadr p1) (cadr p2)) 2.0)
    0.0
  )
)


;; ============================================================
;; FPVIEWSET
;; ============================================================

(defun c:FPVIEWSET (/ p1 p2 pmin pmax)

  (vl-load-com)

  (princ "\n")
  (princ "\n==============================")
  (princ "\n          FPVIEWSET")
  (princ "\n==============================")

  (if
    (= (getvar "TILEMODE") 1)

    (princ
      "\nBitte zuerst ein fertiges Papierlayout aktivieren."
    )

    (progn

      (if
        (> (getvar "CVPORT") 1)
        (command "_.PSPACE")
      )

      (setq p1
        (getpoint
          "\nLinke untere Ecke der nutzbaren Viewportflaeche: "
        )
      )

      (if p1
        (setq p2
          (getcorner
            p1
            "\nRechte obere Ecke der nutzbaren Viewportflaeche: "
          )
        )
      )

      (if
        (and p1 p2)

        (progn
          (setq pmin (FPVIEW-PMIN p1 p2))
          (setq pmax (FPVIEW-PMAX p1 p2))

          (setenv *FPVIEW-ENV-X1*
            (rtos (car pmin) 2 8)
          )
          (setenv *FPVIEW-ENV-Y1*
            (rtos (cadr pmin) 2 8)
          )
          (setenv *FPVIEW-ENV-X2*
            (rtos (car pmax) 2 8)
          )
          (setenv *FPVIEW-ENV-Y2*
            (rtos (cadr pmax) 2 8)
          )

          (princ
            (strcat
              "\nViewportflaeche gespeichert: "
              (rtos (- (car pmax) (car pmin)) 2 2)
              " x "
              (rtos (- (cadr pmax) (cadr pmin)) 2 2)
              " mm."
            )
          )
        )

        (princ "\nFPVIEWSET wurde abgebrochen.")
      )
    )
  )

  (princ)
)


;; ============================================================
;; OBJEKT-EXTENTS
;; ============================================================

(defun FPVIEW-EXTENTS (obj / minv maxv erg)
  (setq erg
    (vl-catch-all-apply
      'vla-GetBoundingBox
      (list obj 'minv 'maxv)
    )
  )

  (if
    (vl-catch-all-error-p erg)
    nil
    (list
      (vlax-safearray->list minv)
      (vlax-safearray->list maxv)
    )
  )
)


;; ============================================================
;; MASTER MUSS AUSSERHALB DER ANLAGE LIEGEN
;; ============================================================

(defun FPVIEW-MASTER-AUSSERHALB-P
  (
    masterObjekt
    anlagenMin
    anlagenMax
    /
    ext
  )

  (setq ext
    (FPVIEW-EXTENTS masterObjekt)
  )

  (and
    ext
    (not
      (FPVIEW-RECT-SCHNITT-P
        (car ext)
        (cadr ext)
        anlagenMin
        anlagenMax
      )
    )
  )
)


;; ============================================================
;; ATTRIBUTERKENNUNG
;; ============================================================

(defun FPVIEW-TAG-NORM (tag / i z c erg)
  (setq tag (strcase tag))
  (setq i 1)
  (setq erg "")

  (while
    (<= i (strlen tag))

    (setq z (substr tag i 1))
    (setq c (ascii z))

    (if
      (or
        (and (>= c 65) (<= c 90))
        (and (>= c 48) (<= c 57))
      )
      (setq erg (strcat erg z))
    )

    (setq i (1+ i))
  )

  erg
)

(defun FPVIEW-BLOCK-TAG-P (obj suchTag / att gefunden suchNorm)
  (setq gefunden nil)
  (setq suchNorm (FPVIEW-TAG-NORM suchTag))

  (if
    (= :vlax-true (vla-get-HasAttributes obj))

    (foreach att
      (vlax-invoke obj 'GetAttributes)

      (if
        (=
          (FPVIEW-TAG-NORM
            (vla-get-TagString att)
          )
          suchNorm
        )
        (setq gefunden T)
      )
    )
  )

  gefunden
)

(defun FPVIEW-BOHR-P (obj)
  (or
    (FPVIEW-BLOCK-TAG-P obj "POS")
    (FPVIEW-BLOCK-TAG-P obj "BEZEICHNUNG")
    (FPVIEW-BLOCK-TAG-P obj "STATIONSBEZEICHNUNG")
  )
)

(defun FPVIEW-JUST-P (obj)
  (or
    (FPVIEW-BLOCK-TAG-P obj "JUSTNR")
    (FPVIEW-BLOCK-TAG-P obj "TYP")
  )
)

(defun FPVIEW-TEMP-P (obj / erg)
  (setq erg
    (vl-catch-all-apply
      'vla-get-Layer
      (list obj)
    )
  )

  (and
    (not (vl-catch-all-error-p erg))
    (= (strcase erg) "TEMP_JUSTNR")
  )
)

(defun FPVIEW-SCHUTZ-P (obj / n)
  (setq n (vla-get-ObjectName obj))

  (or
    (FPVIEW-TEMP-P obj)

    (and
      (= n "AcDbBlockReference")
      (or
        (FPVIEW-BOHR-P obj)
        (FPVIEW-JUST-P obj)
      )
    )
  )
)


;; ============================================================
;; SCHUTZEXTENTS
;; ============================================================

(defun FPVIEW-SCHUTZ-SAMMELN
  (
    doc
    minp
    maxp
    /
    ms
    obj
    ext
    liste
    bohr
    just
    temp
  )

  (setq ms (vla-get-ModelSpace doc))
  (setq liste nil)
  (setq bohr 0)
  (setq just 0)
  (setq temp 0)

  (vlax-for obj ms

    (if (FPVIEW-SCHUTZ-P obj)

      (progn
        (setq ext (FPVIEW-EXTENTS obj))

        (if
          (and
            ext
            (FPVIEW-RECT-SCHNITT-P
              (car ext)
              (cadr ext)
              minp
              maxp
            )
          )

          (progn
            (cond
              ((FPVIEW-TEMP-P obj)
               (setq temp (1+ temp))
              )
              ((FPVIEW-BOHR-P obj)
               (setq bohr (1+ bohr))
              )
              ((FPVIEW-JUST-P obj)
               (setq just (1+ just))
              )
            )

            (setq liste
              (cons ext liste)
            )
          )
        )
      )
    )
  )

  (princ
    (strcat
      "\nSchutzobjekte: "
      (itoa bohr)
      " Bohrpunkte, "
      (itoa just)
      " Justiereinrichtungen, "
      (itoa temp)
      " TEMP_JUSTNR-Objekte."
    )
  )

  (reverse liste)
)


(defun FPVIEW-BEREICH-ERWEITERN
  (
    minp
    maxp
    liste
    /
    ext
    emin
    emax
    nmin
    nmax
  )

  (setq nmin minp)
  (setq nmax maxp)

  (foreach ext liste
    (setq emin (car ext))
    (setq emax (cadr ext))

    (setq nmin
      (list
        (min (car nmin) (car emin))
        (min (cadr nmin) (cadr emin))
        0.0
      )
    )

    (setq nmax
      (list
        (max (car nmax) (car emax))
        (max (cadr nmax) (cadr emax))
        0.0
      )
    )
  )

  (list nmin nmax)
)


(defun FPVIEW-SCHNITT-SICHER
  (
    startX
    schnittX
    ymin
    ymax
    liste
    rand
    /
    ext
    emin
    emax
    neu
    geaendert
  )

  (setq geaendert T)

  (while geaendert
    (setq geaendert nil)

    (foreach ext liste
      (setq emin (car ext))
      (setq emax (cadr ext))

      (if
        (and
          (> schnittX (car emin))
          (< schnittX (car emax))
          (<= (cadr emin) ymax)
          (>= (cadr emax) ymin)
        )

        (progn
          (setq neu (- (car emin) rand))

          (if
            (> neu (+ startX rand))
            (progn
              (setq schnittX neu)
              (setq geaendert T)
            )
          )
        )
      )
    )
  )

  schnittX
)


;; ============================================================
;; MECHANICAL-XDATA
;; ============================================================

(defun FPVIEW-XDATA (ent app / daten eintrag gruppe gefunden)
  (setq gefunden nil)
  (setq daten (entget ent '("*")))

  (foreach eintrag daten
    (if
      (= (car eintrag) -3)

      (foreach gruppe
        (cdr eintrag)

        (if
          (and
            (listp gruppe)
            (car gruppe)
            (= (strcase (vl-princ-to-string (car gruppe)))
               (strcase app))
          )
          (setq gefunden gruppe)
        )
      )
    )
  )

  gefunden
)

(defun FPVIEW-SCALE-P (ent / daten typ layer)
  (setq daten (entget ent))
  (setq typ (cdr (assoc 0 daten)))
  (setq layer (cdr (assoc 8 daten)))

  (and
    (= typ "LWPOLYLINE")
    layer
    (= (strcase layer) "AM_VIEWS")
    (FPVIEW-XDATA ent *FPVIEW-APP*)
  )
)

(defun FPVIEW-PF (ent / gruppe eintrag wert)
  (setq wert nil)
  (setq gruppe (FPVIEW-XDATA ent *FPVIEW-APP*))

  (if gruppe
    (foreach eintrag
      (cdr gruppe)

      (if
        (and
          (not wert)
          (= (car eintrag) 1040)
        )
        (setq wert (cdr eintrag))
      )
    )
  )

  wert
)

(defun FPVIEW-SDF (ent / gruppe eintrag bereit wert)
  (setq wert nil)
  (setq bereit nil)
  (setq gruppe (FPVIEW-XDATA ent *FPVIEW-APP*))

  (if gruppe
    (foreach eintrag
      (cdr gruppe)

      (cond
        ((and
           (= (car eintrag) 1000)
           (= (strcase (cdr eintrag)) "SDF")
         )
         (setq bereit T)
        )

        ((and
           bereit
           (= (car eintrag) 1005)
         )
         (setq wert (strcase (cdr eintrag)))
         (setq bereit nil)
        )
      )
    )
  )

  wert
)


;; ============================================================
;; SKALIERBEREICHE UND ZUORDNUNGEN
;; ============================================================

(defun FPVIEW-BEREICHE-ALLE (doc / ms obj ent liste)
  (setq liste nil)
  (setq ms (vla-get-ModelSpace doc))

  (vlax-for obj ms
    (setq ent (vlax-vla-object->ename obj))

    (if
      (FPVIEW-SCALE-P ent)
      (setq liste
        (cons
          (list
            (strcase (vla-get-Handle obj))
            ent
            (FPVIEW-PF ent)
          )
          liste
        )
      )
    )
  )

  (reverse liste)
)

(defun FPVIEW-ZUORDNUNGEN (doc / lay name block obj ent sdf liste)
  (setq liste nil)

  (vlax-for lay
    (vla-get-Layouts doc)

    (setq name (vla-get-Name lay))

    (if
      (/= (strcase name) "MODEL")

      (progn
        (setq block (vla-get-Block lay))

        (vlax-for obj block
          (if
            (= (vla-get-ObjectName obj) "AcDbViewport")

            (progn
              (setq ent (vlax-vla-object->ename obj))
              (setq sdf (FPVIEW-SDF ent))

              (if sdf
                (setq liste
                  (cons
                    (list
                      sdf
                      name
                      (vla-get-Handle obj)
                    )
                    liste
                  )
                )
              )
            )
          )
        )
      )
    )
  )

  (reverse liste)
)

(defun FPVIEW-ZUORDNUNG-FINDEN (handle liste / e gefunden)
  (setq gefunden nil)

  (foreach e liste
    (if
      (and
        (not gefunden)
        (= (strcase handle) (strcase (car e)))
      )
      (setq gefunden e)
    )
  )

  gefunden
)

(defun FPVIEW-UNZUGEORDNETE (doc / bereiche zuordnungen b liste)
  (setq bereiche (FPVIEW-BEREICHE-ALLE doc))
  (setq zuordnungen (FPVIEW-ZUORDNUNGEN doc))
  (setq liste nil)

  (foreach b bereiche
    (if
      (not
        (FPVIEW-ZUORDNUNG-FINDEN
          (car b)
          zuordnungen
        )
      )
      (setq liste (cons b liste))
    )
  )

  (reverse liste)
)

(defun FPVIEW-OFFEN-ANZAHL (doc)
  (length (FPVIEW-UNZUGEORDNETE doc))
)

(defun FPVIEW-MASTER-ZUGEORDNET-P (doc ent / handle)
  (setq handle
    (strcase
      (cdr (assoc 5 (entget ent)))
    )
  )

  (if
    (FPVIEW-ZUORDNUNG-FINDEN
      handle
      (FPVIEW-ZUORDNUNGEN doc)
    )
    T
    nil
  )
)


;; ============================================================
;; SKALIERBEREICH KOPIEREN
;; ============================================================

(defun FPVIEW-3D-VARIANT (p / arr)
  (setq arr
    (vlax-make-safearray
      vlax-vbDouble
      '(0 . 2)
    )
  )

  (vlax-safearray-fill
    arr
    (list (car p) (cadr p) 0.0)
  )

  (vlax-make-variant
    arr
    (+ vlax-vbArray vlax-vbDouble)
  )
)

(defun FPVIEW-POLY-SETZEN (obj minp maxp / arr erg)
  (setq arr
    (vlax-make-safearray
      vlax-vbDouble
      '(0 . 7)
    )
  )

  (vlax-safearray-fill
    arr
    (list
      (car minp) (cadr maxp)
      (car maxp) (cadr maxp)
      (car maxp) (cadr minp)
      (car minp) (cadr minp)
    )
  )

  (setq erg
    (vl-catch-all-apply
      'vla-put-Coordinates
      (list obj arr)
    )
  )

  (if
    (vl-catch-all-error-p erg)

    nil

    (progn
      (vla-put-Closed obj :vlax-true)
      (vla-put-Layer obj "AM_VIEWS")
      (vla-Update obj)
      T
    )
  )
)

(defun FPVIEW-XDATA-SETZEN (obj minp maxp / typen werte erg)
  (regapp *FPVIEW-APP*)

  (setq typen
    (vlax-make-safearray
      vlax-vbInteger
      '(0 . 5)
    )
  )

  (vlax-safearray-fill
    typen
    '(1001 1040 1040 1011 1011 1070)
  )

  (setq werte
    (vlax-make-safearray
      vlax-vbVariant
      '(0 . 5)
    )
  )

  (vlax-safearray-fill
    werte
    (list
      (vlax-make-variant *FPVIEW-APP* vlax-vbString)
      (vlax-make-variant 20.0 vlax-vbDouble)
      (vlax-make-variant 1.0 vlax-vbDouble)
      (FPVIEW-3D-VARIANT minp)
      (FPVIEW-3D-VARIANT maxp)
      (vlax-make-variant 2 vlax-vbInteger)
    )
  )

  (setq erg
    (vl-catch-all-apply
      'vla-SetXData
      (list obj typen werte)
    )
  )

  (not (vl-catch-all-error-p erg))
)

(defun FPVIEW-KOPIE-ERZEUGEN (master minp maxp / kopie)
  (setq kopie
    (vl-catch-all-apply
      'vla-Copy
      (list master)
    )
  )

  (if
    (vl-catch-all-error-p kopie)

    nil

    (if
      (and
        (FPVIEW-POLY-SETZEN kopie minp maxp)
        (FPVIEW-XDATA-SETZEN kopie minp maxp)
      )

      kopie

      (progn
        (vl-catch-all-apply
          'vla-Delete
          (list kopie)
        )
        nil
      )
    )
  )
)


;; ============================================================
;; VIEWPORTFUNKTIONEN
;; ============================================================

(defun FPVIEW-VP-HANDLES (doc layoutName / lay block obj liste)
  (setq liste nil)
  (setq lay (FPVIEW-LAYOUT doc layoutName))

  (if lay
    (progn
      (setq block (vla-get-Block lay))

      (vlax-for obj block
        (if
          (= (vla-get-ObjectName obj) "AcDbViewport")
          (setq liste
            (cons (vla-get-Handle obj) liste)
          )
        )
      )
    )
  )

  liste
)

(defun FPVIEW-NEUER-VP (doc layoutName alt / lay block obj gefunden)
  (setq gefunden nil)
  (setq lay (FPVIEW-LAYOUT doc layoutName))

  (if lay
    (progn
      (setq block (vla-get-Block lay))

      (vlax-for obj block
        (if
          (and
            (not gefunden)
            (= (vla-get-ObjectName obj) "AcDbViewport")
            (not
              (member
                (vla-get-Handle obj)
                alt
              )
            )
          )
          (setq gefunden obj)
        )
      )
    )
  )

  gefunden
)

(defun FPVIEW-VP-ABSCHLIESSEN (vp / ms erg)
  (if
    (not vp)

    nil

    (progn
      (setq ms
        (vl-catch-all-apply
          'vla-get-CustomScale
          (list vp)
        )
      )

      (if
        (or
          (vl-catch-all-error-p ms)
          (not (equal ms 0.05 0.000001))
        )

        nil

        (progn
          (if
            (FPVIEW-LAYER-P
              *FPVIEW-DOC*
              "AM_VIEWS"
            )
            (vl-catch-all-apply
              'vla-put-Layer
              (list vp "AM_VIEWS")
            )
          )

          (setq erg
            (vl-catch-all-apply
              'vla-put-DisplayLocked
              (list vp :vlax-true)
            )
          )

          (if
            (vl-catch-all-error-p erg)

            nil

            (progn
              (vla-Update vp)
              T
            )
          )
        )
      )
    )
  )
)


;; ============================================================
;; ABLAUFSTEUERUNG
;; ============================================================

(defun FPVIEW-RESET ()
  (setq *FPVIEW-DOC* nil)
  (setq *FPVIEW-MASTER* nil)
  (setq *FPVIEW-BEREICHE* nil)
  (setq *FPVIEW-LAYOUTS* nil)
  (setq *FPVIEW-INDEX* 0)
  (setq *FPVIEW-LAEUFT* nil)
  (setq *FPVIEW-AKT-LAYOUT* nil)
  (setq *FPVIEW-ALTE-VPS* nil)
  (setq *FPVIEW-AKT-KOPIE* nil)
  T
)

(defun FPVIEW-STOPP (text)
  (princ "\n")
  (FPVIEW-LINIE)
  (princ "\nFPVIEW WURDE ANGEHALTEN")
  (FPVIEW-LINIE)

  (if text
    (princ
      (strcat "\n" text)
    )
  )

  (setq *FPVIEW-LAEUFT* nil)
  nil
)


;; ============================================================
;; NÄCHSTEN BEREICH VORBEREITEN
;; ============================================================

(defun FPVIEW-NAECHSTER
  (
    /
    offen
    bereich
    layoutName
    kopie
    flaeche
    mitte
    cmd
  )

  (if
    (not *FPVIEW-LAEUFT*)

    nil

    (progn
      (setq offen
        (FPVIEW-OFFEN-ANZAHL *FPVIEW-DOC*)
      )

      (cond

        ((> offen 0)
         (FPVIEW-STOPP
           (strcat
             "Vor dem naechsten Bereich sind "
             (itoa offen)
             " Bereiche unzugeordnet."
           )
         )
        )

        ((>=
           *FPVIEW-INDEX*
           (length *FPVIEW-BEREICHE*)
         )

         (FPVIEW-LINIE)
         (princ
           "\nFPVIEW HORIZONTAL ERFOLGREICH ABGESCHLOSSEN"
         )
         (FPVIEW-LINIE)

         (princ
           (strcat
             "\nErzeugte Detailansichten: "
             (itoa
               (length *FPVIEW-BEREICHE*)
             )
           )
         )

         (FPVIEW-RESET)
         T
        )

        (T
         (setq bereich
           (nth
             *FPVIEW-INDEX*
             *FPVIEW-BEREICHE*
           )
         )

         (setq layoutName
           (nth
             *FPVIEW-INDEX*
             *FPVIEW-LAYOUTS*
           )
         )

         (setq kopie
           (FPVIEW-KOPIE-ERZEUGEN
             *FPVIEW-MASTER*
             (car bereich)
             (cadr bereich)
           )
         )

         (if
           (not kopie)

           (FPVIEW-STOPP
             "Skalierbereich konnte nicht erzeugt werden."
           )

           (progn
             (setq *FPVIEW-AKT-KOPIE* kopie)

             (setq offen
               (FPVIEW-OFFEN-ANZAHL
                 *FPVIEW-DOC*
               )
             )

             (if
               (/= offen 1)

               (progn
                 (vl-catch-all-apply
                   'vla-Delete
                   (list kopie)
                 )

                 (FPVIEW-STOPP
                   (strcat
                     "Nach der Kopie wurden "
                     (itoa offen)
                     " statt genau 1 offene Bereiche gefunden."
                   )
                 )
               )

               (progn
                 (setq *FPVIEW-AKT-LAYOUT* layoutName)

                 (setvar "TILEMODE" 0)

                 (if
                   (> (getvar "CVPORT") 1)
                   (command "_.PSPACE")
                 )

                 (setvar "CTAB" layoutName)

                 (vla-Regen *FPVIEW-DOC* 1)

                 (setq *FPVIEW-ALTE-VPS*
                   (FPVIEW-VP-HANDLES
                     *FPVIEW-DOC*
                     layoutName
                   )
                 )

                 (setq flaeche
                   (FPVIEW-FLAECHE-LADEN)
                 )

                 (setq mitte
                   (FPVIEW-FLAECHENMITTE flaeche)
                 )

                 (princ "\n")
                 (princ "\n==============================")
                 (princ
                   (strcat
                     "\nFPVIEW "
                     (itoa (1+ *FPVIEW-INDEX*))
                     " / "
                     (itoa
                       (length *FPVIEW-BEREICHE*)
                     )
                   )
                 )
                 (princ "\n==============================")

                 (princ
                   (strcat
                     "\nZiel-Layout: "
                     layoutName
                   )
                 )

                 (princ
                   "\nAMVPORTAUTO wird gestartet."
                 )

                 (princ
                   "\nAnsicht einmal mit ENTER bestaetigen."
                 )

                 (princ
                   "\nDanach FPVIEWNEXT starten."
                 )

                 (setq cmd
                   (strcat
                     "AMVPORTAUTO "
                     (FPVIEW-PUNKT-TEXT mitte)
                     " "
                   )
                 )

                 (vla-SendCommand
                   *FPVIEW-DOC*
                   cmd
                 )

                 T
               )
             )
           )
         )
        )
      )
    )
  )
)


;; ============================================================
;; FPVIEWNEXT
;; ============================================================

(defun c:FPVIEWNEXT (/ vp offen)

  (vl-load-com)

  (if
    (not *FPVIEW-LAEUFT*)

    (princ "\nKein laufender FPVIEW-Ablauf.")

    (if
      (> (getvar "CMDACTIVE") 0)

      (princ
        "\nAMVPORTAUTO zuerst mit ENTER abschliessen."
      )

      (progn
        (vla-Regen *FPVIEW-DOC* 1)

        (setq vp
          (FPVIEW-NEUER-VP
            *FPVIEW-DOC*
            *FPVIEW-AKT-LAYOUT*
            *FPVIEW-ALTE-VPS*
          )
        )

        (cond

          ((not vp)
           (FPVIEW-STOPP
             "Kein neuer Viewport erkannt."
           )
          )

          ((not
             (FPVIEW-VP-ABSCHLIESSEN vp)
           )
           (FPVIEW-STOPP
             "Viewport ist nicht eindeutig 1:20 oder konnte nicht gesperrt werden."
           )
          )

          (T
           (setq offen
             (FPVIEW-OFFEN-ANZAHL
               *FPVIEW-DOC*
             )
           )

           (if
             (/= offen 0)

             (FPVIEW-STOPP
               (strcat
                 "Nach AMVPORTAUTO sind noch "
                 (itoa offen)
                 " Bereiche unzugeordnet."
               )
             )

             (progn
               (princ
                 (strcat
                   "\n"
                   *FPVIEW-AKT-LAYOUT*
                   ": Viewport 1:20 erzeugt und gesperrt."
                 )
               )

               (setq *FPVIEW-AKT-KOPIE* nil)
               (setq *FPVIEW-INDEX*
                 (1+ *FPVIEW-INDEX*)
               )

               (FPVIEW-NAECHSTER)
             )
           )
          )
        )
      )
    )
  )

  (princ)
)


;; ============================================================
;; LETZTE DETAILSEITE
;; ============================================================

(defun FPVIEW-LETZTE-SEITE (doc / maxnr eingabe)
  (setq maxnr 0)

  (while
    (FPVIEW-LAYOUT-P
      doc
      (strcat
        "Layout"
        (itoa (1+ maxnr))
      )
    )
    (setq maxnr (1+ maxnr))
  )

  (if
    (< maxnr 2)

    nil

    (progn
      (setq eingabe nil)

      (while
        (not
          (and
            (numberp eingabe)
            (>= eingabe 2)
            (<= eingabe maxnr)
          )
        )

        (setq eingabe
          (getint
            (strcat
              "\nLetzte automatische Detailseite [2-"
              (itoa maxnr)
              "]: "
            )
          )
        )
      )

      eingabe
    )
  )
)


;; ============================================================
;; HAUPTBEFEHL FPVIEW
;; ============================================================

(defun c:FPVIEW
  (
    /
    *error*
    altCmd
    doc
    offen
    flaeche
    papierBreite
    papierHoehe
    modellBreite
    modellHoehe
    modellRand
    schutzRand
    auswahl
    masterEnt
    master
    masterPF
    letzte
    vorhanden
    p1
    p2
    originalMin
    originalMax
    schutz
    erweitert
    gesamtMin
    gesamtMax
    breite
    hoehe
    aktuellX
    endeX
    seiten
    benoetigt
    fehlt
    layouts
    nr
  )

  (vl-load-com)

  (setq altCmd (getvar "CMDECHO"))

  (defun *error* (meldung)
    (setvar "CMDECHO" altCmd)

    (if
      (and
        meldung
        (/= meldung "Function cancelled")
        (/= meldung "quit / exit abort")
      )
      (princ
        (strcat "\nFehler in FPVIEW: " meldung)
      )
    )

    (FPVIEW-RESET)
    (princ)
  )

  (setvar "CMDECHO" 0)
  (FPVIEW-RESET)

  (setq doc
    (vla-get-ActiveDocument
      (vlax-get-acad-object)
    )
  )

  (princ "\n")
  (princ "\n============================================================")
  (princ "\n                      FPVIEW")
  (princ "\n============================================================")
  (princ "\nHorizontal, Massstab 1:20")
  (princ "\nLayout1 bleibt manuell.")
  (princ "\nSicherheitslogik: 0 -> 1 -> 0")

  (setq offen (FPVIEW-OFFEN-ANZAHL doc))

  (if
    (/= offen 0)

    (princ
      (strcat
        "\nAbbruch: "
        (itoa offen)
        " Skalierbereiche sind bereits unzugeordnet."
      )
    )

    (progn
      (setq flaeche (FPVIEW-FLAECHE-LADEN))

      (if
        (not flaeche)

        (princ
          "\nBitte zuerst FPVIEWSET ausfuehren."
        )

        (progn
          (setq papierBreite
            (-
              (-
                (car (cadr flaeche))
                (car (car flaeche))
              )
              (* 2.0 *FPVIEW-PAPIERRAND*)
            )
          )

          (setq papierHoehe
            (-
              (-
                (cadr (cadr flaeche))
                (cadr (car flaeche))
              )
              (* 2.0 *FPVIEW-PAPIERRAND*)
            )
          )

          (setq modellBreite
            (* papierBreite *FPVIEW-MS*)
          )

          (setq modellHoehe
            (* papierHoehe *FPVIEW-MS*)
          )

          (setq modellRand
            (* *FPVIEW-PAPIERRAND* *FPVIEW-MS*)
          )

          (setq schutzRand
            (* *FPVIEW-SCHUTZRAND* *FPVIEW-MS*)
          )

          (setvar "TILEMODE" 1)

          (setq auswahl
            (entsel
              "\nZugeordneten 1:20-Master-Skalierbereich waehlen: "
            )
          )

          (if
            (not auswahl)

            (princ "\nKeine Mastervorlage ausgewaehlt.")

            (progn
              (setq masterEnt (car auswahl))
              (setq masterPF (FPVIEW-PF masterEnt))

              (cond

                ((not (FPVIEW-SCALE-P masterEnt))
                 (princ
                   "\nKein gueltiger Mechanical-Skalierbereich."
                 )
                )

                ((not
                   (and
                     masterPF
                     (equal masterPF 20.0 0.000001)
                   )
                 )
                 (princ
                   "\nMaster ist nicht eindeutig 1:20."
                 )
                )

                ((not
                   (FPVIEW-MASTER-ZUGEORDNET-P
                     doc
                     masterEnt
                   )
                 )
                 (princ
                   "\nMaster besitzt keine Viewport-Zuordnung."
                 )
                )

                (T
                 (setq master
                   (vlax-ename->vla-object masterEnt)
                 )

                 (setq letzte
                   (FPVIEW-LETZTE-SEITE doc)
                 )

                 (if
                   (not letzte)

                   (princ
                     "\nKeine Detaillayouts vorhanden."
                   )

                   (progn
                     (setq vorhanden (- letzte 1))

                     (setq p1
                       (getpoint
                         "\nErste Ecke des Anlagenbereichs: "
                       )
                     )

                     (if p1
                       (setq p2
                         (getcorner
                           p1
                           "\nEntgegengesetzte Ecke: "
                         )
                       )
                     )

                     (if
                       (not (and p1 p2))

                       (princ "\nFPVIEW abgebrochen.")

                       (progn
                         (setq originalMin
                           (FPVIEW-PMIN p1 p2)
                         )

                         (setq originalMax
                           (FPVIEW-PMAX p1 p2)
                         )

                         ;; Master außerhalb prüfen

                         (if
                           (not
                             (FPVIEW-MASTER-AUSSERHALB-P
                               master
                               originalMin
                               originalMax
                             )
                           )

                           (progn
                             (princ
                               "\nFPVIEW abgebrochen."
                             )
                             (princ
                               "\nDer Master liegt im oder am Anlagenbereich."
                             )
                             (princ
                               "\nMaster weit ausserhalb der Anlage verschieben."
                             )
                           )

                           (progn
                             (setq schutz
                               (FPVIEW-SCHUTZ-SAMMELN
                                 doc
                                 originalMin
                                 originalMax
                               )
                             )

                             (setq erweitert
                               (FPVIEW-BEREICH-ERWEITERN
                                 originalMin
                                 originalMax
                                 schutz
                               )
                             )

                             (setq gesamtMin
                               (list
                                 (- (car (car erweitert)) modellRand)
                                 (- (cadr (car erweitert)) modellRand)
                                 0.0
                               )
                             )

                             (setq gesamtMax
                               (list
                                 (+ (car (cadr erweitert)) modellRand)
                                 (+ (cadr (cadr erweitert)) modellRand)
                                 0.0
                               )
                             )

                             (setq breite
                               (- (car gesamtMax) (car gesamtMin))
                             )

                             (setq hoehe
                               (- (cadr gesamtMax) (cadr gesamtMin))
                             )

                             (FPVIEW-LINIE)

                             (princ
                               (strcat
                                 "\nGesamtbereich: "
                                 (rtos breite 2 0)
                                 " x "
                                 (rtos hoehe 2 0)
                                 " mm"
                               )
                             )

                             (princ
                               (strcat
                                 "\nJe Detailseite: "
                                 (rtos modellBreite 2 0)
                                 " x "
                                 (rtos modellHoehe 2 0)
                                 " mm"
                               )
                             )

                             (FPVIEW-LINIE)

                             (if
                               (> hoehe modellHoehe)

                               (princ
                                 "\nBereich ist fuer eine horizontale Reihe zu hoch."
                               )

                               (progn
                                 (setq seiten nil)
                                 (setq aktuellX (car gesamtMin))

                                 (while
                                   (< aktuellX (car gesamtMax))

                                   (setq endeX
                                     (min
                                       (+ aktuellX modellBreite)
                                       (car gesamtMax)
                                     )
                                   )

                                   (if
                                     (< endeX (car gesamtMax))
                                     (setq endeX
                                       (FPVIEW-SCHNITT-SICHER
                                         aktuellX
                                         endeX
                                         (cadr gesamtMin)
                                         (cadr gesamtMax)
                                         schutz
                                         schutzRand
                                       )
                                     )
                                   )

                                   (if
                                     (<= endeX aktuellX)
                                     (setq endeX
                                       (min
                                         (+ aktuellX modellBreite)
                                         (car gesamtMax)
                                       )
                                     )
                                   )

                                   (setq seiten
                                     (append
                                       seiten
                                       (list
                                         (list
                                           (list
                                             aktuellX
                                             (cadr gesamtMin)
                                             0.0
                                           )
                                           (list
                                             endeX
                                             (cadr gesamtMax)
                                             0.0
                                           )
                                         )
                                       )
                                     )
                                   )

                                   (setq aktuellX endeX)
                                 )

                                 (setq benoetigt (length seiten))
                                 (setq fehlt
                                   (max
                                     0
                                     (- benoetigt vorhanden)
                                   )
                                 )

                                 (princ
                                   (strcat
                                     "\nBenoetigte Seiten: "
                                     (itoa benoetigt)
                                   )
                                 )

                                 (princ
                                   (strcat
                                     "\nFreigegebene Seiten: "
                                     (itoa vorhanden)
                                   )
                                 )

                                 (if
                                   (> fehlt 0)

                                   (princ
                                     (strcat
                                       "\nEs fehlen "
                                       (itoa fehlt)
                                       " Layouts."
                                     )
                                   )

                                   (progn
                                     (setq layouts nil)
                                     (setq nr 2)

                                     (repeat benoetigt
                                       (setq layouts
                                         (append
                                           layouts
                                           (list
                                             (strcat
                                               "Layout"
                                               (itoa nr)
                                             )
                                           )
                                         )
                                       )
                                       (setq nr (1+ nr))
                                     )

                                     (setq *FPVIEW-DOC* doc)
                                     (setq *FPVIEW-MASTER* master)
                                     (setq *FPVIEW-BEREICHE* seiten)
                                     (setq *FPVIEW-LAYOUTS* layouts)
                                     (setq *FPVIEW-INDEX* 0)
                                     (setq *FPVIEW-LAEUFT* T)

                                     (princ
                                       "\nFPVIEW ist vorbereitet."
                                     )

                                     (FPVIEW-NAECHSTER)
                                   )
                                 )
                               )
                             )
                           )
                         )
                       )
                     )
                   )
                 )
                )
              )
            )
          )
        )
      )
    )
  )

  (setvar "CMDECHO" altCmd)
  (princ)
)


;; ============================================================
;; FPVIEWABBRUCH
;; ============================================================

(defun c:FPVIEWABBRUCH ()

  (if *FPVIEW-AKT-KOPIE*
    (vl-catch-all-apply
      'vla-Delete
      (list *FPVIEW-AKT-KOPIE*)
    )
  )

  (FPVIEW-RESET)

  (princ
    "\nFPVIEW wurde abgebrochen und zurueckgesetzt."
  )

  (princ)
)


;; ============================================================
;; LADEMELDUNG
;; ============================================================

(princ
  "\nFPVIEWSET, FPVIEW, FPVIEWNEXT und FPVIEWABBRUCH geladen."
)

(princ)
(vl-load-com)

;; ============================================================
;; FPVIEW UPDATE
;;
;; Neue Positionierungslogik:
;;
;; - FPVIEWSET definiert die maximal nutzbare Papierflaeche.
;; - Layout2 wird einmal manuell positioniert.
;; - FPVIEWNEXT speichert den Mittelpunkt von Layout2.
;; - Folgeseiten uebernehmen diesen Mittelpunkt.
;; - Breite und Hoehe der Mechanical-Viewports bleiben erhalten.
;; - CustomScale 0.05 bleibt erhalten.
;; - Viewports werden auf AM_VIEWS gelegt und gesperrt.
;;
;; Diesen gesamten Block am Ende der bestehenden FPVIEW-LISP
;; einfuegen.
;; ============================================================


;; ============================================================
;; ZUSAETZLICHE GLOBALE ABLAUFDATEN
;; ============================================================

(setq *FPVIEW-REF-CENTER* nil)
(setq *FPVIEW-REF-WIDTH* nil)
(setq *FPVIEW-REF-HEIGHT* nil)


;; ============================================================
;; VARIANT-PUNKT SICHER IN LISTE UMWANDELN
;; ============================================================

(defun FPVIEW-VARIANT-PUNKT-LISTE
       (wert / inhalt)

  (cond

    ((null wert)
     nil
    )

    ((listp wert)
     wert
    )

    ((= (type wert) 'VARIANT)

     (setq inhalt
       (vlax-variant-value wert)
     )

     (if
       (= (type inhalt) 'SAFEARRAY)

       (vlax-safearray->list inhalt)

       nil
     )
    )

    ((= (type wert) 'SAFEARRAY)

     (vlax-safearray->list wert)
    )

    (T nil)
  )
)


;; ============================================================
;; FPVIEW-RESET
;;
;; Bestehende Ablaufdaten und neue Referenzdaten loeschen.
;; ============================================================

(defun FPVIEW-RESET ()

  (setq *FPVIEW-DOC* nil)
  (setq *FPVIEW-MASTER* nil)
  (setq *FPVIEW-BEREICHE* nil)
  (setq *FPVIEW-LAYOUTS* nil)
  (setq *FPVIEW-INDEX* 0)
  (setq *FPVIEW-LAEUFT* nil)

  (setq *FPVIEW-AKT-LAYOUT* nil)
  (setq *FPVIEW-ALTE-VPS* nil)
  (setq *FPVIEW-AKT-KOPIE* nil)

  (setq *FPVIEW-REF-CENTER* nil)
  (setq *FPVIEW-REF-WIDTH* nil)
  (setq *FPVIEW-REF-HEIGHT* nil)

  T
)


;; ============================================================
;; VIEWPORT ABSCHLIESSEN
;;
;; Layout2:
;;
;; - Benutzer positioniert den Viewport manuell.
;; - Mittelpunkt wird als Referenz gespeichert.
;; - Breite und Hoehe bleiben erhalten.
;;
;; Layout3 und folgende:
;;
;; - Breite und Hoehe bleiben erhalten.
;; - Mittelpunkt wird von Layout2 uebernommen.
;;
;; FPVIEWSET:
;;
;; - definiert die maximal zulaessige Papierflaeche.
;;
;; Unveraendert bleiben:
;;
;; - CustomScale
;; - ViewCenter
;; - ViewTarget
;; - TwistAngle
;; - Mechanical-XData
;; - SDF-Zuordnung
;; - Modell-Skalierbereich
;; ============================================================

(defun FPVIEW-VP-ABSCHLIESSEN
  (
    vp
    /
    massstabVorher
    massstabNachher

    flaeche
    pmin
    pmax
    maxBreite
    maxHoehe

    vpBreite
    vpHoehe
    vpCenter
    centerListe

    istErsteSeite
    positionsErgebnis
    layerErgebnis
    sperrErgebnis
  )

  (if
    (not vp)

    (progn
      (princ
        "\nKein neuer Mechanical-Viewport vorhanden."
      )

      nil
    )

    (progn

      ;; ======================================================
      ;; CUSTOMSCALE VORHER PRUEFEN
      ;; ======================================================

      (setq massstabVorher
        (vl-catch-all-apply
          'vla-get-CustomScale
          (list vp)
        )
      )

      (cond

        ((vl-catch-all-error-p massstabVorher)

         (princ
           "\nCustomScale des Viewports konnte nicht gelesen werden."
         )

         nil
        )


        ((not
           (equal
             massstabVorher
             0.05
             0.000001
           )
         )

         (princ
           (strcat
             "\nViewport ist nicht eindeutig 1:20."
             "\nErmittelter CustomScale: "
             (vl-princ-to-string massstabVorher)
           )
         )

         nil
        )


        (T

         ;; ===================================================
         ;; FPVIEWSET-MAXIMALFLAECHE LADEN
         ;; ===================================================

         (setq flaeche
           (FPVIEW-FLAECHE-LADEN)
         )

         (cond

           ((not flaeche)

            (princ
              "\nKeine gueltige FPVIEWSET-Flaeche vorhanden."
            )

            nil
           )


           (T

            (setq pmin
              (car flaeche)
            )

            (setq pmax
              (cadr flaeche)
            )

            (setq maxBreite
              (-
                (car pmax)
                (car pmin)
              )
            )

            (setq maxHoehe
              (-
                (cadr pmax)
                (cadr pmin)
              )
            )

            (setq *FPVIEW-REF-WIDTH*
              maxBreite
            )

            (setq *FPVIEW-REF-HEIGHT*
              maxHoehe
            )


            ;; =================================================
            ;; MECHANICAL-VIEWPORT-GROESSE LESEN
            ;; =================================================

            (setq vpBreite
              (vl-catch-all-apply
                'vla-get-Width
                (list vp)
              )
            )

            (setq vpHoehe
              (vl-catch-all-apply
                'vla-get-Height
                (list vp)
              )
            )


            (cond

              ((vl-catch-all-error-p vpBreite)

               (princ
                 "\nViewportbreite konnte nicht gelesen werden."
               )

               nil
              )


              ((vl-catch-all-error-p vpHoehe)

               (princ
                 "\nViewporthoehe konnte nicht gelesen werden."
               )

               nil
              )


              ;; ===============================================
              ;; VIEWPORT MUSS IN FPVIEWSET-MAXIMALFLAECHE PASSEN
              ;; ===============================================

              ((or
                 (>
                   vpBreite
                   (+ maxBreite 0.001)
                 )

                 (>
                   vpHoehe
                   (+ maxHoehe 0.001)
                 )
               )

               (princ
                 "\nMechanical-Viewport ist groesser als die FPVIEWSET-Maximalflaeche."
               )

               (princ
                 (strcat
                   "\nViewport: "
                   (rtos vpBreite 2 2)
                   " x "
                   (rtos vpHoehe 2 2)
                   " mm"
                 )
               )

               (princ
                 (strcat
                   "\nMaximal: "
                   (rtos maxBreite 2 2)
                   " x "
                   (rtos maxHoehe 2 2)
                   " mm"
                 )
               )

               nil
              )


              ;; ===============================================
              ;; VIEWPORT PASST
              ;; ===============================================

              (T

               (setq istErsteSeite
                 (=
                   *FPVIEW-INDEX*
                   0
                 )
               )

               (setq positionsErgebnis T)


               ;; =============================================
               ;; LAYOUT2 ALS REFERENZ UEBERNEHMEN
               ;; =============================================

               (if istErsteSeite

                 (progn

                   (setq vpCenter
                     (vl-catch-all-apply
                       'vla-get-Center
                       (list vp)
                     )
                   )

                   (if
                     (vl-catch-all-error-p vpCenter)

                     (progn
                       (princ
                         "\nMittelpunkt des Layout2-Viewports konnte nicht gelesen werden."
                       )

                       (setq positionsErgebnis nil)
                     )

                     (progn

                       (setq centerListe
                         (FPVIEW-VARIANT-PUNKT-LISTE
                           vpCenter
                         )
                       )

                       (if
                         (or
                           (null centerListe)
                           (< (length centerListe) 2)
                         )

                         (progn
                           (princ
                             "\nMittelpunkt des Layout2-Viewports besitzt kein gueltiges Punktformat."
                           )

                           (setq positionsErgebnis nil)
                         )

                         (progn

                           (setq *FPVIEW-REF-CENTER*
                             (list
                               (car centerListe)
                               (cadr centerListe)
                               0.0
                             )
                           )

                           (princ "\n")
                           (princ
                             "\nLayout2 wurde als Referenzseite uebernommen."
                           )

                           (princ
                             (strcat
                               "\nReferenzmittelpunkt: "
                               (rtos
                                 (car *FPVIEW-REF-CENTER*)
                                 2
                                 2
                               )
                               " / "
                               (rtos
                                 (cadr *FPVIEW-REF-CENTER*)
                                 2
                                 2
                               )
                             )
                           )
                         )
                       )
                     )
                   )
                 )


                 ;; ===========================================
                 ;; FOLGESEITEN AUF REFERENZMITTELPUNKT SETZEN
                 ;; ===========================================

                 (progn

                   (if
                     (not *FPVIEW-REF-CENTER*)

                     (progn
                       (princ
                         "\nKein Referenzmittelpunkt von Layout2 vorhanden."
                       )

                       (setq positionsErgebnis nil)
                     )

                     (progn

                       ;; Viewport kurz entsperren.

                       (vl-catch-all-apply
                         'vla-put-DisplayLocked
                         (list
                           vp
                           :vlax-false
                         )
                       )

                       ;; Nur Mittelpunkt setzen.
                       ;; Breite und Hoehe bleiben unveraendert.

                       (setq positionsErgebnis
                         (vl-catch-all-apply
                           'vla-put-Center
                           (list
                             vp
                             (vlax-3d-point
                               *FPVIEW-REF-CENTER*
                             )
                           )
                         )
                       )

                       (if
                         (vl-catch-all-error-p
                           positionsErgebnis
                         )

                         (progn
                           (princ
                             "\nReferenzmittelpunkt konnte nicht auf den Folgeviewport uebertragen werden."
                           )

                           (setq positionsErgebnis nil)
                         )

                         (progn
                           (setq positionsErgebnis T)

                           (princ
                             (strcat
                               "\n"
                               *FPVIEW-AKT-LAYOUT*
                               " auf den Referenzmittelpunkt von Layout2 gesetzt."
                             )
                           )
                         )
                       )
                     )
                   )
                 )
               )


               ;; Nur bei erfolgreicher Positionierung fortfahren.

               (if
                 (not positionsErgebnis)

                 nil

                 (progn

                   ;; =========================================
                   ;; LAYER AM_VIEWS
                   ;; =========================================

                   (setq layerErgebnis nil)

                   (if
                     (FPVIEW-LAYER-P
                       *FPVIEW-DOC*
                       "AM_VIEWS"
                     )

                     (setq layerErgebnis
                       (vl-catch-all-apply
                         'vla-put-Layer
                         (list
                           vp
                           "AM_VIEWS"
                         )
                       )
                     )

                     (princ
                       "\nHinweis: Layer AM_VIEWS wurde nicht gefunden."
                     )
                   )


                   ;; =========================================
                   ;; VIEWPORT SPERREN
                   ;; =========================================

                   (setq sperrErgebnis
                     (vl-catch-all-apply
                       'vla-put-DisplayLocked
                       (list
                         vp
                         :vlax-true
                       )
                     )
                   )

                   (if
                     (vl-catch-all-error-p sperrErgebnis)

                     (progn
                       (princ
                         "\nViewport konnte nicht gesperrt werden."
                       )

                       nil
                     )

                     (progn

                       (vla-Update vp)

                       (vla-Regen
                         *FPVIEW-DOC*
                         acAllViewports
                       )


                       ;; =====================================
                       ;; CUSTOMSCALE NACHHER PRUEFEN
                       ;; =====================================

                       (setq massstabNachher
                         (vl-catch-all-apply
                           'vla-get-CustomScale
                           (list vp)
                         )
                       )

                       (if
                         (or
                           (vl-catch-all-error-p
                             massstabNachher
                           )

                           (not
                             (equal
                               massstabNachher
                               0.05
                               0.000001
                             )
                           )
                         )

                         (progn
                           (princ
                             "\nCustomScale wurde beim Positionieren veraendert."
                           )

                           nil
                         )

                         (progn

                           (princ
                             (strcat
                               "\nViewportgroesse beibehalten: "
                               (rtos vpBreite 2 2)
                               " x "
                               (rtos vpHoehe 2 2)
                               " mm"
                             )
                           )

                           (princ
                             "\nCustomScale = 0.05"
                           )

                           (princ
                             "\nViewport gesperrt."
                           )

                           T
                         )
                       )
                     )
                   )
                 )
               )
              )
            )
           )
         )
        )
      )
    )
  )
)


;; ============================================================
;; NAECHSTEN DETAILBEREICH VORBEREITEN
;;
;; Layout2:
;;
;; - wird manuell positioniert
;;
;; Folgeseiten:
;;
;; - Zwischenposition ist egal
;; - FPVIEWNEXT setzt den Referenzmittelpunkt
;; ============================================================

(defun FPVIEW-NAECHSTER
  (
    /
    offen
    bereich
    layoutName
    kopie
    cmd
  )

  (if
    (not *FPVIEW-LAEUFT*)

    nil

    (progn

      (setq offen
        (FPVIEW-OFFEN-ANZAHL
          *FPVIEW-DOC*
        )
      )

      (cond

        ;; ----------------------------------------------------
        ;; Offene Skalierbereiche verhindern naechsten Schritt
        ;; ----------------------------------------------------

        ((> offen 0)

         (FPVIEW-STOPP
           (strcat
             "Vor dem naechsten Bereich sind "
             (itoa offen)
             " Bereiche unzugeordnet."
           )
         )
        )


        ;; ----------------------------------------------------
        ;; Alle Seiten abgeschlossen
        ;; ----------------------------------------------------

        ((>=
           *FPVIEW-INDEX*
           (length *FPVIEW-BEREICHE*)
         )

         (FPVIEW-LINIE)

         (princ
           "\nFPVIEW HORIZONTAL ERFOLGREICH ABGESCHLOSSEN"
         )

         (FPVIEW-LINIE)

         (princ
           (strcat
             "\nErzeugte Detailansichten: "
             (itoa
               (length *FPVIEW-BEREICHE*)
             )
           )
         )

         (FPVIEW-RESET)

         T
        )


        ;; ----------------------------------------------------
        ;; Naechsten Bereich erzeugen
        ;; ----------------------------------------------------

        (T

         (setq bereich
           (nth
             *FPVIEW-INDEX*
             *FPVIEW-BEREICHE*
           )
         )

         (setq layoutName
           (nth
             *FPVIEW-INDEX*
             *FPVIEW-LAYOUTS*
           )
         )

         (setq kopie
           (FPVIEW-KOPIE-ERZEUGEN
             *FPVIEW-MASTER*
             (car bereich)
             (cadr bereich)
           )
         )

         (if
           (not kopie)

           (FPVIEW-STOPP
             "Skalierbereich konnte nicht erzeugt werden."
           )

           (progn

             (setq *FPVIEW-AKT-KOPIE*
               kopie
             )

             (setq offen
               (FPVIEW-OFFEN-ANZAHL
                 *FPVIEW-DOC*
               )
             )

             (if
               (/= offen 1)

               (progn

                 (vl-catch-all-apply
                   'vla-Delete
                   (list kopie)
                 )

                 (setq *FPVIEW-AKT-KOPIE* nil)

                 (FPVIEW-STOPP
                   (strcat
                     "Nach der Kopie wurden "
                     (itoa offen)
                     " statt genau 1 offene Bereiche gefunden."
                   )
                 )
               )

               (progn

                 (setq *FPVIEW-AKT-LAYOUT*
                   layoutName
                 )

                 (setvar
                   "TILEMODE"
                   0
                 )

                 (if
                   (> (getvar "CVPORT") 1)

                   (command
                     "_.PSPACE"
                   )
                 )

                 (setvar
                   "CTAB"
                   layoutName
                 )

                 (vla-Regen
                   *FPVIEW-DOC*
                   acAllViewports
                 )


                 ;; Vorhandene Viewports merken.

                 (setq *FPVIEW-ALTE-VPS*
                   (FPVIEW-VP-HANDLES
                     *FPVIEW-DOC*
                     layoutName
                   )
                 )


                 ;; ===========================================
                 ;; BEDIENHINWEIS
                 ;; ===========================================

                 (princ "\n")
                 (princ "\n==============================")

                 (princ
                   (strcat
                     "\nFPVIEW "
                     (itoa
                       (1+ *FPVIEW-INDEX*)
                     )
                     " / "
                     (itoa
                       (length *FPVIEW-BEREICHE*)
                     )
                   )
                 )

                 (princ "\n==============================")

                 (princ
                   (strcat
                     "\nZiel-Layout: "
                     layoutName
                   )
                 )


                 (if
                   (= *FPVIEW-INDEX* 0)

                   (progn

                     (princ
                       "\nERSTE DETAILSEITE:"
                     )

                     (princ
                       "\nAnsicht mit der Maus sauber auf Layout2 positionieren."
                     )

                     (princ
                       "\nMechanical-Platzierung vollstaendig abschliessen."
                     )

                     (princ
                       "\nDanach FPVIEWNEXT starten."
                     )
                   )

                   (progn

                     (princ
                       "\nFOLGESEITE:"
                     )

                     (princ
                       "\nMechanical-Platzierung abschliessen."
                     )

                     (princ
                       "\nDie Zwischenposition ist egal."
                     )

                     (princ
                       "\nFPVIEWNEXT uebernimmt den Mittelpunkt von Layout2."
                     )
                   )
                 )


                 ;; ===========================================
                 ;; AMVPORTAUTO STARTEN
                 ;;
                 ;; Kein Zielpunkt wird vorgegeben.
                 ;;
                 ;; Layout2 wird manuell richtig positioniert.
                 ;; Bei den Folgeseiten korrigiert FPVIEWNEXT
                 ;; den Mittelpunkt.
                 ;; ===========================================

                 (setq cmd
                   "AMVPORTAUTO "
                 )

                 (vla-SendCommand
                   *FPVIEW-DOC*
                   cmd
                 )

                 T
               )
             )
           )
         )
        )
      )
    )
  )
)


;; ============================================================
;; LADEMELDUNG DES UPDATES
;; ============================================================

(princ "\n")
(princ
  "\nFPVIEW-Update geladen:"
)
(princ
  "\nLayout2 manuell positionieren, Folgeseiten automatisch zentrieren."
)
(princ)