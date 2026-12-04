(vl-load-com)

;; ============================================================
;; FPAMVPOINTTEST
;;
;; Isolierter Test:
;;
;; - aktuelles Layout bleibt Ziel
;; - AMVPORTAUTO wird ueber SendCommand gestartet
;; - Zielpunkt wird automatisch uebergeben
;;
;; Voraussetzung:
;; Es existiert GENAU EIN noch nicht zugeordneter
;; Mechanical-Skalierbereich.
;;
;; Fuer diesen Test wird der bereits bekannte Zielpunkt aus
;; deinem erfolgreichen FPVIEWSET verwendet:
;;
;; X = 479.261
;; Y = 420.492
;;
;; Spaeter wird der Punkt wieder direkt aus FPVIEWSET gelesen.
;; ============================================================

(defun c:FPAMVPOINTTEST
  (
    /
    acadObjekt
    dokument
    zielX
    zielY
    befehlText
  )

  (vl-load-com)

  ;; WICHTIG:
  ;; Nicht "acad" verwenden.
  ;; ACAD ist in deinem Mechanical geschuetzt.

  (setq acadObjekt
    (vlax-get-acad-object)
  )

  (setq dokument
    (vla-get-ActiveDocument
      acadObjekt
    )
  )

  ;; Bekannter FPVIEWSET-Mittelpunkt

  (setq zielX 479.261)
  (setq zielY 420.492)

  ;; ----------------------------------------------------------
  ;; SendCommand-String erzeugen
  ;;
  ;; Entspricht:
  ;;
  ;; AMVPORTAUTO
  ;; 479.261,420.492
  ;;
  ;; Leerzeichen am Ende ist wichtig.
  ;; ----------------------------------------------------------

  (setq befehlText

    (strcat

      "AMVPORTAUTO "

      (rtos
        zielX
        2
        6
      )

      ","

      (rtos
        zielY
        2
        6
      )

      " "
    )
  )

  (princ "\n")
  (princ "\n==============================")
  (princ "\n      FPAMVPOINTTEST")
  (princ "\n==============================")

  (princ
    (strcat
      "\nAktuelles Layout: "
      (getvar "CTAB")
    )
  )

  (princ
    (strcat
      "\nZielpunkt: "
      (rtos zielX 2 3)
      ", "
      (rtos zielY 2 3)
    )
  )

  (princ
    "\nAMVPORTAUTO wird ueber SendCommand gestartet..."
  )

  ;; ----------------------------------------------------------
  ;; Mechanical-Befehl in die echte Befehlszeile schicken
  ;; ----------------------------------------------------------

  (vla-SendCommand
    dokument
    befehlText
  )

  (princ)
)

(princ
  "\nFPAMVPOINTTEST wurde geladen."
)

(princ)