(vl-load-com)

(defun c:FPAMVTEST
  (
    /
    acadObjekt
    dokument
  )

  (setq acadObjekt
    (vlax-get-acad-object)
  )

  (setq dokument
    (vla-get-ActiveDocument acadObjekt)
  )

  (princ "\nAMVPORTAUTO wird ueber SendCommand gestartet...")

  (vla-SendCommand
    dokument
    "AMVPORTAUTO "
  )

  (princ)
)

(princ "\nFPAMVTEST wurde geladen.")
(princ)