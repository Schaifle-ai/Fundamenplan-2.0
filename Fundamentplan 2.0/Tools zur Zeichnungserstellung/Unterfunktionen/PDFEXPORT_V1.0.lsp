;;; ================================================================
;;; PDFEXPORT.LSP - AutoCAD Mechanical 2025
;;;
;;; PDFEXPORTSET
;;;   Speichert den Pfad einer DWG/DWT/DXF-Vorlage im AutoCAD-Profil.
;;;
;;; PDFEXPORT
;;;   Publiziert alle Papierlayouts der aktuellen DWG in eine PDF.
;;;   Die Seiteneinrichtung "Fundamentplan" wird direkt aus der
;;;   externen Vorlage referenziert.
;;;
;;;   PDF-Layerinformationen:
;;;   IncludeLayer=TRUE
;;;
;;; WICHTIG:
;;;   - Kein PSETUPIN
;;;   - Kein SAVE/QSAVE
;;;   - Keine Aenderung an Layouts oder PlotConfigurations
;;;   - Kein Loeschen/Importieren einer Seiteneinrichtung in der DWG
;;;   - Die aktuelle DWG kann schreibgeschuetzt geoeffnet sein
;;; ================================================================

(vl-load-com)

(setq PDFEXPORT:*PageSetupName* "Fundamentplan")
(setq PDFEXPORT:*EnvName* "PDFEXPORT_TEMPLATE_PATH")


(defun PDFEXPORT:GetTemplatePath (/ value)
  (setq value (getenv PDFEXPORT:*EnvName*))
  (if (and value (/= value "")) value nil)
)


(defun PDFEXPORT:SetTemplatePath (value)
  ;; Schreibt nur ins AutoCAD-Profil, nicht in die DWG.
  (setenv PDFEXPORT:*EnvName* value)
)


(defun PDFEXPORT:GetLayouts (doc / result layoutObj)
  ;; Nur lesender Zugriff auf die Layoutsammlung.
  (setq result '())

  (vlax-for layoutObj (vla-get-Layouts doc)
    (if (= (vla-get-ModelType layoutObj) :vlax-false)
      (setq result (cons layoutObj result))
    )
  )

  (vl-sort
    result
    '(lambda (a b)
       (< (vla-get-TabOrder a)
          (vla-get-TabOrder b))
     )
  )
)


(defun PDFEXPORT:WriteLine (fileHandle text)
  (write-line text fileHandle)
)


;;; ================================================================
;;; DSD ERZEUGEN
;;; ================================================================

(defun PDFEXPORT:CreateDSD
  (doc layouts templatePath dsdFile pdfFile setupName
   / fileHandle dwgFullPath drawingBase layoutObj
     layoutName sheetNo setupRef)

  (setq dwgFullPath
    (strcat
      (vla-get-Path doc)
      "\\"
      (vla-get-Name doc)
    )
  )

  (setq drawingBase
    (vl-filename-base
      (vla-get-Name doc)
    )
  )

  ;; Externe Seiteneinrichtung: Name|Quelldatei
  ;; Dadurch ist kein Import in die aktuelle DWG erforderlich.
  (setq setupRef
    (strcat
      setupName
      "|"
      templatePath
    )
  )

  (setq fileHandle
    (open dsdFile "w")
  )

  (if
    (not fileHandle)

    nil

    (progn

      ;; ------------------------------------------------------------
      ;; DSD-Version
      ;; ------------------------------------------------------------

      (PDFEXPORT:WriteLine fileHandle "[DWF6Version]")
      (PDFEXPORT:WriteLine fileHandle "Ver=1")

      ;; Von AutoCAD Mechanical 2025 erzeugte DSD
      (PDFEXPORT:WriteLine fileHandle "[DWF6MinorVersion]")
      (PDFEXPORT:WriteLine fileHandle "MinorVer=1")


      ;; ------------------------------------------------------------
      ;; Layouts
      ;; ------------------------------------------------------------

      (setq sheetNo 1)

      (foreach layoutObj layouts

        (setq layoutName
          (vla-get-Name layoutObj)
        )

        (PDFEXPORT:WriteLine
          fileHandle
          (strcat
            "[DWF6Sheet:"
            drawingBase
            "-"
            layoutName
            "]"
          )
        )

        (PDFEXPORT:WriteLine
          fileHandle
          (strcat
            "DWG="
            dwgFullPath
          )
        )

        (PDFEXPORT:WriteLine
          fileHandle
          (strcat
            "Layout="
            layoutName
          )
        )

        (PDFEXPORT:WriteLine
          fileHandle
          (strcat
            "Setup="
            setupRef
          )
        )

        (PDFEXPORT:WriteLine
          fileHandle
          (strcat
            "OriginalSheetPath="
            dwgFullPath
          )
        )

        (PDFEXPORT:WriteLine
          fileHandle
          "Has Plot Port=0"
        )

        (PDFEXPORT:WriteLine
          fileHandle
          "Has3DDWF=0"
        )

        (setq sheetNo
          (1+ sheetNo)
        )
      )


      ;; ------------------------------------------------------------
      ;; Ausgabeziel
      ;; ------------------------------------------------------------

      (PDFEXPORT:WriteLine
        fileHandle
        "[Target]"
      )

      ;; Type=6 = PDF
      (PDFEXPORT:WriteLine
        fileHandle
        "Type=6"
      )

      (PDFEXPORT:WriteLine
        fileHandle
        (strcat
          "DWF="
          pdfFile
        )
      )

      (PDFEXPORT:WriteLine
        fileHandle
        (strcat
          "OUT="
          (vl-filename-directory pdfFile)
          "\\"
        )
      )

      (PDFEXPORT:WriteLine
        fileHandle
        "PWD="
      )


      ;; ------------------------------------------------------------
      ;; PDF-Optionen
      ;; ------------------------------------------------------------
      ;;
      ;; Dieser Block entspricht der von AutoCAD erzeugten DSD.
      ;; KEIN LayerInfo=TRUE mehr.
      ;; ------------------------------------------------------------

      (PDFEXPORT:WriteLine
        fileHandle
        "[PdfOptions]"
      )

      (PDFEXPORT:WriteLine
        fileHandle
        "IncludeHyperlinks=TRUE"
      )

      (PDFEXPORT:WriteLine
        fileHandle
        "CreateBookmarks=TRUE"
      )

      (PDFEXPORT:WriteLine
        fileHandle
        "CaptureFontsInDrawing=TRUE"
      )

      (PDFEXPORT:WriteLine
        fileHandle
        "ConvertTextToGeometry=FALSE"
      )

      (PDFEXPORT:WriteLine
        fileHandle
        "VectorResolution=1200"
      )

      (PDFEXPORT:WriteLine
        fileHandle
        "RasterResolution=400"
      )


      ;; ------------------------------------------------------------
      ;; AutoCAD Block Data
      ;; ------------------------------------------------------------

      (PDFEXPORT:WriteLine
        fileHandle
        "[AutoCAD Block Data]"
      )

      (PDFEXPORT:WriteLine
        fileHandle
        "IncludeBlockInfo=0"
      )

      (PDFEXPORT:WriteLine
        fileHandle
        "BlockTmplFilePath="
      )


      ;; ------------------------------------------------------------
      ;; SheetSet Properties
      ;; ------------------------------------------------------------
      ;;
      ;; Dieser Bereich orientiert sich jetzt direkt an der von
      ;; AutoCAD Mechanical 2025 erzeugten DSD.
      ;;
      ;; WICHTIG:
      ;; IncludeLayer=TRUE
      ;;
      ;; ------------------------------------------------------------

      (PDFEXPORT:WriteLine
        fileHandle
        "[SheetSet Properties]"
      )

      (PDFEXPORT:WriteLine
        fileHandle
        "IsSheetSet=FALSE"
      )

      (PDFEXPORT:WriteLine
        fileHandle
        "IsHomogeneous=FALSE"
      )

      (PDFEXPORT:WriteLine
        fileHandle
        "SheetSet Name="
      )

      (PDFEXPORT:WriteLine
        fileHandle
        "NoOfCopies=1"
      )

      (PDFEXPORT:WriteLine
        fileHandle
        "PlotStampOn=FALSE"
      )

      (PDFEXPORT:WriteLine
        fileHandle
        "ViewFile=FALSE"
      )

      (PDFEXPORT:WriteLine
        fileHandle
        "JobID=0"
      )

      (PDFEXPORT:WriteLine
        fileHandle
        "SelectionSetName="
      )

      ;; Entspricht deiner von AutoCAD erzeugten DSD.
      (PDFEXPORT:WriteLine
        fileHandle
        "AcadProfile=grob"
      )

      (PDFEXPORT:WriteLine
        fileHandle
        "CategoryName="
      )

      (PDFEXPORT:WriteLine
        fileHandle
        "LogFilePath="
      )


      ;; ============================================================
      ;; ENTSCHEIDENDE LAYER-EINSTELLUNG
      ;; ============================================================

      (PDFEXPORT:WriteLine
        fileHandle
        "IncludeLayer=TRUE"
      )


      ;; ------------------------------------------------------------
      ;; Weitere von AutoCAD erzeugte Publish-Einstellungen
      ;; ------------------------------------------------------------

      (PDFEXPORT:WriteLine
        fileHandle
        "LineMerge=FALSE"
      )

      (PDFEXPORT:WriteLine
        fileHandle
        "CurrentPrecision="
      )

      (PDFEXPORT:WriteLine
        fileHandle
        "PromptForDwfName=TRUE"
      )

      (PDFEXPORT:WriteLine
        fileHandle
        "PwdProtectPublishedDWF=FALSE"
      )

      (PDFEXPORT:WriteLine
        fileHandle
        "PromptForPwd=FALSE"
      )

      (PDFEXPORT:WriteLine
        fileHandle
        "RepublishingMarkups=FALSE"
      )

      (PDFEXPORT:WriteLine
        fileHandle
        "PublishSheetSetMetadata=FALSE"
      )

      (PDFEXPORT:WriteLine
        fileHandle
        "PublishSheetMetadata=FALSE"
      )

      (PDFEXPORT:WriteLine
        fileHandle
        "3DDWFOptions=0 1"
      )


      ;; DSD-Datei schliessen
      (close fileHandle)

      T
    )
  )
)


;;; ================================================================
;;; PDFEXPORTSET
;;; ================================================================

(defun c:PDFEXPORTSET
  (/ oldFileDia currentPath selectedPath extension)

  (vl-load-com)

  (setq oldFileDia
    (getvar "FILEDIA")
  )

  (setvar
    "FILEDIA"
    1
  )

  (setq currentPath
    (PDFEXPORT:GetTemplatePath)
  )

  (if
    (or
      (not currentPath)
      (not (findfile currentPath))
    )
    (setq currentPath
      (getvar "DWGPREFIX")
    )
  )

  (setq selectedPath
    (getfiled
      "Vorlage mit Seiteneinrichtung Fundamentplan waehlen"
      currentPath
      "dwg;dwt;dxf"
      0
    )
  )

  (setvar
    "FILEDIA"
    oldFileDia
  )

  (if
    selectedPath

    (progn

      (setq extension
        (strcase
          (vl-filename-extension selectedPath)
        )
      )

      (if
        (member
          extension
          '(".DWG" ".DWT" ".DXF")
        )

        (progn

          (PDFEXPORT:SetTemplatePath
            selectedPath
          )

          (princ
            (strcat
              "\nPDFEXPORT-Vorlage gespeichert: "
              selectedPath
            )
          )

          (princ
            (strcat
              "\nExterne Seiteneinrichtung: "
              PDFEXPORT:*PageSetupName*
            )
          )

          (princ
            "\nDie aktuelle DWG wurde nicht veraendert."
          )
        )

        (princ
          "\nUngueltiger Dateityp. Bitte DWG, DWT oder DXF waehlen."
        )
      )
    )

    (princ
      "\nPDFEXPORTSET abgebrochen."
    )
  )

  (princ)
)


;;; ================================================================
;;; PDFEXPORT
;;; ================================================================

(defun c:PDFEXPORT
  (/ *error*
     oldError
     oldFileDia
     oldCmdEcho
     oldBackgroundPlot
     acadObj
     doc
     templatePath
     layouts
     drawingPath
     drawingBase
     defaultPdf
     pdfFile
     dsdFile
     publishResult)

  (vl-load-com)

  ;; Nicht "acad" verwenden:
  ;; ACAD kann ein geschuetztes Symbol sein.
  (setq acadObj
    (vlax-get-acad-object)
  )

  (setq doc
    (vla-get-ActiveDocument acadObj)
  )

  (setq oldFileDia
    (getvar "FILEDIA")
  )

  (setq oldCmdEcho
    (getvar "CMDECHO")
  )

  (setq oldBackgroundPlot
    (getvar "BACKGROUNDPLOT")
  )

  (setq oldError
    *error*
  )


  ;; --------------------------------------------------------------
  ;; Fehlerbehandlung
  ;; --------------------------------------------------------------

  (defun *error* (message)

    (if
      (and
        dsdFile
        (findfile dsdFile)
      )
      (vl-file-delete
        dsdFile
      )
    )

    (setvar
      "FILEDIA"
      oldFileDia
    )

    (setvar
      "CMDECHO"
      oldCmdEcho
    )

    (setvar
      "BACKGROUNDPLOT"
      oldBackgroundPlot
    )

    (setq *error*
      oldError
    )

    (if
      (and
        message
        (not
          (member
            message
            '(
              "Function cancelled"
              "quit / exit abort"
             )
          )
        )
      )

      (princ
        (strcat
          "\nFehler bei PDFEXPORT: "
          message
        )
      )
    )

    (princ)
  )


  ;; --------------------------------------------------------------
  ;; Zeichnung / Vorlage pruefen
  ;; --------------------------------------------------------------

  (setq drawingPath
    (vla-get-Path doc)
  )

  (setq templatePath
    (PDFEXPORT:GetTemplatePath)
  )


  (cond

    ;; DWG besitzt noch keinen Dateipfad
    ((= drawingPath "")

      (alert
        (strcat
          "Die DWG besitzt noch keinen Dateipfad."
          "\nPDFEXPORT speichert die DWG absichtlich nicht."
          "\nBitte die DWG einmal manuell speichern."
        )
      )
    )


    ;; Keine Vorlage eingestellt
    ((not templatePath)

      (alert
        "Es ist keine Vorlage eingestellt. Bitte zuerst PDFEXPORTSET ausfuehren."
      )
    )


    ;; Vorlage nicht gefunden
    ((not (findfile templatePath))

      (alert
        (strcat
          "Die gespeicherte Vorlage wurde nicht gefunden:"
          "\n\n"
          templatePath
          "\n\nBitte PDFEXPORTSET erneut ausfuehren."
        )
      )
    )


    ;; ------------------------------------------------------------
    ;; Export
    ;; ------------------------------------------------------------

    (T

      ;; Nur Layoutdaten lesen.
      ;; Keine Konfiguration wird geschrieben.
      (setq layouts
        (PDFEXPORT:GetLayouts doc)
      )

      (if
        (not layouts)

        (alert
          "In der aktuellen DWG wurden keine Papierlayouts gefunden."
        )

        (progn

          (setq drawingBase
            (vl-filename-base
              (vla-get-Name doc)
            )
          )

          (setq defaultPdf
            (strcat
              drawingPath
              "\\"
              drawingBase
              ".pdf"
            )
          )


          ;; ------------------------------------------------------
          ;; PDF-Datei auswaehlen
          ;; ------------------------------------------------------

          (setvar
            "FILEDIA"
            1
          )

          (setq pdfFile
            (getfiled
              "Mehrseitige PDF speichern unter"
              defaultPdf
              "pdf"
              1
            )
          )


          (if
            pdfFile

            (progn

              ;; .PDF sicherstellen
              (if
                (/=
                  (strcase
                    (vl-filename-extension pdfFile)
                  )
                  ".PDF"
                )

                (setq pdfFile
                  (strcat
                    pdfFile
                    ".pdf"
                  )
                )
              )


              ;; --------------------------------------------------
              ;; Vorhandene PDF ersetzen
              ;; --------------------------------------------------

              (if
                (findfile pdfFile)

                (if
                  (not
                    (vl-file-delete pdfFile)
                  )

                  (progn

                    (alert
                      "Die vorhandene PDF kann nicht ersetzt werden. Bitte die PDF schliessen."
                    )

                    (setq pdfFile nil)
                  )
                )
              )


              ;; --------------------------------------------------
              ;; DSD erzeugen
              ;; --------------------------------------------------

              (if
                pdfFile

                (progn

                  ;; DSD liegt nur im Temp-Ordner,
                  ;; nicht neben der DWG.
                  (setq dsdFile
                    (strcat
                      (getvar "TEMPPREFIX")
                      "PDFEXPORT_"
                      (itoa
                        (getvar "MILLISECS")
                      )
                      ".dsd"
                    )
                  )


                  (if

                    (not
                      (PDFEXPORT:CreateDSD
                        doc
                        layouts
                        templatePath
                        dsdFile
                        pdfFile
                        PDFEXPORT:*PageSetupName*
                      )
                    )


                    ;; DSD konnte nicht erstellt werden
                    (alert
                      "Die temporaere DSD-Datei konnte nicht erstellt werden."
                    )


                    ;; ------------------------------------------------
                    ;; Publizieren
                    ;; ------------------------------------------------

                    (progn

                      (setvar
                        "FILEDIA"
                        0
                      )

                      (setvar
                        "CMDECHO"
                        0
                      )

                      (setvar
                        "BACKGROUNDPLOT"
                        0
                      )


                      (princ
                        (strcat
                          "\nPubliziere "
                          (itoa
                            (length layouts)
                          )
                          " Layout(s) mit externer Seiteneinrichtung \""
                          PDFEXPORT:*PageSetupName*
                          "\" ..."
                        )
                      )


                      (setq publishResult
                        (vl-catch-all-apply
                          'vl-cmdf
                          (list
                            "_.-PUBLISH"
                            dsdFile
                          )
                        )
                      )


                      ;; ------------------------------------------
                      ;; Ergebnis
                      ;; ------------------------------------------

                      (cond

                        ;; PUBLISH-Fehler
                        ((vl-catch-all-error-p publishResult)

                          (alert
                            (strcat
                              "Fehler beim Publizieren:"
                              "\n\n"
                              (vl-catch-all-error-message
                                publishResult
                              )
                            )
                          )
                        )


                        ;; PDF vorhanden
                        ((findfile pdfFile)

                          (princ
                            (strcat
                              "\nPDF erfolgreich erstellt: "
                              pdfFile
                            )
                          )

                          (alert
                            (strcat
                              "PDF erfolgreich erstellt."
                              "\n\n"
                              pdfFile
                              "\n\nPDF-Layerinformationen: IncludeLayer=TRUE"
                              "\n\nDie DWG und ihre SAP-Seiteneinstellungen wurden nicht veraendert."
                            )
                          )
                        )


                        ;; PDF nicht gefunden
                        (T

                          (alert
                            (strcat
                              "PUBLISH wurde ausgefuehrt, aber die PDF wurde nicht gefunden."
                              "\nBitte das Publish-Protokoll pruefen."
                              "\nMoegliche Ursache: Fundamentplan ist in der Vorlage nicht vorhanden."
                            )
                          )
                        )
                      )
                    )
                  )
                )
              )
            )

            (princ
              "\nPDFEXPORT abgebrochen."
            )
          )
        )
      )
    )
  )


  ;; ==============================================================
  ;; Aufraeumen
  ;; ==============================================================

  (if
    (and
      dsdFile
      (findfile dsdFile)
    )

    (vl-file-delete
      dsdFile
    )
  )

  (setvar
    "FILEDIA"
    oldFileDia
  )

  (setvar
    "CMDECHO"
    oldCmdEcho
  )

  (setvar
    "BACKGROUNDPLOT"
    oldBackgroundPlot
  )

  (setq *error*
    oldError
  )

  (princ)
)


;;; ================================================================
;;; Programm geladen
;;; ================================================================

(princ
  "\nPDFEXPORT geladen. Befehle: PDFEXPORTSET und PDFEXPORT"
)

(princ)