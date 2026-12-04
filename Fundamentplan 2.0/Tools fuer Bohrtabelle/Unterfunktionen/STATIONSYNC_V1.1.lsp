(vl-load-com)

;; ============================================================
;; STATIONSYNC V1.0
;;
;; Zweck:
;;   Weist gefilterten Bohrpunkten eine Stationsbezeichnung zu
;;   oder aendert eine bereits vorhandene Stationsbezeichnung.
;;
;; Filter:
;;   1 = BEZEICHNUNG
;;   2 = STATIONSBEZEICHNUNG
;;
;; Filterwert:
;;   0 = ALLE mit befuelltem Filterattribut
;;
;; Unterstuetzt:
;;   - direkte Bohrpunktbloecke
;;   - direkt verschachtelte Blockreferenzen in der ersten
;;     Ebene ausgewaehlter FP-GM*-Bloecke
;;
;; Zusatzfunktion:
;;   Auf Wunsch werden in ausgewaehlten FP-GM*-Bloecken
;;   zusaetzlich diese zwei Beschriftungsbloecke aktualisiert:
;;
;;   1. center of station
;;   2. Stationsbezeichnung
;;
;;   Bei beiden wird ausschliesslich das Attribut
;;   STATIONSBEZEICHNUNG geaendert.
;;
;; Sicherheitsregeln:
;;   - Kein ATTSYNC
;;   - Keine Rekursion
;;   - Nur erste FP-GM-Ebene
;;   - Nur STATIONSBEZEICHNUNG wird geaendert
;;   - POS bleibt unveraendert
;;   - BEZEICHNUNG bleibt unveraendert
;;   - X/Y/Z und Blockgeometrie bleiben unveraendert
;; ============================================================


;; ============================================================
;; TEXTFUNKTIONEN
;; ============================================================

(defun STS:Trim (wert)
  (if wert
    (vl-string-trim " \t\r\n" wert)
    ""
  )
)


(defun STS:TextGleich-P (wert1 wert2)
  (=
    (strcase
      (STS:Trim wert1)
    )
    (strcase
      (STS:Trim wert2)
    )
  )
)


;; ============================================================
;; ROBUSTE ZAHLENAUSWAHL
;; ============================================================

(defun STS:GetInteger
       (meldung minimum maximum / eingabe fertig)

  (setq eingabe nil
        fertig  nil
  )

  (while
    (not fertig)

    (setq eingabe
      (getint meldung)
    )

    (cond

      ((null eingabe)
       (princ
         "\nEingabe erforderlich."
       )
      )

      ((or
         (< eingabe minimum)
         (> eingabe maximum)
       )

       (princ
         (strcat
           "\nBitte eine Zahl von "
           (itoa minimum)
           " bis "
           (itoa maximum)
           " eingeben."
         )
       )
      )

      (T
       (setq fertig T)
      )
    )
  )

  eingabe
)


;; ============================================================
;; BLOCKFUNKTIONEN
;; ============================================================

(defun STS:BlockReference-P (obj)
  (and
    obj
    (=
      (vla-get-ObjectName obj)
      "AcDbBlockReference"
    )
  )
)


(defun STS:GetBlockName
       (obj / ergebnis blockName)

  (setq blockName nil)

  (if obj
    (progn

      (if
        (vlax-property-available-p
          obj
          'EffectiveName
        )

        (setq ergebnis
          (vl-catch-all-apply
            'vla-get-EffectiveName
            (list obj)
          )
        )

        (setq ergebnis
          (vl-catch-all-apply
            'vla-get-Name
            (list obj)
          )
        )
      )

      (if
        (not
          (vl-catch-all-error-p ergebnis)
        )

        (setq blockName ergebnis)
      )
    )
  )

  blockName
)


(defun STS:IsFpGmBlock
       (obj / blockName)

  (setq blockName
    (STS:GetBlockName obj)
  )

  (and
    blockName
    (wcmatch
      (strcase blockName)
      "FP-GM*"
    )
  )
)


(defun STS:IsTextBlock-P
       (obj / blockName nameGross)

  (setq blockName
    (STS:GetBlockName obj)
  )

  (if blockName
    (setq nameGross
      (strcase
        (STS:Trim blockName)
      )
    )
  )

  (or
    (= nameGross "CENTER OF STATION")
    (= nameGross "STATIONSBEZEICHNUNG")
  )
)


;; ============================================================
;; HANDLE UND EINDEUTIGKEIT
;; ============================================================

(defun STS:GetHandle
       (obj / ergebnis)

  (setq ergebnis
    (vl-catch-all-apply
      'vla-get-Handle
      (list obj)
    )
  )

  (if
    (vl-catch-all-error-p ergebnis)
    nil
    ergebnis
  )
)


(defun STS:ObjectInList-P
       (obj objektListe / handle vorhanden eintrag andererHandle)

  (setq handle
    (STS:GetHandle obj)
  )

  (setq vorhanden nil)

  (if handle
    (foreach eintrag objektListe

      (setq andererHandle
        (STS:GetHandle eintrag)
      )

      (if
        (and
          andererHandle
          (= handle andererHandle)
        )

        (setq vorhanden T)
      )
    )
  )

  vorhanden
)


(defun STS:AddObjectUnique
       (obj objektListe)

  (if
    (and
      obj
      (not
        (STS:ObjectInList-P
          obj
          objektListe
        )
      )
    )

    (append
      objektListe
      (list obj)
    )

    objektListe
  )
)


;; ============================================================
;; ATTRIBUTE LESEN
;; ============================================================

(defun STS:GetAttributes
       (obj / ergebnis)

  (setq ergebnis nil)

  (if
    (and
      (STS:BlockReference-P obj)
      (=
        :vlax-true
        (vla-get-HasAttributes obj)
      )
    )

    (setq ergebnis
      (vl-catch-all-apply
        'vlax-invoke
        (list
          obj
          'GetAttributes
        )
      )
    )
  )

  (if
    (or
      (null ergebnis)
      (vl-catch-all-error-p ergebnis)
    )

    nil
    ergebnis
  )
)


(defun STS:GetAttributeObject
       (obj gesuchterTag / atts att tag treffer)

  (setq treffer nil)
  (setq atts
    (STS:GetAttributes obj)
  )

  (setq gesuchterTag
    (strcase gesuchterTag)
  )

  (if atts
    (foreach att atts

      (setq tag
        (strcase
          (vla-get-TagString att)
        )
      )

      (if
        (= tag gesuchterTag)

        (setq treffer att)
      )
    )
  )

  treffer
)


(defun STS:GetAttributeValue
       (obj gesuchterTag / att)

  (setq att
    (STS:GetAttributeObject
      obj
      gesuchterTag
    )
  )

  (if att
    (vla-get-TextString att)
    nil
  )
)


(defun STS:HasStationAttribute-P (obj)
  (if
    (STS:GetAttributeObject
      obj
      "STATIONSBEZEICHNUNG"
    )
    T
    nil
  )
)


;; ============================================================
;; STATIONSBEZEICHNUNG SETZEN
;;
;; Rueckgabe:
;;   1 = erfolgreich
;;   0 = nicht geaendert
;; ============================================================

(defun STS:SetStationAttribute
       (obj wert / att ergebnis)

  (setq att
    (STS:GetAttributeObject
      obj
      "STATIONSBEZEICHNUNG"
    )
  )

  (if att

    (progn
      (setq ergebnis
        (vl-catch-all-apply
          'vla-put-TextString
          (list
            att
            wert
          )
        )
      )

      (if
        (vl-catch-all-error-p ergebnis)

        0

        (progn
          (vla-Update att)
          (vla-Update obj)
          1
        )
      )
    )

    0
  )
)


;; ============================================================
;; EINDEUTIGE FILTERWERTE
;; ============================================================

(defun STS:ValueExists-P
       (wert liste / vorhanden eintrag)

  (setq vorhanden nil)

  (foreach eintrag liste
    (if
      (STS:TextGleich-P
        wert
        eintrag
      )
      (setq vorhanden T)
    )
  )

  vorhanden
)


(defun STS:AddUniqueValue
       (wert liste)

  (setq wert
    (STS:Trim wert)
  )

  (if
    (and
      (/= wert "")
      (not
        (STS:ValueExists-P
          wert
          liste
        )
      )
    )

    (append
      liste
      (list wert)
    )

    liste
  )
)


(defun STS:SortValues (liste)
  (vl-sort
    liste
    '(lambda (a b)
       (<
         (strcase a)
         (strcase b)
       )
     )
  )
)


;; ============================================================
;; BLOCKDEFINITION EINES FP-GM OEFFNEN
;; ============================================================

(defun STS:GetBlockDefinition
       (doc blockObj / blocks blockName blockDef)

  (setq blockDef nil)

  (if
    (and
      blockObj
      (STS:IsFpGmBlock blockObj)
    )

    (progn
      (setq blockName
        (STS:GetBlockName blockObj)
      )

      (setq blocks
        (vla-get-Blocks doc)
      )

      (setq blockDef
        (vl-catch-all-apply
          'vla-Item
          (list
            blocks
            blockName
          )
        )
      )

      (if
        (vl-catch-all-error-p blockDef)

        (setq blockDef nil)

        (if
          (or
            (=
              :vlax-true
              (vla-get-IsLayout blockDef)
            )
            (=
              :vlax-true
              (vla-get-IsXRef blockDef)
            )
          )

          (setq blockDef nil)
        )
      )
    )
  )

  blockDef
)


;; ============================================================
;; ERSTE FP-GM-EBENE ALS BOHRPUNKT-KANDIDATEN SAMMELN
;;
;; Die beiden festen Textbloecke werden hier bewusst NICHT in
;; die normale Filterliste aufgenommen.
;; ============================================================

(defun STS:GetFpGmFirstLevelCandidates
       (doc fpObj kandidaten
        / blockDef element)

  (setq blockDef
    (STS:GetBlockDefinition
      doc
      fpObj
    )
  )

  (if blockDef
    (vlax-for element blockDef

      (if
        (and
          (STS:BlockReference-P element)
          (not
            (STS:IsTextBlock-P element)
          )
        )

        (setq kandidaten
          (STS:AddObjectUnique
            element
            kandidaten
          )
        )
      )
    )
  )

  kandidaten
)


;; ============================================================
;; FP-GM-TEXTBLOECKE AKTUALISIEREN
;;
;; Es werden ausschliesslich diese Blocknamen bearbeitet:
;;
;;   CENTER OF STATION
;;   STATIONSBEZEICHNUNG
;;
;; Keine Rekursion, nur erste Ebene.
;;
;; Rueckgabe:
;;   Anzahl aktualisierter Textattribute
;; ============================================================

(defun STS:UpdateFpGmTextBlocks
       (doc fpObj neuerWert
        / blockDef element anzahl)

  (setq anzahl 0)

  (setq blockDef
    (STS:GetBlockDefinition
      doc
      fpObj
    )
  )

  (if blockDef
    (vlax-for element blockDef

      (if
        (and
          (STS:BlockReference-P element)
          (STS:IsTextBlock-P element)
        )

        (setq anzahl
          (+
            anzahl
            (STS:SetStationAttribute
              element
              neuerWert
            )
          )
        )
      )
    )
  )

  anzahl
)


;; ============================================================
;; AUSWAHL AUSWERTEN
;;
;; Rueckgabe:
;;
;; (
;;   Kandidaten
;;   ausgewaehlte FP-GM-Referenzen
;; )
;; ============================================================

(defun STS:GetSelectionData
       (doc ss / kandidaten fpListe index ent obj)

  (setq kandidaten nil)
  (setq fpListe    nil)
  (setq index      0)

  (while
    (< index (sslength ss))

    (setq ent
      (ssname ss index)
    )

    (setq obj
      (vlax-ename->vla-object ent)
    )

    (if
      (STS:BlockReference-P obj)

      (progn

        ;; Direkte Blockreferenz als Kandidat aufnehmen,
        ;; sofern es nicht einer der festen Textbloecke ist.

        (if
          (not
            (STS:IsTextBlock-P obj)
          )

          (setq kandidaten
            (STS:AddObjectUnique
              obj
              kandidaten
            )
          )
        )


        ;; FP-GM gesondert merken und erste Ebene untersuchen.

        (if
          (STS:IsFpGmBlock obj)

          (progn
            (setq fpListe
              (STS:AddObjectUnique
                obj
                fpListe
              )
            )

            (setq kandidaten
              (STS:GetFpGmFirstLevelCandidates
                doc
                obj
                kandidaten
              )
            )
          )
        )
      )
    )

    (setq index
      (1+ index)
    )
  )

  (list
    kandidaten
    fpListe
  )
)


;; ============================================================
;; FILTERWERTE SAMMELN
;; ============================================================

(defun STS:CollectFilterValues
       (kandidaten filterTag / werte obj wert)

  (setq werte nil)

  (foreach obj kandidaten

    ;; Nur Bloecke, die tatsaechlich das Zielattribut besitzen.

    (if
      (STS:HasStationAttribute-P obj)

      (progn
        (setq wert
          (STS:GetAttributeValue
            obj
            filterTag
          )
        )

        (if
          (and
            wert
            (/= (STS:Trim wert) "")
          )

          (setq werte
            (STS:AddUniqueValue
              wert
              werte
            )
          )
        )
      )
    )
  )

  (STS:SortValues werte)
)


;; ============================================================
;; FILTERWERTE AUSGEBEN
;; ============================================================

(defun STS:PrintFilterValues
       (werte / nummer wert)

  (setq nummer 1)

  (princ "\n")
  (princ "\n0 = ALLE")

  (foreach wert werte

    (princ
      (strcat
        "\n"
        (itoa nummer)
        " = "
        wert
      )
    )

    (setq nummer
      (1+ nummer)
    )
  )

  (princ)
)


;; ============================================================
;; KANDIDATEN FILTERN
;; ============================================================

(defun STS:FilterCandidates
       (kandidaten filterTag filterWert alleP
        / ergebnis obj wert)

  (setq ergebnis nil)

  (foreach obj kandidaten

    (if
      (STS:HasStationAttribute-P obj)

      (progn
        (setq wert
          (STS:GetAttributeValue
            obj
            filterTag
          )
        )

        (if
          (and
            wert
            (/= (STS:Trim wert) "")
            (or
              alleP
              (STS:TextGleich-P
                wert
                filterWert
              )
            )
          )

          (setq ergebnis
            (append
              ergebnis
              (list obj)
            )
          )
        )
      )
    )
  )

  ergebnis
)


;; ============================================================
;; HAUPTBEFEHL
;; ============================================================

(defun c:STATIONSYNC
       (
        /
        *error*
        doc
        undoOffen

        ss
        auswahlDaten
        kandidaten
        fpListe

        filterAuswahl
        filterTag
        filterWerte
        wertAuswahl
        filterWert
        alleP
        gefilterteKandidaten

        neuerWert
        texteWahl

        obj
        fpObj
        ergebnis

        bohrpunkteGeaendert
        texteGeaendert
       )

  (vl-load-com)

  (setq doc
    (vla-get-ActiveDocument
      (vlax-get-acad-object)
    )
  )

  (setq undoOffen nil)


  ;; ----------------------------------------------------------
  ;; Fehlerbehandlung
  ;; ----------------------------------------------------------

  (defun *error* (meldung)

    (if undoOffen
      (progn
        (vl-catch-all-apply
          'vla-EndUndoMark
          (list doc)
        )

        (setq undoOffen nil)
      )
    )

    (if
      (and
        meldung
        (not
          (member
            (strcase meldung)
            '(
              "FUNCTION CANCELLED"
              "QUIT / EXIT ABORT"
             )
          )
        )
      )

      (princ
        (strcat
          "\nFehler in STATIONSYNC: "
          meldung
        )
      )
    )

    (princ)
  )


  ;; ----------------------------------------------------------
  ;; Kopf
  ;; ----------------------------------------------------------

  (princ "\n")
  (princ "\n========================================")
  (princ "\n            STATIONSYNC V1.0")
  (princ "\n========================================")
  (princ "\nFiltert Bohrpunkte und setzt STATIONSBEZEICHNUNG.")
  (princ "\nOptional werden die zwei FP-GM-Texte aktualisiert.")
  (princ "\nKein ATTSYNC und keine Rekursion.")


  ;; ----------------------------------------------------------
  ;; Auswahl
  ;; ----------------------------------------------------------

  (princ
    "\nBohrpunkte oder FP-GM-Bloecke auswaehlen: "
  )

  (setq ss
    (ssget
      '((0 . "INSERT"))
    )
  )

  (cond

    ((null ss)

     (princ
       "\nKeine Blockreferenzen ausgewaehlt."
     )
    )


    (T

     (setq auswahlDaten
       (STS:GetSelectionData
         doc
         ss
       )
     )

     (setq kandidaten
       (nth 0 auswahlDaten)
     )

     (setq fpListe
       (nth 1 auswahlDaten)
     )


     (cond

       ((null kandidaten)

        (princ
          "\nKeine geeigneten Bohrpunktbloecke gefunden."
        )
       )


       (T

        ;; ====================================================
        ;; FILTER WAEHLEN
        ;; ====================================================

        (princ "\n")
        (princ "\nFiltern nach:")
        (princ "\n1 = BEZEICHNUNG")
        (princ "\n2 = STATIONSBEZEICHNUNG")

        (setq filterAuswahl
          (STS:GetInteger
            "\nAuswahl [1-2]: "
            1
            2
          )
        )

        (setq filterTag
          (if
            (= filterAuswahl 1)
            "BEZEICHNUNG"
            "STATIONSBEZEICHNUNG"
          )
        )


        ;; ====================================================
        ;; FILTERWERTE
        ;; ====================================================

        (setq filterWerte
          (STS:CollectFilterValues
            kandidaten
            filterTag
          )
        )

        (cond

          ((null filterWerte)

           (princ
             (strcat
               "\nKeine befuellten Werte fuer "
               filterTag
               " gefunden."
             )
           )
          )


          (T

           (princ
             (strcat
               "\n\nVorhandene Werte fuer "
               filterTag
               ":"
             )
           )

           (STS:PrintFilterValues
             filterWerte
           )

           (setq wertAuswahl
             (STS:GetInteger
               (strcat
                 "\n"
                 filterTag
                 " auswaehlen [0-"
                 (itoa
                   (length filterWerte)
                 )
                 "]: "
               )
               0
               (length filterWerte)
             )
           )

           (if
             (= wertAuswahl 0)

             (progn
               (setq alleP       T)
               (setq filterWert nil)
             )

             (progn
               (setq alleP nil)

               (setq filterWert
                 (nth
                   (1- wertAuswahl)
                   filterWerte
                 )
               )
             )
           )


           ;; =================================================
           ;; FILTER ANWENDEN
           ;; =================================================

           (setq gefilterteKandidaten
             (STS:FilterCandidates
               kandidaten
               filterTag
               filterWert
               alleP
             )
           )

           (cond

             ((null gefilterteKandidaten)

              (princ
                "\nKeine passenden Bohrpunkte gefunden."
              )
             )


             (T

              (princ
                (strcat
                  "\nGefilterte Bohrpunkte: "
                  (itoa
                    (length gefilterteKandidaten)
                  )
                )
              )


              ;; ===============================================
              ;; NEUE STATIONSBEZEICHNUNG
              ;; ===============================================

              (setq neuerWert
                (getstring
                  T
                  "\nNeue Stationsbezeichnung eingeben: "
                )
              )

              (setq neuerWert
                (STS:Trim neuerWert)
              )

              (cond

                ((= neuerWert "")

                 (princ
                   "\nKeine Stationsbezeichnung eingegeben."
                 )
                )


                (T

                 ;; ============================================
                 ;; FP-GM-TEXTE ABFRAGEN
                 ;; ============================================

                 (princ "\n")
                 (princ "\nTexte im FP-GM ebenfalls aktualisieren?")
                 (princ "\n1 = Ja")
                 (princ "\n2 = Nein")

                 (setq texteWahl
                   (STS:GetInteger
                     "\nAuswahl [1-2]: "
                     1
                     2
                   )
                 )


                 ;; ============================================
                 ;; AENDERUNGEN
                 ;; ============================================

                 (vla-StartUndoMark doc)
                 (setq undoOffen T)

                 (setq bohrpunkteGeaendert 0)
                 (setq texteGeaendert      0)


                 ;; Gefilterte Bohrpunkte aktualisieren.

                 (foreach obj gefilterteKandidaten

                   (setq ergebnis
                     (STS:SetStationAttribute
                       obj
                       neuerWert
                     )
                   )

                   (setq bohrpunkteGeaendert
                     (+
                       bohrpunkteGeaendert
                       ergebnis
                     )
                   )
                 )


                 ;; Optional die beiden festen Textbloecke
                 ;; innerhalb der ausgewaehlten FP-GM-Bloecke
                 ;; aktualisieren.

                 (if
                   (= texteWahl 1)

                   (foreach fpObj fpListe

                     (setq texteGeaendert
                       (+
                         texteGeaendert
                         (STS:UpdateFpGmTextBlocks
                           doc
                           fpObj
                           neuerWert
                         )
                       )
                     )
                   )
                 )


                 ;; ============================================
                 ;; ABSCHLUSS
                 ;; ============================================

                 (vla-EndUndoMark doc)
                 (setq undoOffen nil)

                 (vla-Regen
                   doc
                   acAllViewports
                 )

                 (princ "\n")
                 (princ
                   (strcat
                     "\nStationsbezeichnung \""
                     neuerWert
                     "\" verarbeitet."
                   )
                 )

                 (princ
                   (strcat
                     "\nBohrpunktattribute aktualisiert: "
                     (itoa bohrpunkteGeaendert)
                   )
                 )

                 (if
                   (= texteWahl 1)

                   (progn
                     (princ
                       (strcat
                         "\nFP-GM-Textattribute aktualisiert: "
                         (itoa texteGeaendert)
                       )
                     )

                     (if
                       (null fpListe)

                       (princ
                         "\nHinweis: In der Auswahl war kein FP-GM*-Block enthalten."
                       )
                     )

                     (if
                       (and
                         fpListe
                         (= texteGeaendert 0)
                       )

                       (princ
                         "\nHinweis: Die beiden definierten Textbloecke wurden in der ersten FP-GM-Ebene nicht gefunden."
                       )
                     )
                   )

                   (princ
                     "\nFP-GM-Texte wurden nicht aktualisiert."
                   )
                 )

                 (princ
                   "\nKein ATTSYNC wurde ausgefuehrt."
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

  (princ)
)