;; ============================================================
;; Field Link Manager
;; Command: FLM
;;
;; Features:
;;   - Pick master TEXT / MTEXT / ATTRIB
;;   - TTC-style one-by-one target picking with NENTSEL
;;   - Window / bulk selection
;;   - TEXT / MTEXT destination support
;;   - Block ATTRIB destination support (normal + multiline attributes)
;;   - Optional Attribute TAG filter
;;   - Freeze / remove fields while retaining displayed value
;;
;; Notes:
;;   - Ordinary TEXT / MTEXT nested inside block definitions are
;;     NOT modified by the link tools. This avoids changing every
;;     insertion of the same block definition.
;;   - Xrefs are not modified.
;; ============================================================

(vl-load-com)

(defun c:FLM
  (/ *error*
     acad doc util
     dclFile dclID fp dlgResult
     masterEnt masterObj masterValue masterType
     useText useAttrib tagFilter
     statusText linkCount freezeCount
     FLM:WriteDCL FLM:ShowGUI FLM:ShortText
     FLM:VariantList FLM:GetAttributesList FLM:ObjectID FLM:FieldCode
     FLM:PickMaster FLM:ClearMaster
     FLM:LinkOne FLM:LinkBlock FLM:BulkLink FLM:TTCPickLink
     FLM:GetExtDict FLM:HasField FLM:RemoveFieldDict
     FLM:FreezeOne FLM:FreezeBlock FLM:FreezeSelected)

  (setq acad (vlax-get-acad-object)
        doc  (vla-get-ActiveDocument acad)
        util (vla-get-Utility doc)
        masterEnt nil
        masterObj nil
        masterValue "<none>"
        masterType "-"
        useText "1"
        useAttrib "1"
        tagFilter ""
        statusText "Ready."
        linkCount 0
        freezeCount 0)

  ;; ----------------------------------------------------------
  ;; Error handler
  ;; ----------------------------------------------------------
  (defun *error* (msg)
    (if dclID
      (vl-catch-all-apply 'unload_dialog (list dclID)))
    (if (and dclFile (findfile dclFile))
      (vl-file-delete dclFile))
    (if (and msg
             (not (wcmatch (strcase msg) "*CANCEL*,*QUIT*,*EXIT*")))
      (princ (strcat "\nFLM Error: " msg)))
    (princ))

  ;; ----------------------------------------------------------
  ;; Utility helpers
  ;; ----------------------------------------------------------
  (defun FLM:ShortText (s n)
    (if (and s (> (strlen s) n))
      (strcat (substr s 1 n) "...")
      s))

  (defun FLM:VariantList (x / a)
    (cond
      ((vl-catch-all-error-p x) nil)
      ((= (type x) 'VARIANT)
       (setq a (vl-catch-all-apply 'vlax-variant-value (list x)))
       (if (not (vl-catch-all-error-p a))
         (vl-catch-all-apply 'vlax-safearray->list (list a))))
      (T nil)))

  ;; Robustly return editable AttributeReference objects from a block reference.
  ;; vlax-invoke usually returns a native list, while vla-GetAttributes may
  ;; return a Variant/SafeArray depending on AutoCAD version.
  (defun FLM:GetAttributesList (br / r a)
    (setq r
      (vl-catch-all-apply
        'vlax-invoke
        (list br 'GetAttributes)))
    (cond
      ((vl-catch-all-error-p r) nil)
      ((listp r) r)
      ((= (type r) 'VARIANT)
       (setq a (vl-catch-all-apply 'vlax-variant-value (list r)))
       (cond
         ((vl-catch-all-error-p a) nil)
         ((= (type a) 'SAFEARRAY)
          (vl-catch-all-apply 'vlax-safearray->list (list a)))
         ((listp a) a)
         (T nil)))
      ((= (type r) 'SAFEARRAY)
       (vl-catch-all-apply 'vlax-safearray->list (list r)))
      (T nil)))

  (defun FLM:ObjectID (o / r)
    (setq r
      (vl-catch-all-apply
        'vla-GetObjectIdString
        (list util o :vlax-false)))
    (if (vl-catch-all-error-p r)
      (setq r (vl-princ-to-string (vla-get-ObjectID o))))
    r)

  (defun FLM:FieldCode (o / id)
    (setq id (FLM:ObjectID o))
    (strcat
      "%<\\AcObjProp Object(%<\\_ObjId "
      id
      ">%).TextString>%"))

  ;; ----------------------------------------------------------
  ;; Temporary DCL UI
  ;; ----------------------------------------------------------
  (defun FLM:WriteDCL (/ lines)
    (setq dclFile (vl-filename-mktemp "FieldLinkManager.dcl"))
    (setq fp (open dclFile "w"))

    (setq lines
      '("flm : dialog {"
        "  label = \"Field Link Manager\";"
        "  width = 58;"

        "  : boxed_column {"
        "    label = \"MASTER SOURCE\";"
        "    : row {"
        "      : button { key = \"pickMaster\"; label = \"Pick Master\"; width = 15; fixed_width = true; }"
        "      : button { key = \"clearMaster\"; label = \"Clear\"; width = 10; fixed_width = true; }"
        "      : spacer { width = 4; }"
        "    }"
        "    : row {"
        "      : text { label = \"Value:\"; width = 8; }"
        "      : text { key = \"masterValue\"; label = \"<none>\"; width = 43; }"
        "    }"
        "    : row {"
        "      : text { label = \"Type:\"; width = 8; }"
        "      : text { key = \"masterType\"; label = \"-\"; width = 43; }"
        "    }"
        "  }"

        "  : boxed_column {"
        "    label = \"LINK DESTINATIONS\";"
        "    : row {"
        "      : toggle { key = \"useText\"; label = \"TEXT / MTEXT\"; value = \"1\"; }"
        "      : toggle { key = \"useAttrib\"; label = \"Block Attributes\"; value = \"1\"; }"
        "    }"
        "    : row {"
        "      : text { label = \"Attribute TAG:\"; width = 17; }"
        "      : edit_box { key = \"tagFilter\"; width = 28; edit_width = 26; }"
        "    }"
        "    : text { label = \"Leave TAG blank to include all editable attributes.\"; }"
        "    spacer_1;"
        "    : row {"
        "      : button { key = \"ttcLink\"; label = \"PICK ONE-BY-ONE\"; width = 23; height = 2.1; fixed_width = true; }"
        "      : button { key = \"bulkLink\"; label = \"WINDOW / BULK SELECT\"; width = 25; height = 2.1; fixed_width = true; }"
        "    }"
        "  }"

        "  : boxed_column {"
        "    label = \"FREEZE / REMOVE FIELD\";"
        "    : text { label = \"Keeps the current displayed value and removes the field link.\"; }"
        "    : button { key = \"freeze\"; label = \"SELECT OBJECTS && FREEZE FIELDS\"; width = 40; height = 2.1; fixed_width = true; alignment = centered; }"
        "  }"

        "  : boxed_column {"
        "    label = \"STATUS\";"
        "    : text { key = \"status\"; label = \"Ready.\"; width = 52; }"
        "  }"

        "  : row {"
        "    : spacer { width = 18; }"
        "    : button { key = \"close\"; label = \"Close\"; width = 14; fixed_width = true; is_cancel = true; }"
        "    : spacer { width = 18; }"
        "  }"
        "}"))

    (foreach x lines (write-line x fp))
    (close fp))

  ;; ----------------------------------------------------------
  ;; Master selection
  ;; ----------------------------------------------------------
  (defun FLM:PickMaster (/ sel e o objName txt)
    (setq sel (nentsel "\nSelect master TEXT, MTEXT or block attribute: "))
    (if sel
      (progn
        (setq e (car sel)
              o (vlax-ename->vla-object e)
              objName (vla-get-ObjectName o))
        (if (member objName
                    '("AcDbText" "AcDbMText" "AcDbAttributeReference"))
          (progn
            (setq txt
              (vl-catch-all-apply 'vla-get-TextString (list o)))
            (if (vl-catch-all-error-p txt)
              (setq statusText "Unable to read selected master.")
              (progn
                (setq masterEnt e
                      masterObj o
                      masterValue (FLM:ShortText txt 40)
                      masterType
                        (cond
                          ((= objName "AcDbText") "TEXT")
                          ((= objName "AcDbMText") "MTEXT")
                          ((= objName "AcDbAttributeReference") "BLOCK ATTRIBUTE")
                          (T objName))
                      statusText "Master source selected."))))
          (setq statusText
            "Invalid master. Select TEXT, MTEXT or an attribute.")))
      (setq statusText "Master selection cancelled.")))

  (defun FLM:ClearMaster ()
    (setq masterEnt nil
          masterObj nil
          masterValue "<none>"
          masterType "-"
          statusText "Master cleared."))

  ;; ----------------------------------------------------------
  ;; Link functions
  ;; ----------------------------------------------------------
  (defun FLM:LinkOne (o fieldCode / typ result result2 isMTextAtt lay layrec locked const)
    (setq typ (vla-get-ObjectName o))
    (cond
      ((and (= useText "1")
            (member typ '("AcDbText" "AcDbMText")))
       (setq result
         (vl-catch-all-apply
           'vla-put-TextString
           (list o fieldCode)))
       (if (not (vl-catch-all-error-p result))
         (progn
           (vl-catch-all-apply 'vla-Update (list o))
           (entupd (vlax-vla-object->ename o))
           (setq linkCount (1+ linkCount)))
         (princ
           (strcat "\nFLM: TEXT/MTEXT write failed: "
                   (vl-catch-all-error-message result)))))

      ((and (= useAttrib "1")
            (= typ "AcDbAttributeReference"))
       ;; IMPORTANT: for attribute references, first use TextString exactly as
       ;; AutoCAD/Visual-LISP examples do. MTextAttributeContent is only a
       ;; fallback for multiline attributes when TextString is rejected.
       (setq isMTextAtt
         (and
           (vlax-property-available-p o 'MTextAttribute)
           (= :vlax-true (vla-get-MTextAttribute o))))

       (setq result
         (vl-catch-all-apply
           'vla-put-TextString
           (list o fieldCode)))

       ;; Fallback only if TextString failed and this is a multiline attribute.
       (if (and (vl-catch-all-error-p result)
                isMTextAtt
                (vlax-property-available-p o 'MTextAttributeContent T))
         (setq result2
           (vl-catch-all-apply
             'vla-put-MTextAttributeContent
             (list o fieldCode)))
         (setq result2 nil))

       (if (or (not (vl-catch-all-error-p result))
               (and result2 (not (vl-catch-all-error-p result2))))
         (progn
           (if (and isMTextAtt
                    (vlax-method-applicable-p o 'UpdateMTextAttribute))
             (vl-catch-all-apply
               'vla-UpdateMTextAttribute
               (list o)))
           (vl-catch-all-apply 'vla-Update (list o))
           (entupd (vlax-vla-object->ename o))
           (setq linkCount (1+ linkCount)))
         (progn
           ;; Give the real reason instead of a generic message.
           (setq lay (vla-get-Layer o)
                 layrec (tblsearch "LAYER" lay)
                 locked (and layrec (= 4 (logand 4 (cdr (assoc 70 layrec)))))
                 const (if (vlax-property-available-p o 'Constant)
                         (= :vlax-true (vla-get-Constant o))
                         nil))
           (princ
             (strcat
               "\nFLM: Attribute write failed. TAG=" (vla-get-TagString o)
               ", Layer=" lay
               ", Locked=" (if locked "Yes" "No")
               ", Constant=" (if const "Yes" "No")
               "\nActiveX error: "
               (vl-catch-all-error-message result)
               (if (and result2 (vl-catch-all-error-p result2))
                 (strcat "\nMText fallback error: "
                         (vl-catch-all-error-message result2))
                 ""))))))))

  (defun FLM:LinkBlock (br fieldCode / lst att tag matched)
    (if (= useAttrib "1")
      (progn
        (setq lst (FLM:GetAttributesList br)
              matched 0)
        (if (and lst (listp lst))
          (foreach att lst
            (setq tag (vla-get-TagString att))
            (if (or (= tagFilter "")
                    (= (strcase tag) (strcase tagFilter)))
              (progn
                (setq matched (1+ matched))
                (FLM:LinkOne att fieldCode)))))
        (cond
          ((null lst)
           (princ "\nSelected block has no editable attributes."))
          ((and (/= tagFilter "") (= matched 0))
           (princ
             (strcat "\nNo attribute matched TAG: " tagFilter)))))))

  (defun FLM:BulkLink (/ ss i e o fieldCode)
    (if (null masterObj)
      (setq statusText "Select a master source first.")
      (progn
        (setq fieldCode (FLM:FieldCode masterObj))
        (prompt "\nSelect destination TEXT, MTEXT and/or blocks: ")
        (setq ss (ssget '((0 . "TEXT,MTEXT,INSERT"))))
        (if ss
          (progn
            (setq linkCount 0
                  i 0)
            (repeat (sslength ss)
              (setq e (ssname ss i))
              (if (/= e masterEnt)
                (progn
                  (setq o (vlax-ename->vla-object e))
                  (cond
                    ((member (vla-get-ObjectName o)
                             '("AcDbText" "AcDbMText"))
                     (FLM:LinkOne o fieldCode))
                    ((= (vla-get-ObjectName o) "AcDbBlockReference")
                     (FLM:LinkBlock o fieldCode)))))
              (setq i (1+ i)))
            (vla-Regen doc 1)
            (setq statusText
              (strcat (itoa linkCount)
                      " destination(s) linked successfully.")))
          (setq statusText "Destination selection cancelled.")))))

  ;; ----------------------------------------------------------
  ;; TTC-style repeated NENTSEL linking
  ;;
  ;; This intentionally follows the original TTC method:
  ;;   1) nentsel returns the exact clicked entity
  ;;   2) only a direct TEXT / MTEXT / ATTRIB / ATTDEF is accepted
  ;;   3) the target object itself receives vla-put-TextString
  ;;
  ;; For a block attribute, click the ATTRIBUTE TEXT itself,
  ;; exactly as TTC does. Do not click the block frame/geometry.
  ;; ----------------------------------------------------------
  (defun FLM:TTCPickLink
    (/ fld nslLst vlaObj typ tag before result)

    (if (null masterObj)
      (setq statusText "Select a master source first.")
      (progn
        (setq fld (FLM:FieldCode masterObj)
              linkCount 0)

        (princ "\nTTC-style linking active.")
        (princ "\nClick the target TEXT / MTEXT / ATTRIBUTE TEXT directly.")
        (princ "\nFor attributes, click the visible attribute value inside the block.")
        (princ "\nPress ENTER when finished.")

        ;; Same repeated-pick pattern used by TTC.
        (while
          (setq nslLst (nentsel "\nLink target <Enter to finish>: "))

          (cond
            ;; TTC treats a 4-item nentsel result as a nested object.
            ;; Do not modify DText/MText buried in a block definition.
            ((= 4 (length nslLst))
             (princ "\nNested block geometry selected. Click the ATTRIBUTE TEXT itself."))

            ;; Directly selected editable object: same core logic as TTC.
            ((and
               (= 2 (length nslLst))
               (member
                 (setq typ (cdr (assoc 0 (entget (car nslLst)))))
                 '("TEXT" "MTEXT" "ATTRIB" "ATTDEF")))

             (setq vlaObj (vlax-ename->vla-object (car nslLst)))

             (cond
               ;; master itself
               ((= (car nslLst) masterEnt)
                (princ "\nSkipped: selected object is the master."))

               ;; TEXT / MTEXT disabled
               ((and (member typ '("TEXT" "MTEXT")) (= useText "0"))
                (princ "\nSkipped: TEXT / MTEXT linking is disabled."))

               ;; ATTRIB disabled
               ((and (= typ "ATTRIB") (= useAttrib "0"))
                (princ "\nSkipped: block attribute linking is disabled."))

               ;; optional attribute TAG filter
               ((and
                  (= typ "ATTRIB")
                  (/= tagFilter "")
                  (progn
                    (setq tag (vla-get-TagString vlaObj))
                    (/= (strcase tag) (strcase tagFilter))))
                (princ (strcat "\nSkipped attribute TAG: " tag)))

               ;; ATTDEF is a definition object, not an inserted attribute
               ((= typ "ATTDEF")
                (princ "\nATTDEF selected. Click the inserted ATTRIBUTE TEXT instead."))

               (T
                ;; EXACT TTC WRITE METHOD:
                ;; write directly to the object returned by nentsel.
                (setq result
                  (vl-catch-all-apply
                    'vla-put-TextString
                    (list vlaObj fld)))

                (if (vl-catch-all-error-p result)
                  (princ
                    (strcat
                      "\nCan't link target. ActiveX: "
                      (vl-catch-all-error-message result)))
                  (progn
                    (vl-catch-all-apply 'vla-Update (list vlaObj))
                    (entupd (car nslLst))
                    (setq linkCount (1+ linkCount))
                    (princ
                      (strcat
                        "\nLinked " typ ". Total = "
                        (itoa linkCount))))))))

            (T
             (princ "\nInvalid target. Click TEXT, MTEXT or the ATTRIBUTE TEXT itself."))))

        (vla-Regen doc 1)
        (setq statusText
          (strcat
            "TTC Pick: "
            (itoa linkCount)
            " destination(s) linked.")))))

  ;; ----------------------------------------------------------
  ;; Field freeze helpers
  ;; ----------------------------------------------------------
  (defun FLM:GetExtDict (e / d)
    (setq d (entget e))
    (if (assoc 360 d)
      (cdr (assoc 360 d))))

  (defun FLM:HasField (o / e fc xd)
    (setq e (vlax-vla-object->ename o)
          fc
            (vl-catch-all-apply
              'vlax-invoke
              (list o 'FieldCode)))
    (cond
      ((and
         (not (vl-catch-all-error-p fc))
         (= (type fc) 'STR)
         (vl-string-search "%<" fc))
       T)
      ((setq xd (FLM:GetExtDict e))
       (if (dictsearch xd "ACAD_FIELD") T nil))
      (T nil)))

  (defun FLM:RemoveFieldDict (e / xd result)
    (setq xd (FLM:GetExtDict e))
    (if (and xd (dictsearch xd "ACAD_FIELD"))
      (progn
        (setq result
          (vl-catch-all-apply
            'dictremove
            (list xd "ACAD_FIELD")))
        (not (vl-catch-all-error-p result)))
      nil))

  (defun FLM:FreezeOne (o / e val)
    (if (FLM:HasField o)
      (progn
        (setq e (vlax-vla-object->ename o)
              val
                (vl-catch-all-apply
                  'vla-get-TextString
                  (list o)))
        (if (not (vl-catch-all-error-p val))
          (if (FLM:RemoveFieldDict e)
            (progn
              (vl-catch-all-apply
                'vla-put-TextString
                (list o val))
              (if (and
                    (= (vla-get-ObjectName o)
                       "AcDbAttributeReference")
                    (vlax-property-available-p o 'MTextAttribute)
                    (= :vlax-true (vla-get-MTextAttribute o))
                    (vlax-method-applicable-p o 'UpdateMTextAttribute))
                (vl-catch-all-apply
                  'vla-UpdateMTextAttribute
                  (list o)))
              (vl-catch-all-apply 'vla-Update (list o))
              (entupd e)
              (setq freezeCount (1+ freezeCount))))))))

  (defun FLM:FreezeBlock (br / lst att tag)
    (setq lst (FLM:GetAttributesList br))
    (if (and lst (listp lst))
      (foreach att lst
        (setq tag (vla-get-TagString att))
        (if (or (= tagFilter "")
                (= (strcase tag) (strcase tagFilter)))
          (FLM:FreezeOne att)))))

  (defun FLM:FreezeSelected (/ ss i e o)
    ;; Update first so the frozen value is current.
    (vl-cmdf "_.UPDATEFIELD" "_ALL" "")
    (vl-cmdf "_.REGENALL")

    (prompt "\nSelect TEXT, MTEXT or blocks to freeze: ")
    (setq ss (ssget '((0 . "TEXT,MTEXT,INSERT"))))

    (if ss
      (progn
        (setq freezeCount 0
              i 0)
        (repeat (sslength ss)
          (setq e (ssname ss i)
                o (vlax-ename->vla-object e))
          (cond
            ((member (vla-get-ObjectName o)
                     '("AcDbText" "AcDbMText"))
             (FLM:FreezeOne o))
            ((= (vla-get-ObjectName o) "AcDbBlockReference")
             (FLM:FreezeBlock o)))
          (setq i (1+ i)))
        (vla-Regen doc 1)
        (setq statusText
          (strcat (itoa freezeCount) " field(s) frozen.")))
      (setq statusText "Freeze selection cancelled.")))

  ;; ----------------------------------------------------------
  ;; GUI
  ;; ----------------------------------------------------------
  (defun FLM:ShowGUI (/)
    (setq dclID (load_dialog dclFile))

    (if (not (new_dialog "flm" dclID))
      (progn
        (alert "Unable to load Field Link Manager.")
        (exit)))

    (set_tile "masterValue" masterValue)
    (set_tile "masterType" masterType)
    (set_tile "useText" useText)
    (set_tile "useAttrib" useAttrib)
    (set_tile "tagFilter" tagFilter)
    (set_tile "status" statusText)

    ;; Disable link buttons until a master exists.
    (if masterObj
      (progn
        (mode_tile "ttcLink" 0)
        (mode_tile "bulkLink" 0))
      (progn
        (mode_tile "ttcLink" 1)
        (mode_tile "bulkLink" 1)))

    (action_tile "useText" "(setq useText $value)")
    (action_tile "useAttrib" "(setq useAttrib $value)")
    (action_tile "tagFilter" "(setq tagFilter $value)")

    (action_tile "pickMaster" "(done_dialog 1)")
    (action_tile "clearMaster" "(done_dialog 2)")
    (action_tile "bulkLink" "(done_dialog 3)")
    (action_tile "freeze" "(done_dialog 4)")
    (action_tile "ttcLink" "(done_dialog 5)")
    (action_tile "close" "(done_dialog 0)")

    (setq dlgResult (start_dialog))
    (unload_dialog dclID)
    (setq dclID nil)
    dlgResult)

  ;; ----------------------------------------------------------
  ;; Start program
  ;; ----------------------------------------------------------
  (FLM:WriteDCL)

  (setq dlgResult 99)
  (while (/= dlgResult 0)
    (setq dlgResult (FLM:ShowGUI))
    (cond
      ((= dlgResult 1) (FLM:PickMaster))
      ((= dlgResult 2) (FLM:ClearMaster))
      ((= dlgResult 3) (FLM:BulkLink))
      ((= dlgResult 4) (FLM:FreezeSelected))
      ((= dlgResult 5) (FLM:TTCPickLink))))

  (if (and dclFile (findfile dclFile))
    (vl-file-delete dclFile))

  (princ "\nField Link Manager closed.")
  (princ))

(princ "\nFLM loaded. Type FLM to start Field Link Manager.")
(princ)
