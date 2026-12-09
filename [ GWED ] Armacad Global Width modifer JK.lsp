;;; ARMACAD_PLWIDTH_COMBINED.lsp
;;; by JK
;;; One-file AutoLISP + temporary DCL GUI
;;; Purpose:
;;; 1) Choose an ArmaCAD.cfg file
;;; 2) Read the S-RBAR-T bar size / global width reference list
;;; 3) Use that reference list to modify LWPOLYLINE ConstantWidth by layer and old GW
;;;
;;; Commands:
;;;   GWED           - Main GUI: load cfg, select reference, modify polylines
;;;   GWEDREF        - Only show/export reference list from cfg
;;;
;;; Notes:
;;; - Targets LWPOLYLINE objects using the ActiveX ConstantWidth property.
;;; - If the cfg parser cannot find a recognizable table, use the built-in OPERA/P179 fallback.
;;; - Put this file anywhere, APPLOAD it, then run GWED.

(vl-load-com)

;; -----------------------------
;; General helpers
;; -----------------------------

(defun AG:Trim (s)
  (if s
    (vl-string-trim " \t\r\n" s)
    ""
  )
)

(defun AG:BlankP (s)
  (= "" (AG:Trim s))
)

(defun AG:StartsWith (s prefix / a b)
  (setq a (strcase (AG:Trim s)))
  (setq b (strcase prefix))
  (and (>= (strlen a) (strlen b)) (= (substr a 1 (strlen b)) b))
)

(defun AG:SplitWords (s / i ch token result)
  ;; Split on spaces, tabs, commas, semicolons, equals, pipes, brackets, braces, quotes
  (setq i 1 token "" result nil)
  (while (<= i (strlen s))
    (setq ch (substr s i 1))
    (if (member ch '(" " "\t" "," ";" "=" "|" "[" "]" "(" ")" "{" "}" "\"" ":"))
      (progn
        (if (/= token "")
          (setq result (cons token result))
        )
        (setq token "")
      )
      (setq token (strcat token ch))
    )
    (setq i (1+ i))
  )
  (if (/= token "")
    (setq result (cons token result))
  )
  (reverse result)
)

(defun AG:NumericTokenP (s / v)
  ;; Accepts tokens that atof can parse and that contain at least one digit.
  (and
    s
    (wcmatch s "*[0-9]*")
    (not (wcmatch (strcase s) "*A*"))
    (not (wcmatch (strcase s) "*B*"))
    (not (wcmatch (strcase s) "*C*"))
    (not (wcmatch (strcase s) "*D*"))
    (not (wcmatch (strcase s) "*E*"))
    (not (wcmatch (strcase s) "*F*"))
    (not (wcmatch (strcase s) "*G*"))
    (not (wcmatch (strcase s) "*H*"))
    (not (wcmatch (strcase s) "*I*"))
    (not (wcmatch (strcase s) "*J*"))
    (not (wcmatch (strcase s) "*K*"))
    (not (wcmatch (strcase s) "*L*"))
    (not (wcmatch (strcase s) "*M*"))
    (not (wcmatch (strcase s) "*N*"))
    (not (wcmatch (strcase s) "*O*"))
    (not (wcmatch (strcase s) "*P*"))
    (not (wcmatch (strcase s) "*Q*"))
    (not (wcmatch (strcase s) "*R*"))
    (not (wcmatch (strcase s) "*S*"))
    (not (wcmatch (strcase s) "*T*"))
    (not (wcmatch (strcase s) "*U*"))
    (not (wcmatch (strcase s) "*V*"))
    (not (wcmatch (strcase s) "*W*"))
    (not (wcmatch (strcase s) "*X*"))
    (not (wcmatch (strcase s) "*Y*"))
    (not (wcmatch (strcase s) "*Z*"))
  )
)

(defun AG:NumericTokens (s / words result w)
  (setq words (AG:SplitWords s) result nil)
  (foreach w words
    (if (AG:NumericTokenP w)
      (setq result (cons w result))
    )
  )
  (reverse result)
)

(defun AG:ReadLines (path / f line result)
  (setq result nil)
  (if (and path (setq f (open path "r")))
    (progn
      (while (setq line (read-line f))
        (setq result (cons line result))
      )
      (close f)
    )
  )
  (reverse result)
)

(defun AG:StrListSort (lst)
  (if lst (acad_strlsort lst) nil)
)

(defun AG:DclList (key values)
  (start_list key)
  (foreach v values (add_list v))
  (end_list)
)

(defun AG:CSVQuote (s)
  (strcat "\"" (vl-string-subst "\"\"" "\"" s) "\"")
)



;; -----------------------------
;; CFG memory helpers - rebuilt 2026-06-22
;; -----------------------------

(setq AG:GWED-CfgEnvKey "GWED_LAST_ARMACAD_CFG")
(setq AG:GWED-CustomEnvKey "GWED_LAST_CUSTOM_MODE")
(setq AG:GWED-RefEnvKey "GWED_LAST_REFERENCE_LAYER")
(setq AG:GWED-LayerEnvKey "GWED_LAST_TARGET_LAYER")
(setq AG:GWED-OldGWEnvKey "GWED_LAST_OLD_WIDTH")
(setq AG:GWED-NewGWEnvKey "GWED_LAST_NEW_WIDTH")
(setq AG:GWED-BulkGWEnvKey "GWED_LAST_BULK_WIDTH")

(defun AG:CfgReadableP (path / f ok)
  ;; Test by actually opening the file. This is more reliable than findfile
  ;; for full paths selected from getfiled.
  (setq ok nil)
  (if (and path (/= (AG:Trim path) ""))
    (progn
      (setq f (open path "r"))
      (if f
        (progn
          (close f)
          (setq ok T)
        )
      )
    )
  )
  ok
)

(defun AG:GetRememberedCfg ( / path)
  ;; Return the raw remembered path if there is one.
  (setq path (getenv AG:GWED-CfgEnvKey))
  (if (and path (/= (AG:Trim path) "")) path nil)
)

(defun AG:GetUsableRememberedCfg ( / path)
  ;; Return the remembered path only when AutoLISP can read it.
  (setq path (AG:GetRememberedCfg))
  (if (AG:CfgReadableP path) path nil)
)

(defun AG:SaveRememberedCfg (path)
  ;; Save whatever getfiled returned. Do not rely on findfile here.
  (if (and path (/= (AG:Trim path) ""))
    (progn
      (setenv AG:GWED-CfgEnvKey path)
      path
    )
    nil
  )
)

(defun AG:GetEnvOr (key fallback / value)
  (setq value (getenv key))
  (if (and value (/= (AG:Trim value) "")) value fallback)
)

(defun AG:SaveLastGUISettings (customMode selectedRef selectedLayer oldWidthText newGWText)
  ;; AutoCAD environment variables persist between drawings and sessions.
  (setenv AG:GWED-CustomEnvKey (if (= customMode "1") "1" "0"))
  (if selectedRef   (setenv AG:GWED-RefEnvKey (nth 0 selectedRef)))
  (if selectedLayer (setenv AG:GWED-LayerEnvKey selectedLayer))
  (if oldWidthText  (setenv AG:GWED-OldGWEnvKey oldWidthText))
  (if newGWText     (setenv AG:GWED-NewGWEnvKey newGWText))
)

(defun AG:PromptCfgWithMemory ( / remembered defaultPath picked)
  ;; The first run prompts. After that, GWED uses the remembered path automatically.
  ;; Browse also calls this function and updates the memory.
  (setq remembered (AG:GetRememberedCfg))
  (setq defaultPath (if remembered remembered "ArmaCAD.cfg"))
  (setq picked (getfiled "Select ArmaCAD.cfg for reference" defaultPath "cfg" 0))
  (if picked (AG:SaveRememberedCfg picked))
  picked
)

(defun c:GWEDCFGRESET ( / )
  (setenv AG:GWED-CfgEnvKey "")
  (setenv AG:GWED-CustomEnvKey "")
  (setenv AG:GWED-RefEnvKey "")
  (setenv AG:GWED-LayerEnvKey "")
  (setenv AG:GWED-OldGWEnvKey "")
  (setenv AG:GWED-NewGWEnvKey "")
  (setenv AG:GWED-BulkGWEnvKey "")
  (princ "\nGWED: remembered CFG and GUI settings cleared. Run GWED to select them again.")
  (princ)
)

;; -----------------------------
;; Reference parser
;; -----------------------------

(defun AG:FallbackRefs ( / sizes widths result i)
  ;; OPERA/P179 mapping confirmed from ArmaCAD.cfg examples.
  (setq sizes  '("06" "08" "10" "12" "14" "16" "18" "20" "22" "25" "28" "32" "40"))
  (setq widths '("7" "9.5" "12" "14" "14" "19" "18" "23.5" "22" "29.5" "28" "38" "47.5"))
  (setq result nil i 0)
  (while (< i (length sizes))
    ;; item = (layer size gw display)
    (setq result
      (cons
        (list
          (strcat "S-RBAR-T" (nth i sizes))
          (nth i sizes)
          (nth i widths)
          (strcat "S-RBAR-T" (nth i sizes) "    | Size " (nth i sizes) "    | GW " (nth i widths))
        )
        result
      )
    )
    (setq i (1+ i))
  )
  (reverse result)
)

(defun AG:MakeRefsFromLists (sizes widths / result i size gw)
  (setq result nil i 0)
  (while (and (< i (length sizes)) (< i (length widths)))
    (setq size (nth i sizes))
    (setq gw   (nth i widths))
    ;; keep normal two-digit layer suffix for sizes less than 10 when supplied as 6/8
    (if (= (strlen size) 1) (setq size (strcat "0" size)))
    (setq result
      (cons
        (list
          (strcat "S-RBAR-T" size)
          size
          gw
          (strcat "S-RBAR-T" size "    | Size " size "    | GW " gw)
        )
        result
      )
    )
    (setq i (1+ i))
  )
  (reverse result)
)

(defun AG:FindCfgRefs (cfgPath / lines line nums lastNums refs awaitingWidths)
  ;; Robust-ish parser:
  ;; Looks for the known size row 06 08 10 ... 40, then takes the next numeric row as widths.
  ;; If not found, tries adjacent numeric rows with same count >= 5.
  (setq lines (AG:ReadLines cfgPath))
  (setq refs nil lastNums nil awaitingWidths nil)

  ;; Pass 1: exact known size row
  (foreach line lines
    (if (and (not refs) line)
      (progn
        (setq nums (AG:NumericTokens line))
        (cond
          ((and awaitingWidths (= (length nums) 13))
            (setq refs (AG:MakeRefsFromLists lastNums nums))
            (setq awaitingWidths nil)
          )
          ((and
             (= (length nums) 13)
             (= (nth 0 nums) "06")
             (= (nth 1 nums) "08")
             (= (nth 2 nums) "10")
             (= (nth 9 nums) "25")
             (= (nth 12 nums) "40")
           )
            (setq lastNums nums)
            (setq awaitingWidths T)
          )
        )
      )
    )
  )

  ;; Pass 2: adjacent numeric rows, same length, first row looks like bar sizes.
  (if (not refs)
    (progn
      (setq lastNums nil)
      (foreach line lines
        (setq nums (AG:NumericTokens line))
        (if (>= (length nums) 5)
          (progn
            (if (and lastNums (= (length lastNums) (length nums)) (not refs))
              (progn
                ;; Require first row to contain common bar sizes and second row to contain widths.
                (if (and (member "10" lastNums) (member "25" lastNums))
                  (setq refs (AG:MakeRefsFromLists lastNums nums))
                )
              )
            )
            (setq lastNums nums)
          )
        )
      )
    )
  )

  (if refs
    (progn (setq AG:RefsFromCfg T) refs)
    (progn (setq AG:RefsFromCfg nil) (AG:FallbackRefs))
  )
)

(defun AG:ExportRefsCSV (refs / path f item)
  (setq path (getfiled "Save ArmaCAD reference CSV" "ArmaCAD_GlobalWidth_Reference.csv" "csv" 1))
  (if path
    (progn
      (setq f (open path "w"))
      (write-line "Layer,BarSize,GlobalWidth" f)
      (foreach item refs
        (write-line
          (strcat
            (AG:CSVQuote (nth 0 item)) ","
            (AG:CSVQuote (nth 1 item)) ","
            (AG:CSVQuote (nth 2 item))
          )
          f
        )
      )
      (close f)
      (alert (strcat "Reference CSV exported:\n" path))
    )
  )
)

;; -----------------------------
;; Drawing object helpers
;; -----------------------------

(defun AG:LayerNames ( / doc layers lay result)
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)))
  (setq layers (vla-get-Layers doc))
  (setq result nil)
  (vlax-for lay layers
    (setq result (cons (vla-get-Name lay) result))
  )
  (AG:StrListSort result)
)

(defun AG:Unique (lst / result item)
  (setq result nil)
  (foreach item lst
    (if (not (member item result))
      (setq result (cons item result))
    )
  )
  (reverse result)
)

(defun AG:PlineWidthsByLayer (layerName / ss i ent obj result)
  (setq ss (ssget "X" '((0 . "LWPOLYLINE"))))
  (setq result nil)
  (if ss
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq ent (ssname ss i))
        (setq obj (vlax-ename->vla-object ent))
        (if (= (strcase (vla-get-Layer obj)) (strcase layerName))
          (setq result (cons (rtos (vla-get-ConstantWidth obj) 2 6) result))
        )
        (setq i (1+ i))
      )
    )
  )
  (AG:StrListSort (AG:Unique result))
)

(defun AG:ModifyPlineGW (layerName oldGWText newGW / ss i ent obj count oldText doc)
  (setq ss (ssget "X" '((0 . "LWPOLYLINE"))))
  (setq count 0)
  (if ss
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq ent (ssname ss i))
        (setq obj (vlax-ename->vla-object ent))
        (if (= (strcase (vla-get-Layer obj)) (strcase layerName))
          (progn
            (setq oldText (rtos (vla-get-ConstantWidth obj) 2 6))
            (if (= oldText (rtos (atof oldGWText) 2 6))
              (progn
                (vla-put-ConstantWidth obj newGW)
                (setq count (1+ count))
              )
            )
          )
        )
        (setq i (1+ i))
      )
      (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)))
      (vla-Regen doc acAllViewports)
    )
  )
  count
)

(defun AG:SetWholeLayerGW (layerName newGW / ss i ent obj result changed failed)
  ;; Set every LWPOLYLINE on one CFG layer, regardless of current width.
  ;; Return (changed failed) so one locked object does not stop the bulk run.
  (setq ss (ssget "X" '((0 . "LWPOLYLINE"))))
  (setq changed 0 failed 0)
  (if ss
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq ent (ssname ss i))
        (setq obj (vlax-ename->vla-object ent))
        (if (= (strcase (vla-get-Layer obj)) (strcase layerName))
          (progn
            (setq result (vl-catch-all-apply 'vla-put-ConstantWidth (list obj newGW)))
            (if (vl-catch-all-error-p result)
              (setq failed (1+ failed))
              (setq changed (1+ changed))
            )
          )
        )
        (setq i (1+ i))
      )
    )
  )
  (list changed failed)
)

(defun AG:BulkOneGW (refs newGW / item stats changed failed doc)
  (setq changed 0 failed 0)
  (foreach item refs
    (setq stats (AG:SetWholeLayerGW (nth 0 item) newGW))
    (setq changed (+ changed (nth 0 stats)))
    (setq failed (+ failed (nth 1 stats)))
  )
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)))
  (vla-Regen doc acAllViewports)
  (list changed failed)
)

(defun AG:BulkOwnGW (refs / item stats changed failed doc)
  (setq changed 0 failed 0)
  (foreach item refs
    (setq stats (AG:SetWholeLayerGW (nth 0 item) (atof (nth 2 item))))
    (setq changed (+ changed (nth 0 stats)))
    (setq failed (+ failed (nth 1 stats)))
  )
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)))
  (vla-Regen doc acAllViewports)
  (list changed failed)
)

(defun AG:LayerExistsP (layerName / layers)
  (setq layers (AG:LayerNames))
  (if (member (strcase layerName) (mapcar 'strcase layers)) T nil)
)

(defun AG:CfgLayerNames (refs / result item)
  ;; Custom mode must only offer target layers explicitly provided by the
  ;; currently loaded CFG reference table. Drawing layers outside this list
  ;; are intentionally excluded.
  (setq result nil)
  (foreach item refs
    (if (and item (nth 0 item) (not (member (nth 0 item) result)))
      (setq result (cons (nth 0 item) result))
    )
  )
  (reverse result)
)

(defun AG:AvailableCfgLayerNames (refs / drawingLayers result item cfgName drawingName)
  ;; Return only CFG layer names that currently exist in the active drawing.
  ;; Use the drawing's actual spelling while comparing names case-insensitively.
  (setq drawingLayers (AG:LayerNames))
  (setq result nil)
  (foreach item refs
    (setq cfgName (nth 0 item))
    (foreach drawingName drawingLayers
      (if (and
            (= (strcase cfgName) (strcase drawingName))
            (not (member drawingName result))
          )
        (setq result (cons drawingName result))
      )
    )
  )
  (reverse result)
)

;; -----------------------------
;; DCL creation
;; -----------------------------

(defun AG:WriteMainDCL (path / f)
  (setq f (open path "w"))
  (write-line
"armcadgw : dialog {
  label = \"GWED - ArmaCAD Global Width Modifier | by JK\";

  : boxed_column {
    label = \"1. CFG Reference\";
    : row {
      : edit_box { key = \"cfg_path\"; label = \"File:\"; edit_width = 48; }
      : button { key = \"browse_cfg\"; label = \"Change CFG...\"; width = 16; }
    }
    : text { key = \"cfg_status\"; label = \"The selected CFG is remembered automatically.\"; }
    : popup_list { key = \"ref_list\"; label = \"CFG Layer / Assigned GW:\"; width = 54; }
  }

  : boxed_column {
    label = \"2. Selected CFG Layer\";
    : toggle { key = \"custom_mode\"; label = \"Custom target and new GW\"; }
    : text { key = \"target_info\"; label = \"Using selected reference layer and GW.\"; }
    : popup_list { key = \"target_layer\"; label = \"Target layer:\"; width = 42; }
    : popup_list { key = \"old_width\"; label = \"Existing GW to replace:\"; width = 20; }
    : edit_box { key = \"new_width\"; label = \"New GW:\"; edit_width = 14; }
    : row {
      : button { key = \"gwed_apply\"; label = \"Apply Selected\"; is_default = true; width = 20; }
    }
  }

  : boxed_column {
    label = \"3. All Layers Listed in CFG\";
    : edit_box { key = \"bulk_width\"; label = \"One GW for every CFG layer:\"; edit_width = 14; }
    : row {
      : button { key = \"bulk_one\"; label = \"Apply One GW to All\"; width = 22; }
      : button { key = \"bulk_own\"; label = \"Apply Each Layer's CFG GW\"; width = 27; }
    }
  }

  : row {
    : button { key = \"export\"; label = \"Export CFG Reference\"; width = 22; }
    : button { key = \"cancel\"; label = \"Close\"; is_cancel = true; }
  }
}"
    f
  )
  (close f)
)

;; -----------------------------
;; GUI helpers
;; -----------------------------

(defun AG:IndexOfStrCI (item lst / i result)
  (setq i 0 result nil)
  (while (and (< i (length lst)) (not result))
    (if (= (strcase item) (strcase (nth i lst)))
      (setq result i)
    )
    (setq i (1+ i))
  )
  result
)

(defun AG:RefreshRefsUI (refs / displays)
  (setq displays (mapcar '(lambda (x) (nth 3 x)) refs))
  (if (not displays) (setq displays (list "No references found")))
  (AG:DclList "ref_list" displays)
  (set_tile "ref_list" "0")
)

(defun AG:RefreshTargetLayerUI (layerList layerName / idx)
  (if (not layerList) (setq layerList (list layerName)))
  (AG:DclList "target_layer" layerList)
  (setq idx (AG:IndexOfStrCI layerName layerList))
  (if idx
    (set_tile "target_layer" (itoa idx))
    (set_tile "target_layer" "0")
  )
)

(defun AG:RefreshOldWidthUI (layerName / widths)
  ;; Old/current GW dropdown is taken from polylines on the active target layer.
  (setq widths (AG:PlineWidthsByLayer layerName))
  (if (not widths) (setq widths (list "0.000000")))
  (AG:DclList "old_width" widths)
  (set_tile "old_width" "0")
  widths
)

(defun AG:SelectOldWidthUI (widthList wanted / idx)
  (setq idx (AG:IndexOfStrCI wanted widthList))
  (if idx (set_tile "old_width" (itoa idx)))
)

(defun AG:SetCustomModeUI (customMode selectedRef layerList / layerName gw targetIndex targetLayer)
  (setq layerName (nth 0 selectedRef))
  (setq gw (nth 2 selectedRef))

  (if (= customMode "1")
    (progn
      (mode_tile "target_layer" 0)
      (mode_tile "new_width" 0)
      (set_tile "target_info" "Custom mode: choose a CFG target layer and type the GW to apply.")
      (setq targetIndex (atoi (get_tile "target_layer")))
      (setq targetLayer (nth targetIndex layerList))
      (if (not targetLayer) (setq targetLayer layerName))
      (AG:RefreshOldWidthUI targetLayer)
    )
    (progn
      (AG:RefreshTargetLayerUI layerList layerName)
      (set_tile "new_width" gw)
      (mode_tile "target_layer" 1)
      (mode_tile "new_width" 1)
      (set_tile "target_info" (strcat "Using reference: target layer " layerName " and new GW " gw))
      (AG:RefreshOldWidthUI layerName)
    )
  )
)

(defun AG:ApplyRefToUI (selectedRef layerList customMode)
  ;; Reference mode: selected reference controls target layer and new GW.
  ;; Custom mode: keep editable controls, but load the reference GW as a convenient starting value.
  (if (/= customMode "1")
    (progn
      (AG:RefreshTargetLayerUI layerList (nth 0 selectedRef))
      (set_tile "new_width" (nth 2 selectedRef))
    )
    (progn
      ;; In custom mode, selecting a reference updates the typed GW as a starting point only.
      (set_tile "new_width" (nth 2 selectedRef))
    )
  )
  (AG:SetCustomModeUI customMode selectedRef layerList)
)

;; -----------------------------
;; GUI commands
;; -----------------------------

(defun c:GWED ( / *error* keepOpen dclPath dclId result cfgPath refs widthList layerList
                      customMode refIndex selectedRef selectedLayer oldWidthText
                      selectedWidthIndex newGWText newGW targetIndex count
                      lastRefLayer lastTargetLayer lastOldWidth lastNewWidth
                      bulkGWText lastBulkGW bulkStats)
  (vl-load-com)

  ;; Report the exact startup phase if an older AutoCAD build rejects a call.
  (defun *error* (msg)
    (if (and dclId (> dclId 0))
      (vl-catch-all-apply 'unload_dialog (list dclId))
    )
    (princ
      (strcat
        "\nGWED stage ["
        (if AG:GWEDStage AG:GWEDStage "unknown")
        "] error: " msg
      )
    )
    (princ)
  )

  ;; Load the remembered CFG automatically. Prompt only if there is no readable remembered CFG.
  (setq cfgPath (AG:GetUsableRememberedCfg))
  (if (not cfgPath)
    (setq cfgPath (AG:PromptCfgWithMemory))
  )

  (if (AG:CfgReadableP cfgPath)
    (progn
      (AG:SaveRememberedCfg cfgPath)
      (setq refs (AG:FindCfgRefs cfgPath))
      (princ (strcat "\nGWED FIX: using CFG: " cfgPath))
    )
    (progn
      (setq refs (AG:FallbackRefs))
      (setq AG:RefsFromCfg nil)
      (princ "\nGWED FIX: no readable CFG selected; using fallback OPERA/P179 reference.")
    )
  )

  (setq keepOpen T)
  (while keepOpen
    (setq AG:GWEDStage "filter CFG layers available in drawing")
    ;; Custom targets are restricted to CFG layers that exist in this drawing.
    (setq layerList (AG:AvailableCfgLayerNames refs))
    (if (not layerList) (setq layerList (list "<No CFG layers in drawing>")))

    ;; Use a new DCL filename so AutoCAD cannot accidentally show an old cached DCL.
    (setq AG:GWEDStage "create DCL file")
    (setq dclPath (strcat (getvar "TEMPPREFIX") "GWED_UI_CFG_BULK_20260911.dcl"))
    (AG:WriteMainDCL dclPath)
    (setq AG:GWEDStage "load DCL file")
    (setq dclId (load_dialog dclPath))

    (setq AG:GWEDStage "open dialog")
    (if (not (new_dialog "armcadgw" dclId))
      (progn
        (if dclId (unload_dialog dclId))
        (alert "Unable to load GWED dialog. The DCL file could not be opened.")
        (setq keepOpen nil)
      )
      (progn
        (setq AG:GWEDStage "initialize CFG path and status")
        (set_tile "cfg_path" (if cfgPath cfgPath "Fallback OPERA/P179 reference"))
        (mode_tile "cfg_path" 1)
        (if (AG:GetUsableRememberedCfg)
          (set_tile "cfg_status" "CFG memory active: this path will be reused on the next GWED run.")
          (set_tile "cfg_status" "No readable remembered CFG yet. Browse/select a CFG to save it.")
        )

        (setq AG:GWEDStage "initialize CFG reference list")
        (AG:RefreshRefsUI refs)

        ;; Restore the last GUI configuration. Match by values rather than list
        ;; positions so the settings remain valid when drawing layers change.
        (setq AG:GWEDStage "restore saved GUI settings")
        (setq customMode (AG:GetEnvOr AG:GWED-CustomEnvKey "0"))
        (setq lastRefLayer (AG:GetEnvOr AG:GWED-RefEnvKey (nth 0 (car refs))))
        (setq lastTargetLayer (AG:GetEnvOr AG:GWED-LayerEnvKey lastRefLayer))
        (setq lastOldWidth (AG:GetEnvOr AG:GWED-OldGWEnvKey ""))
        (setq lastNewWidth (AG:GetEnvOr AG:GWED-NewGWEnvKey ""))
        (setq lastBulkGW (AG:GetEnvOr AG:GWED-BulkGWEnvKey (nth 2 (car refs))))
        (set_tile "bulk_width" lastBulkGW)

        (setq refIndex (AG:IndexOfStrCI lastRefLayer (mapcar 'car refs)))
        (if (not refIndex) (setq refIndex 0))
        (set_tile "ref_list" (itoa refIndex))
        (set_tile "custom_mode" customMode)

        (setq selectedRef (nth refIndex refs))
        (setq AG:GWEDStage "initialize target layer and widths")
        (if (= customMode "1")
          (progn
            (if (not (AG:IndexOfStrCI lastTargetLayer layerList))
              (setq lastTargetLayer (car layerList))
            )
            (AG:RefreshTargetLayerUI layerList lastTargetLayer)
            (mode_tile "target_layer" 0)
            (mode_tile "new_width" 0)
            (set_tile "target_info" "Custom mode: choose a CFG target layer and type the GW to apply.")
            (setq selectedLayer lastTargetLayer)
            (setq widthList (AG:RefreshOldWidthUI selectedLayer))
            (AG:SelectOldWidthUI widthList lastOldWidth)
            (set_tile "new_width"
              (if (/= lastNewWidth "") lastNewWidth (nth 2 selectedRef)))
          )
          (progn
            (setq selectedLayer (nth 0 selectedRef))
            (setq widthList (AG:ApplyRefToUI selectedRef layerList customMode))
            (AG:SelectOldWidthUI widthList lastOldWidth)
          )
        )

        (setq AG:GWEDStage "connect dialog buttons")
        (action_tile
          "browse_cfg"
          "(progn
             (setq cfgPath (AG:PromptCfgWithMemory))
             (if cfgPath
               (progn
                 (AG:SaveRememberedCfg cfgPath)
                 (if (AG:CfgReadableP cfgPath)
                   (progn
                     (setq refs (AG:FindCfgRefs cfgPath))
                     (setq layerList (AG:AvailableCfgLayerNames refs))
                     (if (not layerList)
                       (setq layerList (list \"<No CFG layers in drawing>\"))
                     )
                     (set_tile \"cfg_status\" \"CFG memory active: this path will be reused on the next GWED run.\")
                   )
                   (progn
                     (setq refs (AG:FallbackRefs))
                     (setq AG:RefsFromCfg nil)
                     (setq layerList (AG:AvailableCfgLayerNames refs))
                     (if (not layerList)
                       (setq layerList (list \"<No CFG layers in drawing>\"))
                     )
                     (set_tile \"cfg_status\" \"Selected CFG was not readable; fallback reference is displayed.\")
                   )
                 )
                 (set_tile \"cfg_path\" cfgPath)
                 (AG:RefreshRefsUI refs)
                 (setq selectedRef (car refs))
                 (setq customMode (get_tile \"custom_mode\"))
                 (setq widthList (AG:ApplyRefToUI selectedRef layerList customMode))
               )
             )
           )"
        )

        (action_tile
          "ref_list"
          "(progn
             (setq refIndex (atoi $value))
             (setq selectedRef (nth refIndex refs))
             (setq customMode (get_tile \"custom_mode\"))
             (setq widthList (AG:ApplyRefToUI selectedRef layerList customMode))
           )"
        )

        (action_tile
          "custom_mode"
          "(progn
             (setq customMode $value)
             (setq refIndex (atoi (get_tile \"ref_list\")))
             (setq selectedRef (nth refIndex refs))
             (setq widthList (AG:SetCustomModeUI customMode selectedRef layerList))
           )"
        )

        (action_tile
          "target_layer"
          "(progn
             (setq customMode (get_tile \"custom_mode\"))
             (if (= customMode \"1\")
               (progn
                 (setq targetIndex (atoi $value))
                 (setq selectedLayer (nth targetIndex layerList))
                 (setq widthList (AG:RefreshOldWidthUI selectedLayer))
               )
             )
           )"
        )

        (action_tile "export" "(AG:ExportRefsCSV refs)")

        (action_tile
          "bulk_one"
          "(progn
             (setq customMode (get_tile \"custom_mode\"))
             (setq refIndex (atoi (get_tile \"ref_list\")))
             (setq selectedRef (nth refIndex refs))
             (setq newGWText (get_tile \"new_width\"))
             (setq bulkGWText (get_tile \"bulk_width\"))
             (setenv AG:GWED-BulkGWEnvKey bulkGWText)
             (setq targetIndex (atoi (get_tile \"target_layer\")))
             (setq selectedLayer (nth targetIndex layerList))
             (setq selectedWidthIndex (atoi (get_tile \"old_width\")))
             (setq oldWidthText (nth selectedWidthIndex widthList))
             (AG:SaveLastGUISettings customMode selectedRef selectedLayer oldWidthText newGWText)
             (done_dialog 3)
           )"
        )

        (action_tile
          "bulk_own"
          "(progn
             (setq customMode (get_tile \"custom_mode\"))
             (setq refIndex (atoi (get_tile \"ref_list\")))
             (setq selectedRef (nth refIndex refs))
             (setq newGWText (get_tile \"new_width\"))
             (setq targetIndex (atoi (get_tile \"target_layer\")))
             (setq selectedLayer (nth targetIndex layerList))
             (setq selectedWidthIndex (atoi (get_tile \"old_width\")))
             (setq oldWidthText (nth selectedWidthIndex widthList))
             (AG:SaveLastGUISettings customMode selectedRef selectedLayer oldWidthText newGWText)
             (done_dialog 4)
           )"
        )

        ;; Apply the selected settings and reopen the dialog.
        ;; This closes the dialog, modifies the drawing, then the while loop opens it again.
        (action_tile
          "gwed_apply"
          "(progn
             (setq customMode (get_tile \"custom_mode\"))
             (setq refIndex (atoi (get_tile \"ref_list\")))
             (setq selectedRef (nth refIndex refs))
             (if (= customMode \"1\")
               (progn
                 (setq targetIndex (atoi (get_tile \"target_layer\")))
                 (setq selectedLayer (nth targetIndex layerList))
                 (setq newGWText (get_tile \"new_width\"))
               )
               (progn
                 (setq selectedLayer (nth 0 selectedRef))
                 (setq newGWText (nth 2 selectedRef))
               )
             )
             (setq selectedWidthIndex (atoi (get_tile \"old_width\")))
             (setq oldWidthText (nth selectedWidthIndex widthList))
             (AG:SaveLastGUISettings customMode selectedRef selectedLayer oldWidthText newGWText)
             (done_dialog 2)
           )"
        )

        (action_tile "cancel" "(done_dialog 0)")

        (setq AG:GWEDStage "run dialog")
        (setq result (start_dialog))
        (unload_dialog dclId)

        (if (= result 2)
          (progn
            (cond
              ((or (not selectedLayer) (= selectedLayer ""))
                (alert "No target layer selected."))
              ((or (not oldWidthText) (= oldWidthText ""))
                (alert "No current drawing global width selected."))
              ((or (not newGWText) (= newGWText ""))
                (alert "No new global width entered."))
              (T
                (setq newGW (atof newGWText))
                (setq count (AG:ModifyPlineGW selectedLayer oldWidthText newGW))
                (alert
                  (strcat
                    "Apply complete.\n\n"
                    "Target layer: " selectedLayer "\n"
                    "Current global width found: " oldWidthText "\n"
                    "New GW applied: " (rtos newGW 2 6) "\n\n"
                    "Modified polylines: " (itoa count)
                  )
                )
              )
            )
          )
        )

        (if (= result 3)
          (progn
            (setq newGW (if bulkGWText (distof (AG:Trim bulkGWText) 2) nil))
            (if (or (not newGW) (< newGW 0.0))
            (alert "Enter a valid non-negative number in the 'One GW' field.")
            (progn
              (setq bulkStats (AG:BulkOneGW refs newGW))
              (alert
                (strcat
                  "Bulk one-GW apply complete.\n\n"
                  "CFG layers processed: " (itoa (length refs)) "\n"
                  "GW applied: " (rtos newGW 2 6) "\n"
                  "Modified polylines: " (itoa (nth 0 bulkStats)) "\n"
                  "Could not modify: " (itoa (nth 1 bulkStats))
                )
              )
            )
          )
          )
        )

        (if (= result 4)
          (progn
            (setq bulkStats (AG:BulkOwnGW refs))
            (alert
              (strcat
                "Bulk own-GW apply complete.\n\n"
                "CFG layers processed: " (itoa (length refs)) "\n"
                "Each layer used its CFG reference GW.\n"
                "Modified polylines: " (itoa (nth 0 bulkStats)) "\n"
                "Could not modify: " (itoa (nth 1 bulkStats))
              )
            )
          )
        )

        ;; Apply and both bulk buttons keep the dialog available.
        (if (member result '(2 3 4))
          (setq keepOpen T)
          (setq keepOpen nil)
        )
      )
    )
  )
  (princ)
)

(defun c:GWEDREF ( / cfgPath refs)
  ;; Use the remembered CFG for export too. Prompt only if the remembered file is missing/unreadable.
  (setq cfgPath (AG:GetUsableRememberedCfg))
  (if (not cfgPath)
    (setq cfgPath (AG:PromptCfgWithMemory))
  )

  (if (AG:CfgReadableP cfgPath)
    (progn
      (AG:SaveRememberedCfg cfgPath)
      (setq refs (AG:FindCfgRefs cfgPath))
    )
    (setq refs (AG:FallbackRefs))
  )
  (AG:ExportRefsCSV refs)
  (princ)
)

(princ "\nLoaded GWED - ArmaCAD Global Width Modifier by JK. Run GWED, GWEDREF, or GWEDCFGRESET.")
(princ)
