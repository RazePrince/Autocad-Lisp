;===============================================================================
; JK VIEWPORT MOVE FOLLOWER
; Uses native AutoCAD viewport activation + ZOOM Center.
; Links are temporary for the current AutoCAD session only.
;
; Commands: VPF / VPFOLLOW and VM / VPMOVE
;===============================================================================

(vl-load-com)

(setq *JRM-VP6-LINKS* nil)
(setq *JRM-VP6-DX* "0.0")
(setq *JRM-VP6-DY* "0.0")
(setq *JRM-VP6-DZ* "0.0")
(setq *JRM-VP6-DCL* nil)

(defun JRM6:DocKey ()
  (strcase (strcat (getvar "DWGPREFIX") (getvar "DWGNAME")))
)

(defun JRM6:LayoutExists (name)
  (and name (member name (layoutlist)))
)

(defun JRM6:IsViewport (e / d n)
  (and e
       (setq d (entget e))
       (= (cdr (assoc 0 d)) "VIEWPORT")
       (setq n (cdr (assoc 69 d)))
       (> n 1))
)

(defun JRM6:FindLink (h / key hit x)
  (setq key (JRM6:DocKey) hit nil)
  (foreach x *JRM-VP6-LINKS*
    (if (and (= key (car x)) (= h (cadr x))) (setq hit x))
  )
  hit
)

(defun JRM6:CurrentLinks (/ key out x e)
  (setq key (JRM6:DocKey) out nil)
  (foreach x *JRM-VP6-LINKS*
    (if (= key (car x))
      (progn
        (setq e (handent (cadr x)))
        (if (JRM6:IsViewport e) (setq out (cons x out)))
      )
    )
  )
  (reverse out)
)

(defun JRM6:AddViewports (/ ss i e d h lay n added skipped)
  (setq added 0 skipped 0)
  (if (= 1 (getvar "TILEMODE"))
    (alert "Open a paper-space layout first.")
    (progn
      (princ "\nSelect viewport boundaries to add: ")
      (setq ss (ssget '((0 . "VIEWPORT"))))
      (if ss
        (progn
          (setq i 0)
          (repeat (sslength ss)
            (setq e (ssname ss i)
                  d (entget e)
                  h (cdr (assoc 5 d))
                  lay (cdr (assoc 410 d))
                  n (cdr (assoc 69 d)))
            (if (and (JRM6:IsViewport e) (not (JRM6:FindLink h)))
              (progn
                (setq *JRM-VP6-LINKS*
                  (cons (list (JRM6:DocKey) h lay n) *JRM-VP6-LINKS*))
                (setq added (1+ added)))
              (setq skipped (1+ skipped)))
            (setq i (1+ i)))
          (alert (strcat "Viewport list updated.\n\nAdded: " (itoa added)
                         "\nSkipped/already listed: " (itoa skipped))))
        (alert "No viewport selected.")))
  )
)

(defun JRM6:RemoveViewports (/ ss i e h key out x removed)
  (setq removed 0 key (JRM6:DocKey))
  (if (= 1 (getvar "TILEMODE"))
    (alert "Open a paper-space layout first.")
    (progn
      (princ "\nSelect viewport boundaries to remove: ")
      (setq ss (ssget '((0 . "VIEWPORT"))))
      (if ss
        (progn
          (setq i 0)
          (repeat (sslength ss)
            (setq e (ssname ss i) h (cdr (assoc 5 (entget e))) out nil)
            (foreach x *JRM-VP6-LINKS*
              (if (and (= key (car x)) (= h (cadr x)))
                (setq removed (1+ removed))
                (setq out (cons x out))))
            (setq *JRM-VP6-LINKS* (reverse out))
            (setq i (1+ i)))
          (alert (strcat "Removed: " (itoa removed))))
        (alert "No viewport selected.")))
  )
)

(defun JRM6:Clear (/ key out x n)
  (setq key (JRM6:DocKey) out nil n 0)
  (foreach x *JRM-VP6-LINKS*
    (if (= key (car x)) (setq n (1+ n)) (setq out (cons x out))))
  (setq *JRM-VP6-LINKS* (reverse out))
  (alert (strcat "Cleared: " (itoa n)))
)

(defun JRM6:Real (s / v)
  (setq v (distof s 2))
  (if v v 0.0)
)

(defun JRM6:SetViewportCenterNative (e dx dy dz / obj waslocked oldctr oldwcs newwcs viewsize result)
  (setq result nil obj (vlax-ename->vla-object e))
  (setq waslocked (= :vlax-true (vla-get-DisplayLocked obj)))
  (if waslocked (vla-put-DisplayLocked obj :vlax-false))

  ; VIEWCTR is in the active viewport DCS. Convert to WCS, add exact WCS delta,
  ; then use native ZOOM Center with the existing VIEWSIZE.
  (setq oldctr (getvar "VIEWCTR"))
  (setq oldwcs (trans (list (car oldctr) (cadr oldctr) 0.0) 2 0))
  (setq newwcs (list (+ (car oldwcs) dx)
                     (+ (cadr oldwcs) dy)
                     (+ (caddr oldwcs) dz)))
  (setq viewsize (getvar "VIEWSIZE"))

  (if (not (vl-catch-all-error-p
             (vl-catch-all-apply
               'vl-cmdf
               (list "_.ZOOM" "_C" "_non" newwcs viewsize))))
    (setq result T))

  (if waslocked (vla-put-DisplayLocked obj :vlax-true))
  result
)

(defun JRM6:ApplyDelta (dx dy dz / links oldtab oldtile oldcv item e lay n ok fail doc)
  (setq links (JRM6:CurrentLinks) ok 0 fail 0)
  (if (null links)
    (alert "No viewports are listed for this drawing.")
    (progn
      (setq doc (vla-get-ActiveDocument (vlax-get-acad-object))
            oldtab (getvar "CTAB")
            oldtile (getvar "TILEMODE")
            oldcv (getvar "CVPORT"))

      (setvar "TILEMODE" 0)
      (foreach item links
        (setq e (handent (cadr item)) lay (nth 2 item) n (nth 3 item))
        (if (and e (JRM6:IsViewport e) (JRM6:LayoutExists lay))
          (progn
            (setvar "CTAB" lay)
            (vl-cmdf "_.PSPACE")
            ; CVPORT can be assigned only while a layout is active.
            ; Enter model space first, then switch to the requested viewport number.
            (vl-cmdf "_.MSPACE")
            (if (not (vl-catch-all-error-p
                       (vl-catch-all-apply 'setvar (list "CVPORT" n))))
              (if (JRM6:SetViewportCenterNative e dx dy dz)
                (setq ok (1+ ok))
                (setq fail (1+ fail)))
              (setq fail (1+ fail))))
          (setq fail (1+ fail))))

      (vl-cmdf "_.PSPACE")
      (if (JRM6:LayoutExists oldtab) (setvar "CTAB" oldtab))
      (vla-Regen doc acAllViewports)
      (alert (strcat "Native viewport movement complete."
                     "\n\nDelta X: " (rtos dx 2 4)
                     "\nDelta Y: " (rtos dy 2 4)
                     "\nDelta Z: " (rtos dz 2 4)
                     "\n\nUpdated: " (itoa ok)
                     "\nFailed: " (itoa fail)
                     "\n\nA positive delta moves the viewed model center"
                     " in the positive model-space direction."))))
)

(defun JRM6:ListStrings (/ out x e d lay n h status)
  (setq out nil)
  (foreach x (JRM6:CurrentLinks)
    (setq h (cadr x) e (handent h))
    (if e
      (setq d (entget e) lay (cdr (assoc 410 d)) n (cdr (assoc 69 d)) status "OK")
      (setq lay (nth 2 x) n (nth 3 x) status "MISSING"))
    (setq out (cons (strcat lay " | VP " (itoa n) " | " status " | " h) out)))
  (reverse out)
)

(defun JRM6:WriteDCL (/ f)
  (setq *JRM-VP6-DCL* (vl-filename-mktemp "JRM_VP6.dcl"))
  (setq f (open *JRM-VP6-DCL* "w"))
  (write-line
"vp6 : dialog {
 label = \"JK Viewport Move Follower v6.3\";
 : boxed_column {
  label = \"Temporary viewport list\";
  : list_box { key = \"list\"; width = 76; height = 10; }
  : row {
   : button { key = \"add\"; label = \"Add Viewports\"; width = 18; }
   : button { key = \"remove\"; label = \"Remove Viewports\"; width = 18; }
   : button { key = \"clear\"; label = \"Clear List\"; width = 14; }
  }
 }
 : boxed_column {
  label = \"Automatic native MOVE\";
  : button { key = \"vpmove\"; label = \"MOVE MODEL OBJECTS + UPDATE VIEWPORTS\"; is_default = true; height = 2; }
  : text { label = \"Uses normal MOVE prompts and captures the exact WCS Delta X, Y and Z automatically.\"; }
 }
 : boxed_column {
  label = \"Manual displacement fallback\";
  : row {
   : edit_box { key = \"dx\"; label = \"Delta X:\"; edit_width = 14; }
   : edit_box { key = \"dy\"; label = \"Delta Y:\"; edit_width = 14; }
   : edit_box { key = \"dz\"; label = \"Delta Z:\"; edit_width = 14; }
  }
  : button { key = \"apply\"; label = \"Apply Entered Delta\"; height = 2; }
 }
 : boxed_column {
  label = \"Notes\";
  : text { label = \"Move the model objects normally, then enter the same WCS displacement here.\"; }
  : text { label = \"Example: MOVE @5000,-2000 -> X=5000, Y=-2000, Z=0.\"; }
  : text { label = \"Viewport position, size, scale, twist, clipping and layer overrides remain unchanged.\"; }
  : text { label = \"The program temporarily unlocks each viewport and restores its lock afterward.\"; }
  : text { label = \"The viewport list is session-only and is not saved in the DWG.\"; }
 }
 : row { : button { key = \"refresh\"; label = \"Refresh List\"; } : button { key = \"close\"; label = \"Close\"; is_cancel = true; } }
}"
    f)
  (close f)
  *JRM-VP6-DCL*
)

(defun JRM6:FillList (/ xs)
  (start_list "list")
  (setq xs (JRM6:ListStrings))
  (if xs (foreach s xs (add_list s)) (add_list "No viewports listed."))
  (end_list)
)

(defun c:VPFOLLOW (/ dcl id action done)
  (JRM6:WriteDCL)
  (setq dcl (load_dialog *JRM-VP6-DCL*))
  (if (not (new_dialog "vp6" dcl))
    (alert "Unable to open dialog.")
    (progn
      (set_tile "dx" *JRM-VP6-DX*)
      (set_tile "dy" *JRM-VP6-DY*)
      (set_tile "dz" *JRM-VP6-DZ*)
      (JRM6:FillList)
      (action_tile "vpmove" "(setq action \"vpmove\")(done_dialog 2)")
      (action_tile "add" "(setq *JRM-VP6-DX* (get_tile \"dx\") *JRM-VP6-DY* (get_tile \"dy\") *JRM-VP6-DZ* (get_tile \"dz\") action \"add\")(done_dialog 2)")
      (action_tile "remove" "(setq action \"remove\")(done_dialog 2)")
      (action_tile "clear" "(setq action \"clear\")(done_dialog 2)")
      (action_tile "refresh" "(setq action \"refresh\")(done_dialog 2)")
      (action_tile "apply" "(setq *JRM-VP6-DX* (get_tile \"dx\") *JRM-VP6-DY* (get_tile \"dy\") *JRM-VP6-DZ* (get_tile \"dz\") action \"apply\")(done_dialog 2)")
      (action_tile "close" "(setq action \"close\")(done_dialog 0)")
      (setq done (start_dialog))
      (unload_dialog dcl)
      (vl-file-delete *JRM-VP6-DCL*)
      (cond
        ((= action "vpmove") (c:VPMOVE) (c:VPFOLLOW))
        ((= action "add") (JRM6:AddViewports) (c:VPFOLLOW))
        ((= action "remove") (JRM6:RemoveViewports) (c:VPFOLLOW))
        ((= action "clear") (JRM6:Clear) (c:VPFOLLOW))
        ((= action "refresh") (c:VPFOLLOW))
        ((= action "apply")
          (JRM6:ApplyDelta (JRM6:Real *JRM-VP6-DX*)
                          (JRM6:Real *JRM-VP6-DY*)
                          (JRM6:Real *JRM-VP6-DZ*))
          (c:VPFOLLOW)))))
  (princ)
)


(defun JRM6:MoveSelectionAndUpdate (/ ss bp tp bpw tpw dx dy dz oldecho moved)
  (setq moved nil)
  (cond
    ((/= 1 (getvar "TILEMODE"))
     (alert "Run VPMOVE from the Model tab.\n\nThe listed layout viewports will be updated automatically."))
    ((null (JRM6:CurrentLinks))
     (alert "No viewports are listed for this drawing.\n\nOpen a layout, run VPFOLLOW, and add the required viewports first."))
    (T
     (princ "\nSelect model-space objects to move: ")
     (setq ss (ssget))
     (if ss
       (progn
         (setq bp (getpoint "\nSpecify base point: "))
         (if bp
           (progn
             (setq tp (getpoint bp "\nSpecify second point or displacement: "))
             (if tp
               (progn
                 ; getpoint returns points in the current UCS. Convert both to WCS
                 ; so the viewport movement always uses true model coordinates.
                 (setq bpw (trans bp 1 0)
                       tpw (trans tp 1 0)
                       dx (- (car tpw) (car bpw))
                       dy (- (cadr tpw) (cadr bpw))
                       dz (- (caddr tpw) (caddr bpw)))

                 (setq oldecho (getvar "CMDECHO"))
                 (setvar "CMDECHO" 0)
                 (if (not
                       (vl-catch-all-error-p
                         (vl-catch-all-apply
                           'vl-cmdf
                           (list "_.MOVE" ss "" "_non" bp "_non" tp))))
                   (setq moved T))
                 (setvar "CMDECHO" oldecho)

                 (if moved
                   (progn
                     (princ
                       (strcat
                         "\nMOVE displacement captured in WCS:"
                         "\n  Delta X = " (rtos dx 2 4)
                         "\n  Delta Y = " (rtos dy 2 4)
                         "\n  Delta Z = " (rtos dz 2 4)))
                     (JRM6:ApplyDelta dx dy dz))
                   (alert "The MOVE command was cancelled or could not be completed.")))
               (princ "\nMOVE cancelled.")))
           (princ "\nMOVE cancelled.")))
       (princ "\nNothing selected."))))
  (princ)
)

(defun c:VPMOVE ()
  (JRM6:MoveSelectionAndUpdate)
  (princ)
)

(defun c:VPDELTA (/ dx dy dz)
  (setq dx (getreal "\nDelta X <0>: "))
  (setq dy (getreal "\nDelta Y <0>: "))
  (setq dz (getreal "\nDelta Z <0>: "))
  (JRM6:ApplyDelta (if dx dx 0.0) (if dy dy 0.0) (if dz dz 0.0))
  (princ)
)

(defun c:VPF ()
  (c:VPFOLLOW)
  (princ)
)

(defun c:VM ()
  (c:VPMOVE)
  (princ)
)

(princ "\nJK Viewport Move Follower v6.3 loaded. Type VPF or VM.")
(princ)
