;;; ============================================================
;;; STRETCH_PLINE_ENDS.LSP  v8 UI
;;;
;;; - CC value is per-end (start has its own, end has its own)
;;; - CC button subtracts (CC * 2) from that end's length
;;; - All values remembered between runs (global vars)
;;; - Multi-select support
;;; - Segment length L = outer-edge measurement
;;;   Vertex draw length = L - (global_width / 2)
;;; - Devia lookup: target length is auto-reduced by devia
;;;   based on the polyline's global width
;;; ============================================================

;;; -- Persistent defaults (survive between runs in session) ----
(if (not *SPE-SV*) (setq *SPE-SV* 500.0))  ; start length
(if (not *SPE-EV*) (setq *SPE-EV* 500.0))  ; end length
(if (not *SPE-SC*) (setq *SPE-SC* 50.0))   ; start CC
(if (not *SPE-EC*) (setq *SPE-EC* 50.0))   ; end CC
(if (not *SPE-DS*) (setq *SPE-DS* "1"))    ; do start toggle
(if (not *SPE-DE*) (setq *SPE-DE* "1"))    ; do end toggle
(if (not *SPE-TMETHOD*) (setq *SPE-TMETHOD* "0")) ; 0=Stored ends, 1=Geometric endpoint
(if (not *SPE-GEOM*) (setq *SPE-GEOM* "0"))       ; 0=Left,1=Right,2=Top,3=Bottom,4=Shorter,5=Longer

;;; -- Devia lookup table ---------------------------------------
;;; Returns the devia deduction for a given global width.
;;; If width not found, returns 0.0 (no deduction).
(defun SPE:get-devia (gw / table match item)
  (setq table
    (list
      (cons 38.0 169.0)
      (cons 31.0 141.0)
      (cons 29.5 90.0)
      (cons 28.0 139.0)
      (cons 23.5  87.0)
      (cons 22.5  86.0)
      (cons 19.0  47.0)
      (cons 16.5  83.0)
      (cons 14.0  57.0)
      (cons 12.0  21.0)
      (cons  9.5  40.0)
      (cons  7.0  39.0)
    )
  )
  ;; Tolerance-based lookup avoids floating-point exact-match failures.
  (setq match nil)
  (foreach item table
    (if (and (null match) (equal gw (car item) 0.01))
      (setq match item)
    )
  )
  (if match (cdr match) 0.0)
)

;;; -- Write DCL ------------------------------------------------
(defun SPE:write-dcl (fname / f)
  (setq f (open fname "w"))
  (foreach ln (list
    "spe_dlg : dialog {"
    "  label = \"SPE - Bulk Hook Modifier\";"
    "  : text { key = \"selinfo\"; alignment = centered; }"

    "  : boxed_column {"
    "    label = \"Targeting\";"
    "    : radio_row {"
    "      : radio_button { key = \"stored\"; label = \"Stored START / END\"; }"
    "      : radio_button { key = \"geom\"; label = \"Geometric endpoint\"; }"
    "    }"
    "    : popup_list { key = \"gsel\"; label = \"Geometric target:\"; width = 28; }"
    "    : text { key = \"targethelp\"; width = 62; alignment = centered; }"
    "  }"

    "  : row {"
    "    : boxed_column {"
    "      label = \"START\";"
    "      : toggle { label = \"Modify START\"; key = \"ds\"; }"
    "      : edit_box { label = \"Target length:\"; key = \"sv\"; edit_width = 10; }"
    "      : row {"
    "        : button { label = \"100\"; key = \"s1\"; width = 5; }"
    "        : button { label = \"200\"; key = \"s2\"; width = 5; }"
    "        : button { label = \"300\"; key = \"s3\"; width = 5; }"
    "        : button { label = \"400\"; key = \"s4\"; width = 5; }"
    "        : button { label = \"500\"; key = \"s5\"; width = 5; }"
    "      }"
    "      : row {"
    "        : button { label = \"600\"; key = \"s6\"; width = 5; }"
    "        : button { label = \"700\"; key = \"s7\"; width = 5; }"
    "        : button { label = \"800\"; key = \"s8\"; width = 5; }"
    "        : button { label = \"900\"; key = \"s9\"; width = 5; }"
    "        : button { label = \"1000\"; key = \"s10\"; width = 5; }"
    "      }"
    "      : row {"
    "        : edit_box { label = \"CC:\"; key = \"sc\"; edit_width = 7; }"
    "        : button { label = \"Apply CC\"; key = \"scc\"; width = 10; }"
    "      }"
    "    }"

    "    : boxed_column {"
    "      label = \"END\";"
    "      : toggle { label = \"Modify END\"; key = \"de\"; }"
    "      : edit_box { label = \"Target length:\"; key = \"ev\"; edit_width = 10; }"
    "      : row {"
    "        : button { label = \"100\"; key = \"e1\"; width = 5; }"
    "        : button { label = \"200\"; key = \"e2\"; width = 5; }"
    "        : button { label = \"300\"; key = \"e3\"; width = 5; }"
    "        : button { label = \"400\"; key = \"e4\"; width = 5; }"
    "        : button { label = \"500\"; key = \"e5\"; width = 5; }"
    "      }"
    "      : row {"
    "        : button { label = \"600\"; key = \"e6\"; width = 5; }"
    "        : button { label = \"700\"; key = \"e7\"; width = 5; }"
    "        : button { label = \"800\"; key = \"e8\"; width = 5; }"
    "        : button { label = \"900\"; key = \"e9\"; width = 5; }"
    "        : button { label = \"1000\"; key = \"e10\"; width = 5; }"
    "      }"
    "      : row {"
    "        : edit_box { label = \"CC:\"; key = \"ec\"; edit_width = 7; }"
    "        : button { label = \"Apply CC\"; key = \"ecc\"; width = 10; }"
    "      }"
    "    }"
    "  }"

    "  : boxed_row {"
    "    label = \"Utilities\";"
    "    : button { label = \"START -> END\"; key = \"stoE\"; width = 14; }"
    "    : button { label = \"END -> START\"; key = \"etoS\"; width = 14; }"
    "    : button { label = \"Swap values\"; key = \"swap\"; width = 12; }"
    "  }"

    "  : text { label = \"Devia and bar-width corrections are automatic. One UNDO reverts the batch.\"; alignment = centered; }"
    "  : row {"
    "    : spacer { width = 1; }"
    "    : button { key = \"accept\"; label = \"APPLY\"; is_default = true; width = 14; fixed_width = true; }"
    "    : button { key = \"cancel\"; label = \"Cancel\"; is_cancel = true; width = 14; fixed_width = true; }"
    "    : spacer { width = 1; }"
    "  }"
    "}"
  ) (write-line ln f))
  (close f)
)

;;; -- UI state helper -----------------------------------------
(defun SPE:update-ui (/ geom g help)
  (setq geom (= (get_tile "geom") "1"))
  (mode_tile "gsel" (if geom 0 1))
  (mode_tile "ds" (if geom 1 0))
  (mode_tile "de" (if geom 1 0))
  (setq g (atoi (get_tile "gsel")))
  (setq help
    (if geom
      (nth g
        '("Per polyline: endpoint with smaller X. Uses START value if it resolves to START, END value if it resolves to END."
          "Per polyline: endpoint with larger X. Uses the corresponding START or END value."
          "Per polyline: endpoint with larger Y. Uses the corresponding START or END value."
          "Per polyline: endpoint with smaller Y. Uses the corresponding START or END value."
          "Per polyline: endpoint whose terminal segment is shorter."
          "Per polyline: endpoint whose terminal segment is longer."))
      "Use the START and END checkboxes. Check both to modify both ends."))
  (set_tile "targethelp" help)
)

;;; -- GUI ------------------------------------------------------
(defun SPE:get-params (selcount / df di sl el ds de tm gs rc a b c d)
  (setq df (strcat (getvar "TEMPPREFIX") "spe_dlg.dcl"))
  (SPE:write-dcl df)
  (setq di (load_dialog df))
  (if (not (new_dialog "spe_dlg" di))
    (progn (alert "Dialog load failed.") (unload_dialog di) nil)
    (progn
      (set_tile "selinfo" (strcat (itoa selcount) " polyline(s) selected"))
      (set_tile "sv" (rtos *SPE-SV* 2 4))
      (set_tile "ev" (rtos *SPE-EV* 2 4))
      (set_tile "sc" (rtos *SPE-SC* 2 4))
      (set_tile "ec" (rtos *SPE-EC* 2 4))
      (set_tile "ds" *SPE-DS*)
      (set_tile "de" *SPE-DE*)

      (start_list "gsel")
      (mapcar 'add_list '("LEFT" "RIGHT" "TOP" "BOTTOM" "SHORTER terminal segment" "LONGER terminal segment"))
      (end_list)
      (set_tile "gsel" *SPE-GEOM*)
      (if (= *SPE-TMETHOD* "1") (set_tile "geom" "1") (set_tile "stored" "1"))
      (SPE:update-ui)
      (action_tile "stored" "(SPE:update-ui)")
      (action_tile "geom" "(SPE:update-ui)")
      (action_tile "gsel" "(SPE:update-ui)")

      (action_tile "s1"  "(set_tile \"sv\" \"100\")")
      (action_tile "s2"  "(set_tile \"sv\" \"200\")")
      (action_tile "s3"  "(set_tile \"sv\" \"300\")")
      (action_tile "s4"  "(set_tile \"sv\" \"400\")")
      (action_tile "s5"  "(set_tile \"sv\" \"500\")")
      (action_tile "s6"  "(set_tile \"sv\" \"600\")")
      (action_tile "s7"  "(set_tile \"sv\" \"700\")")
      (action_tile "s8"  "(set_tile \"sv\" \"800\")")
      (action_tile "s9"  "(set_tile \"sv\" \"900\")")
      (action_tile "s10" "(set_tile \"sv\" \"1000\")")
      (action_tile "e1"  "(set_tile \"ev\" \"100\")")
      (action_tile "e2"  "(set_tile \"ev\" \"200\")")
      (action_tile "e3"  "(set_tile \"ev\" \"300\")")
      (action_tile "e4"  "(set_tile \"ev\" \"400\")")
      (action_tile "e5"  "(set_tile \"ev\" \"500\")")
      (action_tile "e6"  "(set_tile \"ev\" \"600\")")
      (action_tile "e7"  "(set_tile \"ev\" \"700\")")
      (action_tile "e8"  "(set_tile \"ev\" \"800\")")
      (action_tile "e9"  "(set_tile \"ev\" \"900\")")
      (action_tile "e10" "(set_tile \"ev\" \"1000\")")

      (action_tile "scc" "(set_tile \"sv\" (rtos (max 0.0 (- (atof (get_tile \"sv\")) (* (atof (get_tile \"sc\")) 2.0))) 2 4))")
      (action_tile "ecc" "(set_tile \"ev\" (rtos (max 0.0 (- (atof (get_tile \"ev\")) (* (atof (get_tile \"ec\")) 2.0))) 2 4))")
      (action_tile "stoE" "(set_tile \"ev\" (get_tile \"sv\"))(set_tile \"ec\" (get_tile \"sc\"))")
      (action_tile "etoS" "(set_tile \"sv\" (get_tile \"ev\"))(set_tile \"sc\" (get_tile \"ec\"))")
      (action_tile "same" "(set_tile \"ev\" (get_tile \"sv\"))(set_tile \"ec\" (get_tile \"sc\"))(set_tile \"ds\" \"1\")(set_tile \"de\" \"1\")")
      (action_tile "swap" "(setq a (get_tile \"sv\") b (get_tile \"ev\") c (get_tile \"sc\") d (get_tile \"ec\"))(set_tile \"sv\" b)(set_tile \"ev\" a)(set_tile \"sc\" d)(set_tile \"ec\" c)")

      (action_tile "accept"
        (strcat
          "(setq sl (atof (get_tile \"sv\"))"
          "      el (atof (get_tile \"ev\"))"
          "      ds (= (get_tile \"ds\") \"1\")"
          "      de (= (get_tile \"de\") \"1\")"
          "      tm (if (= (get_tile \"geom\") \"1\") 1 0)"
          "      gs (atoi (get_tile \"gsel\")))"
          "(setq *SPE-SV* sl *SPE-EV* el"
          "      *SPE-SC* (atof (get_tile \"sc\"))"
          "      *SPE-EC* (atof (get_tile \"ec\"))"
          "      *SPE-DS* (get_tile \"ds\")"
          "      *SPE-DE* (get_tile \"de\")"
          "      *SPE-TMETHOD* (itoa tm)"
          "      *SPE-GEOM* (get_tile \"gsel\"))"
          "(done_dialog 1)"))
      (action_tile "cancel" "(done_dialog 0)")
      (setq rc (start_dialog))
      (unload_dialog di)
      (if (= rc 1) (list sl el ds de tm gs) nil)
    )
  )
)

;;; -- Global width (group 43) ----------------------------------
(defun SPE:gw (en)
  (cond ((assoc 43 (entget en)) (abs (cdr (assoc 43 (entget en)))))
        (t 0.0))
)

;;; -- Vertex list (2-D points) ---------------------------------
(defun SPE:verts (en / vl)
  (setq vl nil)
  (foreach p (entget en)
    (if (= (car p) 10) (setq vl (append vl (list (cdr p)))))
  )
  vl
)

;;; -- Replace vertex idx and commit ----------------------------
(defun SPE:set-vert (en idx pt / ed cnt nl pr)
  (setq ed (entget en) cnt 0 nl nil)
  (foreach pr ed
    (if (= (car pr) 10)
      (progn
        (setq nl (append nl (list (if (= cnt idx) (cons 10 pt) pr))))
        (setq cnt (1+ cnt))
      )
      (setq nl (append nl (list pr)))
    )
  )
  (entmod nl)
  (entupd en)
)

;;; -- Compute new outer vertex position ------------------------
(defun SPE:stretch (inner outer target gw / dx dy d ux uy actual)
  (setq dx (- (car outer)  (car inner))
        dy (- (cadr outer) (cadr inner))
        d  (sqrt (+ (* dx dx) (* dy dy))))
  (if (< d 1e-10) (setq d 1e-10))
  (setq ux     (/ dx d)
        uy     (/ dy d)
        actual (max 0.0 (- target (/ gw 2.0))))  ; vertex dist = input - gw/2
  (list (+ (car inner) (* ux actual))
        (+ (cadr inner) (* uy actual)))
)

;;; -- Resolve which stored end(s) to modify -------------------
;;; tmethod 0 = stored START/END checkboxes
;;; tmethod 1 = one geometric endpoint chosen per polyline
;;; geom 0=Left,1=Right,2=Top,3=Bottom,4=Shorter,5=Longer
(defun SPE:resolve-target (vl tmethod geom ds de / n p0 p1 pn1 pn ls le)
  (setq n (length vl))
  (if (< n 2)
    (list nil nil)
    (if (= tmethod 0)
      (list ds de)
      (progn
        (setq p0  (nth 0 vl)
              p1  (nth 1 vl)
              pn1 (nth (- n 2) vl)
              pn  (nth (- n 1) vl)
              ls  (distance p0 p1)
              le  (distance pn1 pn))
        (cond
          ((= geom 0) (if (<= (car p0) (car pn)) (list T nil) (list nil T)))
          ((= geom 1) (if (>= (car p0) (car pn)) (list T nil) (list nil T)))
          ((= geom 2) (if (>= (cadr p0) (cadr pn)) (list T nil) (list nil T)))
          ((= geom 3) (if (<= (cadr p0) (cadr pn)) (list T nil) (list nil T)))
          ((= geom 4) (if (<= ls le) (list T nil) (list nil T)))
          ((= geom 5) (if (>= ls le) (list T nil) (list nil T)))
          (T (list ds de))
        )
      )
    )
  )
)

;;; -- Process one LWPOLYLINE -----------------------------------
(defun SPE:process (en sl el ds de tmethod geom / gw devia adj-sl adj-el vl n p0 p1 pn pn1 np d-before d-after resolved doS doE)
  (setq gw    (SPE:gw en)
        devia (SPE:get-devia gw)
        vl    (SPE:verts en)
        n     (length vl))

  ;; Resolve START/END for this individual polyline.
  (setq resolved (SPE:resolve-target vl tmethod geom ds de)
        doS      (car resolved)
        doE      (cadr resolved))

  ;; Apply devia deduction to both target lengths
  (setq adj-sl (max 0.0 (- sl devia))
        adj-el (max 0.0 (- el devia)))

  (if (not (= devia 0.0))
    (prompt (strcat "\n  Width=" (rtos gw 2 4)
                    "  Devia=" (rtos devia 2 4)
                    "  AdjStart=" (rtos adj-sl 2 4)
                    "  AdjEnd=" (rtos adj-el 2 4)))
    (prompt (strcat "\n  Width=" (rtos gw 2 4) "  (no devia for this width)"))
  )

  (if (< n 2)
    (prompt (strcat "\n  Skipped (< 2 vertices): " (cdr (assoc 5 (entget en)))))
    (progn
      (if doS
        (progn
          (setq p1 (nth 1 vl)
                p0 (nth 0 vl)
                d-before (sqrt (+ (expt (- (car p0) (car p1)) 2)
                                  (expt (- (cadr p0) (cadr p1)) 2)))
                np (SPE:stretch p1 p0 adj-sl gw))
          (SPE:set-vert en 0 np)
          (setq vl (SPE:verts en)
                d-after (sqrt (+ (expt (- (car (nth 0 vl)) (car (nth 1 vl))) 2)
                                 (expt (- (cadr (nth 0 vl)) (cadr (nth 1 vl))) 2))))
          (prompt (strcat "\n  START: before=" (rtos d-before 2 4)
                          "  target=" (rtos adj-sl 2 4)
                          "  after=" (rtos d-after 2 4)
                          "  gw=" (rtos gw 2 4)))
        )
      )
      (if doE
        (progn
          (setq vl  (SPE:verts en)
                n   (length vl)
                pn1 (nth (- n 2) vl)
                pn  (nth (- n 1) vl)
                d-before (sqrt (+ (expt (- (car pn) (car pn1)) 2)
                                  (expt (- (cadr pn) (cadr pn1)) 2)))
                np  (SPE:stretch pn1 pn adj-el gw))
          (SPE:set-vert en (1- n) np)
          (setq vl (SPE:verts en)
                n  (length vl)
                d-after (sqrt (+ (expt (- (car (nth (1- n) vl)) (car (nth (- n 2) vl))) 2)
                                 (expt (- (cadr (nth (1- n) vl)) (cadr (nth (- n 2) vl))) 2))))
          (prompt (strcat "\n  END:   before=" (rtos d-before 2 4)
                          "  target=" (rtos adj-el 2 4)
                          "  after=" (rtos d-after 2 4)
                          "  gw=" (rtos gw 2 4)))
        )
      )
    )
  )
)

;;; -- Main command ---------------------------------------------
(defun C:STRETCHENDS (/ par sl el ds de tmethod geom ss i cnt)
  (prompt "\nSelect LWPOLYLINEs to modify: ")
  (setq ss (ssget '((0 . "LWPOLYLINE"))))
  (if (null ss)
    (prompt "\nNothing selected.\n")
    (progn
      (setq par (SPE:get-params (sslength ss)))
      (if (null par)
        (prompt "\nCancelled - no geometry changed.\n")
        (progn
          (setq sl      (nth 0 par)
                el      (nth 1 par)
                ds      (nth 2 par)
                de      (nth 3 par)
                tmethod (nth 4 par)
                geom    (nth 5 par))
          (if (and (= tmethod 0) (not ds) (not de))
            (alert "Nothing to do - check START, END, or both.")
            (progn
              (command "_.UNDO" "_Begin")
              (setq i 0 cnt 0)
              (repeat (sslength ss)
                (SPE:process (ssname ss i) sl el ds de tmethod geom)
                (setq i (1+ i) cnt (1+ cnt)))
              (command "_.UNDO" "_End")
              (prompt (strcat "\nSPE complete - " (itoa cnt) " polyline(s) processed. Use UNDO once to revert the batch.\n"))
            )
          )
        )
      )
    )
  )
  (princ)
)

(defun C:SPE () (C:STRETCHENDS))
(prompt "\nSTRETCHENDS / SPE loaded.\n")
(princ)
;;; EOF
