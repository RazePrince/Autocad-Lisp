; REBAR_SECTION_GUI_V4.lsp
; ============================================================
; REBAR SECTION GUI V4
;
; Supports MULTIPLE reinforcement layers:
;   TOP:    T1, T2, T3
;   BOTTOM: B1, B2, B3
; Each layer has its own:
;   - Enable toggle
;   - Diameter
;   - Quantity
;
; SKR:
;   - One combined side/intermediate group
;   - Same diameter and qty per side
;   - Layer name: SKR
;
; Stirrup:
;   Final verified table
;   Quantity supported. Each stirrup is complete and gets progressively smaller in WIDTH only.
;
; Commands:
;   RBGUI
;   REBARSEC
; ============================================================

(setq *rb4-sizes* '("10" "12" "16" "20" "25" "32"))

(defun rb4:st-data (n)
  (cond
    ((= n 10) (list 12.0 26.0 132.0))
    ((= n 12) (list 14.0 32.0 159.0))
    ((= n 16) (list 19.0 59.5 229.0))
    ((= n 20) (list 23.5 86.75 299.0))
    ((= n 25) (list 29.5 89.75 355.0))
    ((= n 32) (list 38.0 169.0 508.0))
    (T nil)
  )
)

(defun rb4:dia (n)
  (cond
    ((= n 10) 12.0)
    ((= n 12) 14.0)
    ((= n 16) 19.0)
    ((= n 20) 23.5)
    ((= n 25) 29.5)
    ((= n 32) 38.0)
    (T (float n))
  )
)

(defun rb4:make-layer (name / old)
  (if (not (tblsearch "LAYER" name))
    (progn
      (setq old (getvar "CLAYER"))
      (command "_.-LAYER" "_M" name "")
      (setvar "CLAYER" old)
    )
  )
  name
)

(defun rb4:circle (pt dia layer)
  (entmakex
    (list
      '(0 . "CIRCLE")
      '(100 . "AcDbEntity")
      (cons 8 layer)
      '(100 . "AcDbCircle")
      (cons 10 (list (car pt) (cadr pt) 0.0))
      (cons 40 (/ dia 2.0))
      '(210 0.0 0.0 1.0)
    )
  )
)

(defun rb4:rect (xmin ymin xmax ymax layer)
  (entmakex
    (list
      '(0 . "LWPOLYLINE")
      '(100 . "AcDbEntity")
      (cons 8 layer)
      '(100 . "AcDbPolyline")
      '(90 . 4)
      '(70 . 1)
      (cons 10 (list xmin ymin))
      (cons 10 (list xmax ymin))
      (cons 10 (list xmax ymax))
      (cons 10 (list xmin ymax))
      '(210 0.0 0.0 1.0)
    )
  )
)

(defun rb4:add-vtx (data p bulge)
  (append data
    (list
      (cons 10 (list (car p) (cadr p)))
      (cons 42 bulge)
    )
  )
)

(defun rb4:make-poly (pts bulges width layer / data i)
  (setq data
    (list
      '(0 . "LWPOLYLINE")
      '(100 . "AcDbEntity")
      (cons 8 layer)
      '(100 . "AcDbPolyline")
      (cons 90 (length pts))
      '(70 . 0)
      (cons 43 width)
      '(38 . 0.0)
      '(210 0.0 0.0 1.0)
    )
  )
  (setq i 0)
  (while (< i (length pts))
    (setq data (rb4:add-vtx data (nth i pts) (nth i bulges)))
    (setq i (1+ i))
  )
  (entmakex data)
)

(defun rb4:interp (p1 p2 count / out i f)
  (setq out '())
  (cond
    ((<= count 0) '())
    ((= count 1)
      (list
        (list
          (/ (+ (car p1) (car p2)) 2.0)
          (/ (+ (cadr p1) (cadr p2)) 2.0)
        )
      )
    )
    (T
      (setq i 0)
      (while (< i count)
        (setq f (/ (float i) (float (1- count))))
        (setq out
          (append out
            (list
              (list
                (+ (car p1) (* f (- (car p2) (car p1))))
                (+ (cadr p1) (* f (- (cadr p2) (cadr p1))))
              )
            )
          )
        )
        (setq i (1+ i))
      )
      out
    )
  )
)

(defun rb4:add-bars (p1 p2 count dia layer / pts p)
  (setq pts (rb4:interp p1 p2 count))
  (foreach p pts (rb4:circle p dia layer))
)

(defun rb4:add-intermediate (x y1 y2 count dia layer / pts)
  (if (> count 0)
    (progn
      (setq pts (rb4:interp (list x y1) (list x y2) (+ count 2)))
      (setq pts (cdr pts))
      (setq pts (reverse (cdr (reverse pts))))
      (foreach p pts (rb4:circle p dia layer))
    )
  )
)


(defun rb4:draw-stirrup-cl (n xl yb xr yt /
                             dat w r hook straight maxTail
                             rt2 q tailproj
                             s1 c1 e1 t1 tr1 tr2 br1 br2 bl1 bl2
                             s2 c2 e2 t2 pts bulges layer)
  ; Draw the finalized stirrup from its CENTERLINE rectangle.
  ; All stirrups use exactly the same hook/bend construction.

  (setq dat (rb4:st-data n))
  (setq w (nth 0 dat))
  (setq r (nth 1 dat))
  (setq hook (nth 2 dat))

  (if (or (<= (- xr xl) (* 2.0 r))
          (<= (- yt yb) (* 2.0 r)))
    nil
    (progn
      (setq straight (- hook r (/ w 2.0)))
      (if (< straight 0.0) (setq straight 0.0))

      ; Never shorten the hook on smaller stirrups.
      (setq maxTail straight)

      (setq rt2 1.4142135623730951)
      (setq q (/ r rt2))
      (setq tailproj (/ maxTail rt2))

      (setq s1 (list (+ xl r) yt))
      (setq c1 (list (car s1) (- (cadr s1) r)))
      (setq e1 (list (- (car c1) q) (- (cadr c1) q)))
      (setq t1 (list (+ (car e1) tailproj) (- (cadr e1) tailproj)))

      (setq tr1 (list (- xr r) yt))
      (setq tr2 (list xr (- yt r)))
      (setq br1 (list xr (+ yb r)))
      (setq br2 (list (- xr r) yb))
      (setq bl1 (list (+ xl r) yb))
      (setq bl2 (list xl (+ yb r)))

      (setq s2 (list xl (- yt r)))
      (setq c2 (list (+ (car s2) r) (cadr s2)))
      (setq e2 (list (+ (car c2) q) (+ (cadr c2) q)))
      (setq t2 (list (+ (car e2) tailproj) (- (cadr e2) tailproj)))

      (setq pts (list t1 e1 s1 tr1 tr2 br1 br2 bl1 bl2 s2 e2 t2))
      (setq bulges
        (list
          0.0 -0.6681786379192989
          0.0 -0.4142135623730951
          0.0 -0.4142135623730951
          0.0 -0.4142135623730951
          0.0 -0.6681786379192989
          0.0 0.0
        )
      )

      (setq layer (strcat "S-RBAR-T" (itoa n)))
      (rb4:make-layer layer)
      (rb4:make-poly pts bulges w layer)
    )
  )
)

(defun rb4:draw-stirrup (n cover xmin ymin xmax ymax /
                          dat w xl xr yb yt)
  ; Standard outer stirrup from concrete boundaries.
  (setq dat (rb4:st-data n))
  (setq w (nth 0 dat))

  (setq xl (+ xmin cover (/ w 2.0)))
  (setq xr (- xmax cover (/ w 2.0)))
  (setq yb (+ ymin cover (/ w 2.0)))
  (setq yt (- ymax cover (/ w 2.0)))

  (rb4:draw-stirrup-cl n xl yb xr yt)
)

(defun rb4:write-dcl (/ fn f)
  (setq fn (strcat (getvar "TEMPPREFIX") "rebar_section_gui_v4.dcl"))
  (setq f (open fn "w"))

  (write-line "rb4 : dialog {" f)
  (write-line " label = \"Rebar Section Generator V4\";" f)

  (write-line " : boxed_column {" f)
  (write-line "  label = \"STIRRUP\";" f)
  (write-line "  : row {" f)
  (write-line "   : text { label = \"Size\"; width = 12; }" f)
  (write-line "   : popup_list { key = \"st\"; width = 10; }" f)
  (write-line "   : text { label = \"Cover\"; width = 10; }" f)
  (write-line "   : edit_box { key = \"cover\"; edit_width = 8; value = \"25\"; }" f)
  (write-line "  }" f)
  (write-line "  : row {" f)
  (write-line "   : text { label = \"No. of stirrups\"; width = 22; }" f)
  (write-line "   : edit_box { key = \"st_qty\"; edit_width = 8; value = \"1\"; }" f)
  (write-line "  }" f)
  (write-line " }" f)

  ; TOP
  (write-line " : boxed_column {" f)
  (write-line "  label = \"TOP REINFORCEMENT\";" f)

  (write-line "  : row {" f)
  (write-line "   : toggle { key = \"t1_on\"; label = \"T1\"; value = \"1\"; width = 8; }" f)
  (write-line "   : text { label = \"Dia\"; width = 5; }" f)
  (write-line "   : popup_list { key = \"t1_dia\"; width = 9; }" f)
  (write-line "   : text { label = \"Qty\"; width = 5; }" f)
  (write-line "   : edit_box { key = \"t1_qty\"; edit_width = 5; value = \"4\"; }" f)
  (write-line "  }" f)

  (write-line "  : row {" f)
  (write-line "   : toggle { key = \"t2_on\"; label = \"T2\"; value = \"0\"; width = 8; }" f)
  (write-line "   : text { label = \"Dia\"; width = 5; }" f)
  (write-line "   : popup_list { key = \"t2_dia\"; width = 9; }" f)
  (write-line "   : text { label = \"Qty\"; width = 5; }" f)
  (write-line "   : edit_box { key = \"t2_qty\"; edit_width = 5; value = \"4\"; }" f)
  (write-line "  }" f)

  (write-line "  : row {" f)
  (write-line "   : toggle { key = \"t3_on\"; label = \"T3\"; value = \"0\"; width = 8; }" f)
  (write-line "   : text { label = \"Dia\"; width = 5; }" f)
  (write-line "   : popup_list { key = \"t3_dia\"; width = 9; }" f)
  (write-line "   : text { label = \"Qty\"; width = 5; }" f)
  (write-line "   : edit_box { key = \"t3_qty\"; edit_width = 5; value = \"4\"; }" f)
  (write-line "  }" f)
  (write-line " }" f)

  ; BOTTOM
  (write-line " : boxed_column {" f)
  (write-line "  label = \"BOTTOM REINFORCEMENT\";" f)

  (write-line "  : row {" f)
  (write-line "   : toggle { key = \"b1_on\"; label = \"B1\"; value = \"1\"; width = 8; }" f)
  (write-line "   : text { label = \"Dia\"; width = 5; }" f)
  (write-line "   : popup_list { key = \"b1_dia\"; width = 9; }" f)
  (write-line "   : text { label = \"Qty\"; width = 5; }" f)
  (write-line "   : edit_box { key = \"b1_qty\"; edit_width = 5; value = \"4\"; }" f)
  (write-line "  }" f)

  (write-line "  : row {" f)
  (write-line "   : toggle { key = \"b2_on\"; label = \"B2\"; value = \"0\"; width = 8; }" f)
  (write-line "   : text { label = \"Dia\"; width = 5; }" f)
  (write-line "   : popup_list { key = \"b2_dia\"; width = 9; }" f)
  (write-line "   : text { label = \"Qty\"; width = 5; }" f)
  (write-line "   : edit_box { key = \"b2_qty\"; edit_width = 5; value = \"4\"; }" f)
  (write-line "  }" f)

  (write-line "  : row {" f)
  (write-line "   : toggle { key = \"b3_on\"; label = \"B3\"; value = \"0\"; width = 8; }" f)
  (write-line "   : text { label = \"Dia\"; width = 5; }" f)
  (write-line "   : popup_list { key = \"b3_dia\"; width = 9; }" f)
  (write-line "   : text { label = \"Qty\"; width = 5; }" f)
  (write-line "   : edit_box { key = \"b3_qty\"; edit_width = 5; value = \"4\"; }" f)
  (write-line "  }" f)
  (write-line " }" f)

  ; SKR
  (write-line " : boxed_column {" f)
  (write-line "  label = \"SKR - BOTH SIDES\";" f)
  (write-line "  : row {" f)
  (write-line "   : toggle { key = \"skr_on\"; label = \"SKR\"; value = \"1\"; width = 8; }" f)
  (write-line "   : text { label = \"Dia\"; width = 5; }" f)
  (write-line "   : popup_list { key = \"skr_dia\"; width = 9; }" f)
  (write-line "   : text { label = \"Qty / side\"; width = 10; }" f)
  (write-line "   : edit_box { key = \"skr_qty\"; edit_width = 5; value = \"1\"; }" f)
  (write-line "  }" f)
  (write-line " }" f)

  (write-line " : toggle { key = \"concrete\"; label = \"Draw concrete boundary\"; value = \"1\"; }" f)
  (write-line " spacer;" f)
  (write-line " ok_cancel;" f)
  (write-line "}" f)

  (close f)
  fn
)

(defun rb4:fill-list (key)
  (start_list key)
  (mapcar 'add_list *rb4-sizes*)
  (end_list)
)

(defun rb4:tile-size (key)
  (atoi (nth (atoi (get_tile key)) *rb4-sizes*))
)

(defun rb4:dialog (/ fn id res)
  (setq fn (rb4:write-dcl))
  (setq id (load_dialog fn))

  (if (< id 0)
    0
    (if (not (new_dialog "rb4" id))
      (progn (unload_dialog id) 0)
      (progn
        (rb4:fill-list "st")
        (rb4:fill-list "t1_dia")
        (rb4:fill-list "t2_dia")
        (rb4:fill-list "t3_dia")
        (rb4:fill-list "b1_dia")
        (rb4:fill-list "b2_dia")
        (rb4:fill-list "b3_dia")
        (rb4:fill-list "skr_dia")

        ; defaults
        (set_tile "st" "2")
        (set_tile "t1_dia" "4")
        (set_tile "t2_dia" "3")
        (set_tile "t3_dia" "2")
        (set_tile "b1_dia" "4")
        (set_tile "b2_dia" "3")
        (set_tile "b3_dia" "2")
        (set_tile "skr_dia" "2")

        (action_tile "accept"
          "(setq
            *rb4-st* (rb4:tile-size \"st\")
            *rb4-cover* (atof (get_tile \"cover\"))
            *rb4-st-qty* (max 1 (atoi (get_tile \"st_qty\")))

            *rb4-t1-on* (= (get_tile \"t1_on\") \"1\")
            *rb4-t1-dia* (rb4:tile-size \"t1_dia\")
            *rb4-t1-qty* (max 0 (atoi (get_tile \"t1_qty\")))

            *rb4-t2-on* (= (get_tile \"t2_on\") \"1\")
            *rb4-t2-dia* (rb4:tile-size \"t2_dia\")
            *rb4-t2-qty* (max 0 (atoi (get_tile \"t2_qty\")))

            *rb4-t3-on* (= (get_tile \"t3_on\") \"1\")
            *rb4-t3-dia* (rb4:tile-size \"t3_dia\")
            *rb4-t3-qty* (max 0 (atoi (get_tile \"t3_qty\")))

            *rb4-b1-on* (= (get_tile \"b1_on\") \"1\")
            *rb4-b1-dia* (rb4:tile-size \"b1_dia\")
            *rb4-b1-qty* (max 0 (atoi (get_tile \"b1_qty\")))

            *rb4-b2-on* (= (get_tile \"b2_on\") \"1\")
            *rb4-b2-dia* (rb4:tile-size \"b2_dia\")
            *rb4-b2-qty* (max 0 (atoi (get_tile \"b2_qty\")))

            *rb4-b3-on* (= (get_tile \"b3_on\") \"1\")
            *rb4-b3-dia* (rb4:tile-size \"b3_dia\")
            *rb4-b3-qty* (max 0 (atoi (get_tile \"b3_qty\")))

            *rb4-skr-on* (= (get_tile \"skr_on\") \"1\")
            *rb4-skr-dia* (rb4:tile-size \"skr_dia\")
            *rb4-skr-qty* (max 0 (atoi (get_tile \"skr_qty\")))

            *rb4-concrete* (= (get_tile \"concrete\") \"1\")
          )
          (done_dialog 1)"
        )
        (action_tile "cancel" "(done_dialog 0)")
        (setq res (start_dialog))
        (unload_dialog id)
        res
      )
    )
  )
)

(defun rb4:draw-top-layer (layerName nominal qty offsetIndex
                            xmin xmax ymax cover stW /
                            d y x1 x2)
  (setq d (rb4:dia nominal))
  ; Each additional top layer moves downward by:
  ; previous spacing approximation = max dia + 25 mm clear
  (setq y (- ymax cover stW (/ d 2.0) (* offsetIndex (+ d 25.0))))
  (setq x1 (+ xmin cover stW (/ d 2.0)))
  (setq x2 (- xmax cover stW (/ d 2.0)))
  (rb4:make-layer layerName)
  (rb4:add-bars (list x1 y) (list x2 y) qty d layerName)
)

(defun rb4:draw-bottom-layer (layerName nominal qty offsetIndex
                               xmin xmax ymin cover stW /
                               d y x1 x2)
  (setq d (rb4:dia nominal))
  (setq y (+ ymin cover stW (/ d 2.0) (* offsetIndex (+ d 25.0))))
  (setq x1 (+ xmin cover stW (/ d 2.0)))
  (setq x2 (- xmax cover stW (/ d 2.0)))
  (rb4:make-layer layerName)
  (rb4:add-bars (list x1 y) (list x2 y) qty d layerName)
)










(defun rb4:governing-bar-info (/ cnt dia bestCnt bestDia)
  ; Return (quantity effective-diameter) for the enabled horizontal
  ; reinforcement layer having the greatest quantity.
  ; If quantities tie, use the larger effective diameter.

  (setq bestCnt 0)
  (setq bestDia 0.0)

  (if *rb4-t1-on*
    (progn
      (setq cnt *rb4-t1-qty*)
      (setq dia (rb4:dia *rb4-t1-dia*))
      (if (or (> cnt bestCnt) (and (= cnt bestCnt) (> dia bestDia)))
        (progn (setq bestCnt cnt) (setq bestDia dia))
      )
    )
  )

  (if *rb4-t2-on*
    (progn
      (setq cnt *rb4-t2-qty*)
      (setq dia (rb4:dia *rb4-t2-dia*))
      (if (or (> cnt bestCnt) (and (= cnt bestCnt) (> dia bestDia)))
        (progn (setq bestCnt cnt) (setq bestDia dia))
      )
    )
  )

  (if *rb4-t3-on*
    (progn
      (setq cnt *rb4-t3-qty*)
      (setq dia (rb4:dia *rb4-t3-dia*))
      (if (or (> cnt bestCnt) (and (= cnt bestCnt) (> dia bestDia)))
        (progn (setq bestCnt cnt) (setq bestDia dia))
      )
    )
  )

  (if *rb4-b1-on*
    (progn
      (setq cnt *rb4-b1-qty*)
      (setq dia (rb4:dia *rb4-b1-dia*))
      (if (or (> cnt bestCnt) (and (= cnt bestCnt) (> dia bestDia)))
        (progn (setq bestCnt cnt) (setq bestDia dia))
      )
    )
  )

  (if *rb4-b2-on*
    (progn
      (setq cnt *rb4-b2-qty*)
      (setq dia (rb4:dia *rb4-b2-dia*))
      (if (or (> cnt bestCnt) (and (= cnt bestCnt) (> dia bestDia)))
        (progn (setq bestCnt cnt) (setq bestDia dia))
      )
    )
  )

  (if *rb4-b3-on*
    (progn
      (setq cnt *rb4-b3-qty*)
      (setq dia (rb4:dia *rb4-b3-dia*))
      (if (or (> cnt bestCnt) (and (= cnt bestCnt) (> dia bestDia)))
        (progn (setq bestCnt cnt) (setq bestDia dia))
      )
    )
  )

  (list bestCnt bestDia)
)

(defun rb4:draw-stirrups-progressive (n qty cover xmin ymin xmax ymax /
                                       dat sw
                                       info barCount barDia
                                       firstBarX lastBarX barStep
                                       outerYB outerYT
                                       i leftIndex rightIndex
                                       leftBarX rightBarX
                                       xl xr
                                       ent lastEnt maxPossible)
  ; ------------------------------------------------------------
  ; CORRECT BAR-PAIR STIRRUP METHOD
  ;
  ; Example: 4 bars
  ;
  ;       1        2        3        4
  ;       o--------o--------o--------o
  ;
  ; Stirrup 1 wraps bars 1 and 4.
  ; Stirrup 2 wraps bars 2 and 3.
  ;
  ; IMPORTANT:
  ; The vertical stirrup centerline is placed so that the INNER
  ; FACE of the stirrup touches the OUTER FACE of the selected bar:
  ;
  ; left leg CL  = left bar CL  - barDia/2 - stirrupWidth/2
  ; right leg CL = right bar CL + barDia/2 + stirrupWidth/2
  ;
  ; Therefore the inner stirrup moves inward on BOTH sides.
  ; No sharing of the outer right leg.
  ;
  ; All stirrups use the same top/bottom centerlines and the same
  ; finalized hook geometry.
  ; ------------------------------------------------------------

  (if (< qty 1) (setq qty 1))

  (setq dat (rb4:st-data n))
  (setq sw (nth 0 dat))

  (setq info (rb4:governing-bar-info))
  (setq barCount (nth 0 info))
  (setq barDia   (nth 1 info))

  ; Common vertical limits = the outer stirrup centerline levels.
  (setq outerYB (+ ymin cover (/ sw 2.0)))
  (setq outerYT (- ymax cover (/ sw 2.0)))

  (if (< barCount 2)
    (rb4:draw-stirrup n cover xmin ymin xmax ymax)

    (progn
      ; EXACT same X positions used by the actual top/bottom layer.
      (setq firstBarX (+ xmin cover sw (/ barDia 2.0)))
      (setq lastBarX  (- xmax cover sw (/ barDia 2.0)))

      (setq barStep
        (/ (- lastBarX firstBarX)
           (float (1- barCount)))
      )

      ; Each stirrup level consumes one bar from each side.
      (setq maxPossible (/ barCount 2))

      (if (> qty maxPossible)
        (progn
          (prompt
            (strcat
              "\n"
              (itoa barCount)
              " bars allow "
              (itoa maxPossible)
              " complete bar-pair stirrup(s). Quantity reduced automatically."
            )
          )
          (setq qty maxPossible)
        )
      )

      (setq i 0)
      (setq lastEnt nil)

      (while (< i qty)
        (setq leftIndex i)
        (setq rightIndex (- (1- barCount) i))

        (setq leftBarX
          (+ firstBarX (* leftIndex barStep))
        )
        (setq rightBarX
          (+ firstBarX (* rightIndex barStep))
        )

        ; Stirrup CENTERLINES immediately outside the selected bars.
        (setq xl
          (- leftBarX (/ barDia 2.0) (/ sw 2.0))
        )
        (setq xr
          (+ rightBarX (/ barDia 2.0) (/ sw 2.0))
        )

        (setq ent
          (rb4:draw-stirrup-cl
            n
            xl
            outerYB
            xr
            outerYT
          )
        )

        (if ent
          (setq lastEnt ent)
          (prompt
            (strcat
              "\nStirrup around bar pair "
              (itoa (1+ leftIndex))
              " - "
              (itoa (1+ rightIndex))
              " could not be created."
            )
          )
        )

        (setq i (1+ i))
      )

      lastEnt
    )
  )
)

(defun rb4:run (/ ok p1 p2 xmin xmax ymin ymax stEnt stDat stW
                   skrD lx rx y1 y2)
  (setq ok (rb4:dialog))
  (if (= ok 1)
    (progn
      (setq p1 (getpoint "\nPick first concrete section corner: "))
      (if p1
        (progn
          (setq p2 (getcorner p1 "\nPick opposite concrete section corner: "))
          (if p2
            (progn
              (setq xmin (min (car p1) (car p2)))
              (setq xmax (max (car p1) (car p2)))
              (setq ymin (min (cadr p1) (cadr p2)))
              (setq ymax (max (cadr p1) (cadr p2)))

              (if *rb4-concrete*
                (progn
                  (rb4:make-layer "CONCRETE-SECTION")
                  (rb4:rect xmin ymin xmax ymax "CONCRETE-SECTION")
                )
              )

              (setq stEnt
                (rb4:draw-stirrups-progressive
                  *rb4-st*
                  *rb4-st-qty*
                  *rb4-cover*
                  xmin ymin xmax ymax
                )
              )

              (if (null stEnt)
                (prompt "\nSection too small for selected stirrup.")
                (progn
                  (setq stDat (rb4:st-data *rb4-st*))
                  (setq stW (nth 0 stDat))

                  ; TOP layers
                  (if *rb4-t1-on*
                    (rb4:draw-top-layer "T1" *rb4-t1-dia* *rb4-t1-qty* 0
                      xmin xmax ymax *rb4-cover* stW))
                  (if *rb4-t2-on*
                    (rb4:draw-top-layer "T2" *rb4-t2-dia* *rb4-t2-qty* 1
                      xmin xmax ymax *rb4-cover* stW))
                  (if *rb4-t3-on*
                    (rb4:draw-top-layer "T3" *rb4-t3-dia* *rb4-t3-qty* 2
                      xmin xmax ymax *rb4-cover* stW))

                  ; BOTTOM layers
                  (if *rb4-b1-on*
                    (rb4:draw-bottom-layer "B1" *rb4-b1-dia* *rb4-b1-qty* 0
                      xmin xmax ymin *rb4-cover* stW))
                  (if *rb4-b2-on*
                    (rb4:draw-bottom-layer "B2" *rb4-b2-dia* *rb4-b2-qty* 1
                      xmin xmax ymin *rb4-cover* stW))
                  (if *rb4-b3-on*
                    (rb4:draw-bottom-layer "B3" *rb4-b3-dia* *rb4-b3-qty* 2
                      xmin xmax ymin *rb4-cover* stW))

                  ; SKR both sides
                  (if *rb4-skr-on*
                    (progn
                      (setq skrD (rb4:dia *rb4-skr-dia*))
                      (rb4:make-layer "SKR")
                      (setq lx (+ xmin *rb4-cover* stW (/ skrD 2.0)))
                      (setq rx (- xmax *rb4-cover* stW (/ skrD 2.0)))
                      (setq y1 (+ ymin *rb4-cover* stW (/ skrD 2.0)))
                      (setq y2 (- ymax *rb4-cover* stW (/ skrD 2.0)))
                      (rb4:add-intermediate lx y1 y2 *rb4-skr-qty* skrD "SKR")
                      (rb4:add-intermediate rx y1 y2 *rb4-skr-qty* skrD "SKR")
                    )
                  )

                  (prompt
                    "\nRebar section created with T1/T2/T3, B1/B2/B3 and SKR as selected."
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

(defun c:RBGUI () (rb4:run))
(defun c:REBARSEC () (rb4:run))

(prompt "\nREBAR_SECTION_GUI_V4 loaded. Type RBGUI or REBARSEC.")
(princ)
