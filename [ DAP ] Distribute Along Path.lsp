```lisp
;; ================================================================
;; JK_DAP_GUI_Visual_Direction_v3_FIXED.lsp
;;
;; Commands:
;;   JKDISTRIBUTE
;;   DAP
;;
;; Features:
;;   - Distribute selected objects along a curve
;;   - By spacing or number of object sets
;;   - Live in-dialog direction diagram of the selected path (XY view)
;;   - v3 fix: replaced unsupported LAST call in direction preview
;;   - Direction diagram updates with selected mode, angle, and offsets
;;   - Tangent alignment
;;   - Perpendicular left or right
;;   - Tangent with custom angle offset
;;   - Fixed drawing angle
;;   - Keep original orientation
;;   - Start and end offsets
;;   - Preview confirmation:
;;       Yes  = keep result
;;       No   = remove result
;;       Redo = remove result and restart command
;;   - One-step AutoCAD undo for an accepted distribution
;; ================================================================

(vl-load-com)

(defun JK:VectorAngle (vec)
  (atan (cadr vec) (car vec))
)

(defun JK:GetCurveLength (ent / endParam result)
  (setq endParam
    (vl-catch-all-apply
      'vlax-curve-getEndParam
      (list ent)
    )
  )

  (if
    (vl-catch-all-error-p endParam)
    nil
    (progn
      (setq result
        (vl-catch-all-apply
          'vlax-curve-getDistAtParam
          (list ent endParam)
        )
      )

      (if
        (vl-catch-all-error-p result)
        nil
        result
      )
    )
  )
)

(defun JK:IsValidCurve (ent / result)
  (setq result
    (vl-catch-all-apply
      'vlax-curve-getEndParam
      (list ent)
    )
  )

  (not
    (vl-catch-all-error-p result)
  )
)

(defun JK:CopySelection (ss / index ent obj copied copyList)
  (setq index    0
        copyList nil
  )

  (repeat (sslength ss)

    (setq ent
      (ssname ss index)
    )

    (setq obj
      (vlax-ename->vla-object ent)
    )

    (setq copied
      (vl-catch-all-apply
        'vla-Copy
        (list obj)
      )
    )

    (if
      (not
        (vl-catch-all-error-p copied)
      )
      (setq copyList
        (cons copied copyList)
      )
    )

    (setq index
      (1+ index)
    )
  )

  (reverse copyList)
)

(defun JK:DeleteObjects (objectList / obj)
  (foreach obj objectList
    (if obj
      (vl-catch-all-apply
        'vla-Delete
        (list obj)
      )
    )
  )
)

(defun JK:TransformCopies
  (
    copyList
    sourceBase
    targetPoint
    rotationAngle
    rotateObjects
    /
    obj
    baseVariant
    originVariant
    displacementVariant
    displacement
  )

  (setq baseVariant
    (vlax-3d-point sourceBase)
  )

  (setq originVariant
    (vlax-3d-point '(0.0 0.0 0.0))
  )

  (setq displacement
    (mapcar
      '-
      targetPoint
      sourceBase
    )
  )

  (setq displacementVariant
    (vlax-3d-point displacement)
  )

  (foreach obj copyList

    (if rotateObjects
      (vl-catch-all-apply
        'vla-Rotate
        (list
          obj
          baseVariant
          rotationAngle
        )
      )
    )

    (vl-catch-all-apply
      'vla-Move
      (list
        obj
        originVariant
        displacementVariant
      )
    )
  )
)

(defun JK:GetRotationAngle
  (
    alignmentMode
    tangentAngle
    sourceReferenceAngle
    customAngle
  )

  (cond

    ((= alignmentMode "Tangent")
      (- tangentAngle sourceReferenceAngle)
    )

    ((= alignmentMode "PerpendicularLeft")
      (-
        (+ tangentAngle (/ pi 2.0))
        sourceReferenceAngle
      )
    )

    ((= alignmentMode "PerpendicularRight")
      (-
        (- tangentAngle (/ pi 2.0))
        sourceReferenceAngle
      )
    )

    ((= alignmentMode "CustomOffset")
      (-
        (+ tangentAngle customAngle)
        sourceReferenceAngle
      )
    )

    ((= alignmentMode "FixedAngle")
      (- customAngle sourceReferenceAngle)
    )

    (T
      0.0
    )
  )
)

(defun JK:AddUniqueDistance
  (
    distanceValue
    distanceList
    tolerance
    /
    duplicateFound
    existingDistance
  )

  (setq duplicateFound nil)

  (foreach existingDistance distanceList
    (if
      (<=
        (abs
          (- distanceValue existingDistance)
        )
        tolerance
      )
      (setq duplicateFound T)
    )
  )

  (if duplicateFound
    distanceList
    (cons distanceValue distanceList)
  )
)

(defun JK:BuildSpacingDistances
  (
    startDistance
    endDistance
    spacing
    includeStart
    includeEnd
    /
    distanceList
    currentDistance
    tolerance
  )

  (setq distanceList nil
        tolerance    1e-8
  )

  (if includeStart
    (setq currentDistance startDistance)
    (setq currentDistance
      (+ startDistance spacing)
    )
  )

  (while
    (< currentDistance (- endDistance tolerance))

    (setq distanceList
      (JK:AddUniqueDistance
        currentDistance
        distanceList
        tolerance
      )
    )

    (setq currentDistance
      (+ currentDistance spacing)
    )
  )

  (if includeEnd
    (setq distanceList
      (JK:AddUniqueDistance
        endDistance
        distanceList
        tolerance
      )
    )
  )

  (vl-sort distanceList '<)
)

(defun JK:BuildNumberDistances
  (
    startDistance
    endDistance
    objectCount
    includeStart
    includeEnd
    /
    distanceList
    usableLength
    calculatedSpacing
    index
  )

  (setq distanceList nil)

  (setq usableLength
    (- endDistance startDistance)
  )

  (cond

    ((= objectCount 1)

      (cond

        (includeStart
          (setq distanceList
            (list startDistance)
          )
        )

        (includeEnd
          (setq distanceList
            (list endDistance)
          )
        )

        (T
          (setq distanceList
            (list
              (+ startDistance (/ usableLength 2.0))
            )
          )
        )
      )
    )

    ((and includeStart includeEnd)

      (setq calculatedSpacing
        (/ usableLength (float (1- objectCount)))
      )

      (setq index 0)

      (repeat objectCount

        (setq distanceList
          (cons
            (+ startDistance (* index calculatedSpacing))
            distanceList
          )
        )

        (setq index
          (1+ index)
        )
      )
    )

    ((and includeStart (not includeEnd))

      (setq calculatedSpacing
        (/ usableLength (float objectCount))
      )

      (setq index 0)

      (repeat objectCount

        (setq distanceList
          (cons
            (+ startDistance (* index calculatedSpacing))
            distanceList
          )
        )

        (setq index
          (1+ index)
        )
      )
    )

    ((and (not includeStart) includeEnd)

      (setq calculatedSpacing
        (/ usableLength (float objectCount))
      )

      (setq index 1)

      (repeat objectCount

        (setq distanceList
          (cons
            (+ startDistance (* index calculatedSpacing))
            distanceList
          )
        )

        (setq index
          (1+ index)
        )
      )
    )

    (T

      (setq calculatedSpacing
        (/ usableLength (float (1+ objectCount)))
      )

      (setq index 1)

      (repeat objectCount

        (setq distanceList
          (cons
            (+ startDistance (* index calculatedSpacing))
            distanceList
          )
        )

        (setq index
          (1+ index)
        )
      )
    )
  )

  (vl-sort distanceList '<)
)

 ;; ==============================================================
;; DAP GUI: generated DCL, persistent user settings (not drawing).
;; ==============================================================
(defun JKDAP:ConfigPath (/ root)
  (setq root (getenv "APPDATA"))
  (if (or (null root) (= root "")) (setq root (getvar "TEMPPREFIX")))
  (strcat root "\\JK_DAP_Settings.cfg")
)

(defun JKDAP:Defaults ()
  (list "0" "0" "Spacing" "150" "10" "1" "0" "Tangent" "0")
)

(defun JKDAP:LoadConfig (/ f line vals)
  (setq vals nil)
  (if (setq f (open (JKDAP:ConfigPath) "r"))
    (progn
      (while (setq line (read-line f)) (setq vals (cons line vals)))
      (close f)
      (setq vals (reverse vals))
    )
  )
  (if (and (= (length vals) 9)
           (member (nth 2 vals) '("Spacing" "Number"))
           (member (nth 7 vals) '("Tangent" "PerpendicularLeft" "PerpendicularRight" "CustomOffset" "FixedAngle" "KeepOriginal")))
    vals
    (JKDAP:Defaults)
  )
)

(defun JKDAP:SaveConfig (vals / f x)
  (if (setq f (open (JKDAP:ConfigPath) "w"))
    (progn (foreach x vals (write-line x f)) (close f) T)
    (progn (prompt "\nDAP: Could not save settings file.") nil)
  )
)

(defun JKDAP:WriteDCL (/ name f lines x)
  ;; Created at runtime: one LSP file is all the user needs.
  (setq name (vl-filename-mktemp "JK_DAP_" nil ".dcl"))
  (setq lines (list
    "jkdap : dialog { label = \"DAP | Distribute Along Path\";"
    "  : column {"
    "    : boxed_column { label = \"Selected path\";"
    "      : text { key = \"pathlen\"; width = 60; }"
    "    }"
    "    : boxed_column { label = \"1. Distribution\";"
    "      : row {"
    "        : radio_column {"
    "          : radio_button { key = \"byspace\"; label = \"By spacing\"; }"
    "          : radio_button { key = \"bycount\"; label = \"By quantity\"; }"
    "        }"
    "        : column {"
    "          : edit_box { key = \"spacing\"; label = \"Spacing\"; edit_width = 14; }"
    "          : edit_box { key = \"count\"; label = \"Number of sets\"; edit_width = 14; }"
    "        }"
    "      }"
    "      : row {"
    "        : toggle { key = \"incstart\"; label = \"Place at start\"; }"
    "        : toggle { key = \"incend\"; label = \"Place at end\"; }"
    "      }"
    "    }"
    "    : boxed_column { label = \"2. Path offsets\";"
    "      : row {"
    "        : edit_box { key = \"start\"; label = \"Start offset\"; edit_width = 12; }"
    "        : edit_box { key = \"end\"; label = \"End offset\"; edit_width = 12; }"
    "      }"
    "    }"
    "    : boxed_column { label = \"3. Object direction - live visual preview\";"
    "      : popup_list { key = \"align\"; label = \"Direction\"; width = 42; }"
    "      : edit_box { key = \"angle\"; label = \"Angle (degrees)\"; edit_width = 12; }"
    "      : text { key = \"dirinfo\"; width = 60; }"
    "      : image { key = \"dirpreview\"; width = 60; height = 12; fixed_height = true; color = 0; }"
    "      : text { label = \"CYAN: path / travel     YELLOW: sample objects     RED: object forward\"; }"
    "      : text { key = \"preview_count\"; width = 60; }"
    "      : text { label = \"Top / XY view; direction markers are schematic, not scaled blocks.\"; }"
    "    }"
    "    : text { label = \"Settings are saved and restored next time.\"; }"
    "    : row { alignment = centered;"
    "      : button { key = \"reset\"; label = \"Reset defaults\"; width = 17; }"
    "      : button { key = \"accept\"; label = \"Preview / Apply\"; is_default = true; width = 19; }"
    "      : button { key = \"cancel\"; label = \"Cancel\"; is_cancel = true; width = 12; }"
    "    }"
    "    : text { key = \"error\"; width = 60; }"
    "  }"
    "}"
  ))
  (if (setq f (open name "w"))
    (progn (foreach x lines (write-line x f)) (close f) name)
    nil
  )
)

(setq JKDAP:AlignModes
  '("Tangent" "PerpendicularLeft" "PerpendicularRight" "CustomOffset" "FixedAngle" "KeepOriginal"))

(defun JKDAP:SetUI (vals / idx)
  (set_tile "start" (nth 0 vals))
  (set_tile "end" (nth 1 vals))
  (set_tile "byspace" (if (= (nth 2 vals) "Spacing") "1" "0"))
  (set_tile "bycount" (if (= (nth 2 vals) "Number") "1" "0"))
  (set_tile "spacing" (nth 3 vals))
  (set_tile "count" (nth 4 vals))
  (set_tile "incstart" (nth 5 vals))
  (set_tile "incend" (nth 6 vals))
  (setq idx (vl-position (nth 7 vals) JKDAP:AlignModes))
  (set_tile "align" (itoa (if idx idx 0)))
  (set_tile "angle" (nth 8 vals))
  (JKDAP:UpdateUI)
)

(defun JKDAP:UpdateUI (/ byspace ai)
  (setq byspace (= (get_tile "byspace") "1"))
  (mode_tile "spacing" (if byspace 0 1))
  (mode_tile "count" (if byspace 1 0))
  (setq ai (atoi (get_tile "align")))
  (mode_tile "angle" (if (member ai '(3 4)) 0 1))
  (JKDAP:RefreshPreview)
)

(defun JKDAP:CollectUI ()
  (list (get_tile "start") (get_tile "end")
        (if (= (get_tile "byspace") "1") "Spacing" "Number")
        (get_tile "spacing") (get_tile "count")
        (get_tile "incstart") (get_tile "incend")
        (nth (atoi (get_tile "align")) JKDAP:AlignModes)
        (get_tile "angle"))
)

(defun JKDAP:ParseReal (str / v)
  (setq v (distof str 2))
  (if (numberp v) v nil)
)

 ;; ================================================================
;; Direction preview: draw the actual selected path in the DCL tile.
;; Markers are schematic. Never changes drawing objects from the dialog.
;; ================================================================
(defun JKDAP:SafePoint (curve dist len / result)
  (setq result (vl-catch-all-apply 'vlax-curve-getPointAtDist (list curve dist)))
  (if (or (vl-catch-all-error-p result) (null result))
    (if (<= (abs (- dist len)) 1e-7)
      (setq result (vl-catch-all-apply 'vlax-curve-getEndPoint (list curve)))
      (setq result nil)
    )
  )
  (if (or (null result) (vl-catch-all-error-p result)) nil result)
)

(defun JKDAP:PreparePreview (curve len / i pt minx miny maxx maxy pts)
  (setq JKDAP:PreviewCurve curve
        JKDAP:PathLen len
        pts nil
        i 0)
  (repeat 65
    (setq pt (JKDAP:SafePoint curve (* len (/ (float i) 64.0)) len))
    (if (and pt (numberp (car pt)) (numberp (cadr pt)))
      (progn
        (setq pts (cons (list (car pt) (cadr pt)) pts))
        (setq minx (if minx (min minx (car pt)) (car pt)))
        (setq miny (if miny (min miny (cadr pt)) (cadr pt)))
        (setq maxx (if maxx (max maxx (car pt)) (car pt)))
        (setq maxy (if maxy (max maxy (cadr pt)) (cadr pt)))
      )
    )
    (setq i (1+ i))
  )
  (setq JKDAP:PreviewSamplePoints (reverse pts)
        JKDAP:PreviewBounds
          (if (and minx miny maxx maxy) (list minx miny maxx maxy) nil))
)

(defun JKDAP:SampleIndices (n maxItems / k i idx result)
  (setq result nil
        k (min n maxItems)
        i 0)
  (if (= k 1)
    (list 0)
    (progn
      (repeat k
        (setq idx (fix (+ 0.5 (/ (* (float i) (float (1- n)))
                               (float (1- k))))))
        (setq result (cons idx result))
        (setq i (1+ i))
      )
      (reverse result)
    )
  )
)

(defun JKDAP:PreviewDistances (vals len / a b finish mode step n ix indices
                                   ans d start last endWanted calcCount k)
  ;; Return (number-of-actual-positions positions-to-render).
  (setq a (JKDAP:ParseReal (nth 0 vals))
        b (JKDAP:ParseReal (nth 1 vals))
        finish (- len b)
        mode (nth 2 vals)
        endWanted (= (nth 6 vals) "1")
        ans nil
        calcCount 0)
  (if (= mode "Spacing")
    (progn
      (setq step (JKDAP:ParseReal (nth 3 vals))
            start (if (= (nth 5 vals) "1") a (+ a step)))
      (setq n (if (< start (- finish 1e-8))
                (1+ (fix (/ (- finish 1e-8 start) step)))
                0))
      (setq calcCount (+ n (if endWanted 1 0)))
      (if (> n 0)
        (progn
          (setq indices (JKDAP:SampleIndices n (if endWanted 6 7)))
          (foreach ix indices
            (setq ans (cons (+ start (* step ix)) ans))
          )
        )
      )
      (if endWanted (setq ans (cons finish ans)))
      (setq ans (vl-sort ans '<))
    )
    (progn
      (setq n (atoi (nth 4 vals))
            calcCount n)
      (if (= n 1)
        (setq ans (list
          (cond ((= (nth 5 vals) "1") a)
                (endWanted finish)
                (T (+ a (* 0.5 (- finish a)))))))
        (progn
          (cond
            ((and (= (nth 5 vals) "1") endWanted)
              (setq step (/ (- finish a) (float (1- n)))
                    start a))
            ((= (nth 5 vals) "1")
              (setq step (/ (- finish a) (float n))
                    start a))
            (endWanted
              (setq step (/ (- finish a) (float n))
                    start (+ a step)))
            (T (setq step (/ (- finish a) (float (1+ n)))
                     start (+ a step)))
          )
          (foreach ix (JKDAP:SampleIndices n 7)
            (setq ans (cons (+ start (* step ix)) ans))
          )
          (setq ans (vl-sort ans '<))
        )
      )
    )
  )
  (list calcCount ans)
)

(defun JKDAP:ToPixel (pt / x y)
  (setq x (+ JKDAP:CenterScreenX (* JKDAP:PixelScale (- (car pt) JKDAP:CenterModelX)))
        y (- JKDAP:CenterScreenY (* JKDAP:PixelScale (- (cadr pt) JKDAP:CenterModelY))))
  (list (fix (+ x 0.5)) (fix (+ y 0.5)))
)

(defun JKDAP:Vector (p q col)
  (vector_image (car p) (cadr p) (car q) (cadr q) col)
)

(defun JKDAP:OffsetPoint (p ux uy longitudinal lateral / x y)
  ;; ux,uy are image axes: positive image y goes down.
  (setq x (+ (car p) (* longitudinal ux) (* lateral (- uy)))
        y (+ (cadr p) (* longitudinal uy) (* lateral ux)))
  (list (fix (+ x 0.5)) (fix (+ y 0.5)))
)

(defun JKDAP:DrawArrow (base tip color / a ux uy head wing)
  (JKDAP:Vector base tip color)
  (setq a (atan (- (cadr tip) (cadr base))
                (- (car tip) (car base)))
        ux (cos a)
        uy (sin a)
        head 6.0
        wing 3.0)
  (JKDAP:Vector tip (JKDAP:OffsetPoint tip ux uy (- head) wing) color)
  (JKDAP:Vector tip (JKDAP:OffsetPoint tip ux uy (- head) (- wing)) color)
)

(defun JKDAP:DrawObjectMarker (center angle width height / ux uy halfW halfL
                               p1 p2 p3 p4 arrowStart arrowEnd)
  ;; A rotated thin rectangle (yellow) plus its forward axis (red).
  (setq ux (cos angle)
        uy (- (sin angle))
        halfL (min 15.0 (* 0.036 width))
        halfW (min 7.0 (* 0.032 height)))
  (setq p1 (JKDAP:OffsetPoint center ux uy (- halfL) (- halfW))
        p2 (JKDAP:OffsetPoint center ux uy halfL (- halfW))
        p3 (JKDAP:OffsetPoint center ux uy halfL halfW)
        p4 (JKDAP:OffsetPoint center ux uy (- halfL) halfW))
  (JKDAP:Vector p1 p2 2)
  (JKDAP:Vector p2 p3 2)
  (JKDAP:Vector p3 p4 2)
  (JKDAP:Vector p4 p1 2)
  (setq arrowStart (JKDAP:OffsetPoint center ux uy (- (* halfL 0.60)) 0.0)
        arrowEnd   (JKDAP:OffsetPoint center ux uy (+ halfL 8.0) 0.0))
  (JKDAP:DrawArrow arrowStart arrowEnd 1)
)

(defun JKDAP:CurveAngleAt (d / param deriv)
  (setq param (vl-catch-all-apply
    'vlax-curve-getParamAtDist (list JKDAP:PreviewCurve d)))
  (if (or (null param) (vl-catch-all-error-p param))
    0.0
    (progn
      (setq deriv (vl-catch-all-apply
        'vlax-curve-getFirstDeriv (list JKDAP:PreviewCurve param)))
      (if (or (null deriv) (vl-catch-all-error-p deriv))
        0.0
        (JK:VectorAngle deriv)
      )
    )
  )
)

(defun JKDAP:OrientationAt (alignment tangentDeg customAngle sourceAngle)
  (cond
    ((= alignment "Tangent") tangentDeg)
    ((= alignment "PerpendicularLeft") (+ tangentDeg (/ pi 2.0)))
    ((= alignment "PerpendicularRight") (- tangentDeg (/ pi 2.0)))
    ((= alignment "CustomOffset") (+ tangentDeg customAngle))
    ((= alignment "FixedAngle") customAngle)
    (T sourceAngle)
  )
)

(defun JKDAP:DescribeDirection (mode angleStr)
  (cond
    ((= mode "Tangent") "Forward = tangent to path at each placement point.")
    ((= mode "PerpendicularLeft") "Forward = tangent + 90 degrees (counterclockwise).")
    ((= mode "PerpendicularRight") "Forward = tangent - 90 degrees (clockwise).")
    ((= mode "CustomOffset") (strcat "Forward = tangent + " angleStr " degrees (CCW positive)."))
    ((= mode "FixedAngle") (strcat "Forward = " angleStr " degrees from drawing +X axis."))
    (T "Original rotation: objects are moved without rotation.")
  )
)

(defun JKDAP:RefreshPreview (/ vals err w h bb dx dy col prev p first endPix d
                                data positions allCount countLen pt center heading
                                sourceAngle lastPix currentPix angleValue mode)
  (setq vals (JKDAP:CollectUI)
        mode (nth 7 vals)
        angleValue (JKDAP:ParseReal (nth 8 vals))
        err (JKDAP:Validate vals JKDAP:PathLen))
  ;; No set_tile between start_image and end_image (DCL rule).
  (setq w (dimx_tile "dirpreview")
        h (dimy_tile "dirpreview"))
  (if (and (> w 20) (> h 20))
    (progn
      (start_image "dirpreview")
      (fill_image 0 0 w h 0)
      (setq bb JKDAP:PreviewBounds
            JKDAP:CenterScreenX (/ (float w) 2.0)
            JKDAP:CenterScreenY (/ (float h) 2.0))
      (if bb
        (progn
          (setq dx (- (nth 2 bb) (nth 0 bb))
                dy (- (nth 3 bb) (nth 1 bb)))
          (if (or (> dx 1e-10) (> dy 1e-10))
            (progn
              (setq JKDAP:CenterModelX (* 0.5 (+ (nth 0 bb) (nth 2 bb)))
                    JKDAP:CenterModelY (* 0.5 (+ (nth 1 bb) (nth 3 bb)))
                    JKDAP:PixelScale
                      (min (/ (* 0.78 w) (max dx 1e-10))
                           (/ (* 0.62 h) (max dy 1e-10))))
              ;; Path as a scaled XY projection with preserved aspect ratio.
              (setq lastPix nil)
              (foreach pt JKDAP:PreviewSamplePoints
                (setq currentPix (JKDAP:ToPixel pt))
                (if lastPix (JKDAP:Vector lastPix currentPix 4))
                (setq lastPix currentPix)
              )
              ;; Short arrow at the end denotes positive path parameter direction.
              (if (>= (length JKDAP:PreviewSamplePoints) 2)
                (progn
                  ;; AutoLISP does not define Common Lisp's LAST function.
                  ;; Use NTH for the last two sampled points instead.
                  (setq p (JKDAP:ToPixel
                    (nth (- (length JKDAP:PreviewSamplePoints) 2)
                         JKDAP:PreviewSamplePoints))
                        endPix (JKDAP:ToPixel
                    (nth (1- (length JKDAP:PreviewSamplePoints))
                         JKDAP:PreviewSamplePoints)))
                  (JKDAP:DrawArrow p endPix 4)
                )
              )
              (if (null err)
                (progn
                  (setq data (JKDAP:PreviewDistances vals JKDAP:PathLen)
                        allCount (car data)
                        positions (cadr data))
                  (foreach d positions
                    (setq pt (JKDAP:SafePoint JKDAP:PreviewCurve d JKDAP:PathLen))
                    (if pt
                      (progn
                        (setq center (JKDAP:ToPixel pt)
                              heading (JKDAP:OrientationAt
                                mode (JKDAP:CurveAngleAt d)
                                (* pi (/ (if angleValue angleValue 0.0) 180.0))
                                JKDAP:SourceReferenceAngle))
                        (JKDAP:DrawObjectMarker center heading w h)
                      )
                    )
                  )
                )
              )
              (setq JKDAP:PreviewUsable T)
            )
            (setq JKDAP:PreviewUsable nil)
          )
        )
        (setq JKDAP:PreviewUsable nil)
      )
      (if (null JKDAP:PreviewUsable)
        (progn
          (JKDAP:DrawArrow (list (fix (* w 0.1)) (fix (* h 0.5)))
                            (list (fix (* w 0.9)) (fix (* h 0.5))) 4)
          (if (null err)
            (progn
              (setq data (JKDAP:PreviewDistances vals JKDAP:PathLen)
                    allCount (car data)
                    positions (cadr data))
              (foreach d positions
                (setq center (list (fix (* w (+ 0.1 (* 0.8 (/ d JKDAP:PathLen)))))
                                   (fix (* h 0.5)))
                      heading (JKDAP:OrientationAt mode 0.0
                                (* pi (/ (if angleValue angleValue 0.0) 180.0))
                                JKDAP:SourceReferenceAngle))
                (JKDAP:DrawObjectMarker center heading w h)
              )
            )
          )
        )
      )
      (end_image)
    )
  )
  (set_tile "dirinfo" (JKDAP:DescribeDirection mode (nth 8 vals)))
  (cond
    (err (set_tile "preview_count" (strcat "Adjust settings to preview: " err)))
    ((null JKDAP:PreviewUsable)
      (set_tile "preview_count" "3D / vertical path: schematic, not a true XY projection."))
    (T (set_tile "preview_count"
      (strcat "Showing up to 7 of " (itoa allCount)
              " placements. CAD preview follows Apply.")))
  )
)

(defun JKDAP:Validate (vals pathLength / a b spacing count mode angle)
  (setq a (JKDAP:ParseReal (nth 0 vals))
        b (JKDAP:ParseReal (nth 1 vals))
        spacing (JKDAP:ParseReal (nth 3 vals))
        count (JKDAP:ParseReal (nth 4 vals))
        mode (nth 2 vals)
        angle (JKDAP:ParseReal (nth 8 vals)))
  (cond
    ((or (null a) (null b) (< a 0.0) (< b 0.0)) "Offsets must be non-negative numbers.")
    ((>= (+ a b) pathLength) "Start + end offsets must be less than path length.")
    ((and (= mode "Spacing") (or (null spacing) (<= spacing 0.0))) "Spacing must be greater than zero.")
    ((and (= mode "Spacing") spacing (> (/ (- pathLength a b) spacing) 100000.0)) "Spacing makes over 100000 sets; use a larger spacing.")
    ((and (= mode "Number") (or (null count) (< count 1.0) (/= count (fix count)) (> count 100000.0))) "Count must be a whole number from 1 to 100000.")
    ((and (member (nth 7 vals) '("CustomOffset" "FixedAngle")) (null angle)) "Enter a valid angle in degrees.")
    (T nil)
  )
)

(defun JKDAP:Accept (pathLength / vals err)
  (setq vals (JKDAP:CollectUI)
        err (JKDAP:Validate vals pathLength))
  (if err
    (set_tile "error" err)
    (progn
      (setq JKDAP:DialogResult vals)
      (done_dialog 1)
    )
  )
)

(defun JKDAP:ShowDialog (pathEntity pathLength sourceReferenceAngle / dclfile dclid status saved x)
  (JKDAP:PreparePreview pathEntity pathLength)
  (setq JKDAP:SourceReferenceAngle sourceReferenceAngle
        dclfile (JKDAP:WriteDCL)
        JKDAP:DialogResult nil)
  (if (null dclfile)
    (progn (prompt "\nDAP: Unable to create GUI file.") nil)
    (progn
      (setq dclid (load_dialog dclfile))
      (if (and (> dclid 0) (new_dialog "jkdap" dclid))
        (progn
          (start_list "align")
          (foreach x '("Follow path tangent" "Perpendicular - left" "Perpendicular - right" "Tangent + custom angle" "Fixed drawing angle" "Keep original rotation") (add_list x))
          (end_list)
          (set_tile "pathlen" (strcat "Path length: " (rtos pathLength 2 3) " drawing units"))
          (JKDAP:SetUI (JKDAP:LoadConfig))
          (action_tile "byspace" "(JKDAP:UpdateUI)")
          (action_tile "bycount" "(JKDAP:UpdateUI)")
          (action_tile "align" "(JKDAP:UpdateUI)")
          (foreach x '("start" "end" "spacing" "count" "incstart" "incend" "angle")
            (action_tile x "(JKDAP:RefreshPreview)")
          )
          (action_tile "reset" "(JKDAP:SetUI (JKDAP:Defaults)) (set_tile \"error\" \"\")")
          (action_tile "accept" "(JKDAP:Accept JKDAP:PathLen)")
          (action_tile "cancel" "(done_dialog 0)")
          (setq JKDAP:PathLen pathLength)
          (setq status (start_dialog))
        )
        (prompt "\nDAP: Failed to display settings dialog.")
      )
      (if (> dclid 0) (unload_dialog dclid))
      (vl-file-delete dclfile)
      (if (and (= status 1) JKDAP:DialogResult)
        (progn (JKDAP:SaveConfig JKDAP:DialogResult) JKDAP:DialogResult)
        nil
      )
    )
  )
)

(defun c:JKDISTRIBUTE
  (
    /
    *error*
    activeDocument
    oldCmdEcho
    undoStarted
    sourceSS
    sourceBase
    sourceDirectionPoint
    sourceReferenceAngle
    pathSelection
    pathEntity
    pathLength
    startOffset
    endOffset
    startDistance
    endDistance
    usableLength
    distributionMode
    spacing
    objectCount
    includeStart
    includeEnd
    answer
    distanceList
    alignmentMode
    customAngle
    rotateObjects
    currentDistance
    targetPoint
    curveParameter
    derivative
    tangentAngle
    rotationAngle
    copies
    createdObjects
    obj
    confirmation
    redoCommand
    guiValues
  )

  (setq activeDocument
    (vla-get-ActiveDocument
      (vlax-get-acad-object)
    )
  )

  (setq oldCmdEcho
    (getvar "CMDECHO")
  )

  (setq undoStarted   nil
        createdObjects nil
        redoCommand     nil
  )

  (defun *error* (msg)

    (if createdObjects
      (JK:DeleteObjects createdObjects)
    )

    (if undoStarted
      (progn
        (vl-catch-all-apply
          'vla-EndUndoMark
          (list activeDocument)
        )
        (setq undoStarted nil)
      )
    )

    (setvar "CMDECHO" oldCmdEcho)

    (if
      (and
        msg
        (not
          (member
            msg
            '(
              "Function cancelled"
              "quit / exit abort"
              "console break"
            )
          )
        )
      )
      (prompt
        (strcat "\nError: " msg)
      )
    )

    (princ)
  )

  (setvar "CMDECHO" 0)

  (vl-catch-all-apply
    'vla-StartUndoMark
    (list activeDocument)
  )

  (setq undoStarted T)

  (prompt "\n============================================")
  (prompt "\n JK DISTRIBUTE OBJECTS ALONG PATH")
  (prompt "\n============================================")

  (prompt
    "\nSelect the object or objects to distribute: "
  )

  (setq sourceSS
    (ssget)
  )

  (if
    (null sourceSS)
    (progn
      (*error* "Function cancelled")
      (exit)
    )
  )

  (setq sourceBase
    (getpoint
      "\nSpecify source base point: "
    )
  )

  (if
    (null sourceBase)
    (progn
      (*error* "Function cancelled")
      (exit)
    )
  )

  (setq sourceDirectionPoint
    (getpoint
      sourceBase
      "\nSpecify source forward direction <drawing 0 degrees>: "
    )
  )

  (if sourceDirectionPoint
    (setq sourceReferenceAngle
      (angle sourceBase sourceDirectionPoint)
    )
    (setq sourceReferenceAngle 0.0)
  )

  (setq pathSelection
    (entsel
      "\nSelect line, polyline, arc, circle, ellipse, or spline: "
    )
  )

  (if
    (null pathSelection)
    (progn
      (*error* "Function cancelled")
      (exit)
    )
  )

  (setq pathEntity
    (car pathSelection)
  )

  (if
    (not
      (JK:IsValidCurve pathEntity)
    )
    (progn
      (prompt
        "\nThe selected object is not a supported curve."
      )
      (*error* "Function cancelled")
      (exit)
    )
  )

  (setq pathLength
    (JK:GetCurveLength pathEntity)
  )

  (if
    (or
      (null pathLength)
      (<= pathLength 0.0)
    )
    (progn
      (prompt
        "\nUnable to calculate the selected path length."
      )
      (*error* "Function cancelled")
      (exit)
    )
  )

  (prompt
    (strcat
      "\nPath length = "
      (rtos pathLength 2 3)
    )
  )

  ;; GUI settings are persistent across drawings and AutoCAD sessions.
  (setq guiValues (JKDAP:ShowDialog pathEntity pathLength sourceReferenceAngle))
  (if (null guiValues)
    (progn (*error* "Function cancelled") (exit))
  )
  (setq startOffset (atof (nth 0 guiValues))
        endOffset (atof (nth 1 guiValues))
        distributionMode (nth 2 guiValues)
        spacing (atof (nth 3 guiValues))
        objectCount (atoi (nth 4 guiValues))
        includeStart (= (nth 5 guiValues) "1")
        includeEnd (= (nth 6 guiValues) "1")
        alignmentMode (nth 7 guiValues)
        customAngle (* pi (/ (atof (nth 8 guiValues)) 180.0))
  )
  (setq startDistance startOffset
        endDistance (- pathLength endOffset)
        usableLength (- endDistance startDistance))
  (setq distanceList
    (if (= distributionMode "Spacing")
      (JK:BuildSpacingDistances startDistance endDistance spacing includeStart includeEnd)
      (JK:BuildNumberDistances startDistance endDistance objectCount includeStart includeEnd)
    )
  )
  (if (null distanceList)
    (progn (prompt "\nNo placement points generated. Adjust settings.")
           (*error* "Function cancelled") (exit))
  )

  (setq rotateObjects
    (/= alignmentMode "KeepOriginal")
  )

  (foreach currentDistance distanceList

    (setq targetPoint
      (if (<= (abs (- currentDistance pathLength)) 1e-7)
        (vlax-curve-getEndPoint pathEntity)
        (vl-catch-all-apply 'vlax-curve-getPointAtDist (list pathEntity currentDistance))
      )
    )

    (if
      (not
        (vl-catch-all-error-p targetPoint)
      )
      (progn

        (setq curveParameter
          (vl-catch-all-apply
            'vlax-curve-getParamAtDist
            (list pathEntity currentDistance)
          )
        )

        (if
          (not
            (vl-catch-all-error-p curveParameter)
          )
          (setq derivative
            (vl-catch-all-apply
              'vlax-curve-getFirstDeriv
              (list pathEntity curveParameter)
            )
          )
          (setq derivative nil)
        )

        (if
          (and
            derivative
            (not
              (vl-catch-all-error-p derivative)
            )
          )
          (setq tangentAngle
            (JK:VectorAngle derivative)
          )
          (setq tangentAngle 0.0)
        )

        (setq rotationAngle
          (JK:GetRotationAngle
            alignmentMode
            tangentAngle
            sourceReferenceAngle
            customAngle
          )
        )

        (setq copies
          (JK:CopySelection sourceSS)
        )

        (foreach obj copies
          (setq createdObjects
            (cons obj createdObjects)
          )
        )

        (JK:TransformCopies
          copies
          sourceBase
          targetPoint
          rotationAngle
          rotateObjects
        )
      )
    )
  )

  (vla-Regen
    activeDocument
    acAllViewports
  )

  (prompt
    (strcat
      "\nPreview created: "
      (itoa (length distanceList))
      " object set(s)."
    )
  )

  (initget "Yes No Redo")

  (setq confirmation
    (getkword
      "\nKeep this distribution? [Yes/No/Redo] <Yes>: "
    )
  )

  (if
    (null confirmation)
    (setq confirmation "Yes")
  )

  (cond

    ((= confirmation "Yes")
      (setq createdObjects nil)
      (prompt
        "\nDistribution accepted and kept in the drawing."
      )
    )

    ((= confirmation "No")
      (JK:DeleteObjects createdObjects)
      (setq createdObjects nil)

      (vla-Regen
        activeDocument
        acAllViewports
      )

      (prompt
        "\nDistribution rejected. Preview objects were removed."
      )
    )

    ((= confirmation "Redo")
      (JK:DeleteObjects createdObjects)

      (setq createdObjects nil
            redoCommand     T
      )

      (vla-Regen
        activeDocument
        acAllViewports
      )

      (prompt
        "\nPreview removed. Restarting the command."
      )
    )
  )

  (if undoStarted
    (progn
      (vl-catch-all-apply
        'vla-EndUndoMark
        (list activeDocument)
      )
      (setq undoStarted nil)
    )
  )

  (setvar "CMDECHO" oldCmdEcho)

  (if redoCommand
    (c:JKDISTRIBUTE)
  )

  (princ)
)

(defun c:DAP ()
  (c:JKDISTRIBUTE)
)

(prompt
  "\nJK DAP GUI loaded. Type DAP or JKDISTRIBUTE to start."
)

(princ)
```
