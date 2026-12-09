;;; ================================================================
;;; Polyline Segment Dimensions
;;; Command: PLDIM
;;;
;;; Select one 2D polyline, click the side where dimensions should go,
;;; and enter the dimension offset. The routine creates one aligned
;;; dimension for every straight polyline segment.
;;;
;;; Notes:
;;; - Uses the current dimension style, text style, units, and layer.
;;; - Works with open or closed LWPOLYLINE / 2D POLYLINE objects.
;;; - Arc polyline segments are dimensioned by their chord length.
;;; ================================================================

(vl-load-com)

(defun PLD:GetSpace (doc / cv)
  (setq cv (getvar "CVPORT"))
  (if (= cv 1)
    (vla-get-PaperSpace doc)
    (vla-get-ModelSpace doc)
  )
)

(defun PLD:3DPoint (p)
  (vlax-3d-point
    (list
      (float (car p))
      (float (cadr p))
      (float (if (caddr p) (caddr p) 0.0))
    )
  )
)

(defun PLD:Distance2D (a b)
  (sqrt
    (+
      (expt (- (car a) (car b)) 2.0)
      (expt (- (cadr a) (cadr b)) 2.0)
    )
  )
)

(defun PLD:DimPoint (p1 p2 side offset / dx dy len mx my nx ny c1 c2)
  (setq dx  (- (car p2)  (car p1))
        dy  (- (cadr p2) (cadr p1))
        len (sqrt (+ (* dx dx) (* dy dy)))
        mx  (/ (+ (car p1)  (car p2)) 2.0)
        my  (/ (+ (cadr p1) (cadr p2)) 2.0)
  )

  (if (> len 1.0e-10)
    (progn
      ;; Unit perpendicular vector.
      (setq nx (/ (- dy) len)
            ny (/ dx len)
            c1 (list (+ mx (* nx offset)) (+ my (* ny offset)) 0.0)
            c2 (list (- mx (* nx offset)) (- my (* ny offset)) 0.0)
      )

      ;; Pick the candidate nearest to the user's side point.
      (if (< (PLD:Distance2D c1 side) (PLD:Distance2D c2 side)) c1 c2)
    )
  )
)

(defun c:PLDIM (/ *error* acad doc space oldecho sel ent obj typ endp closed
                  segcount side offset i p1 p2 dp dimobj made skipped)

  (vl-load-com)

  (setq acad (vlax-get-acad-object)
        doc  (vla-get-ActiveDocument acad)
        space (PLD:GetSpace doc)
        oldecho (getvar "CMDECHO")
  )

  (defun *error* (msg)
    (if oldecho (setvar "CMDECHO" oldecho))
    (if (and doc (= 8 (logand 8 (getvar "UNDOCTL"))))
      (vla-EndUndoMark doc)
    )
    (if (and msg
             (not (wcmatch (strcase msg) "*CANCEL*,*QUIT*,*EXIT*")))
      (princ (strcat "\nError: " msg))
    )
    (princ)
  )

  (setvar "CMDECHO" 0)
  (vla-StartUndoMark doc)

  (setq sel (entsel "\nSelect polyline to dimension: "))

  (if sel
    (progn
      (setq ent (car sel)
            obj (vlax-ename->vla-object ent)
            typ (vla-get-ObjectName obj)
      )

      (if (not (member typ '("AcDbPolyline" "AcDb2dPolyline")))
        (princ "\nSelected object is not a 2D polyline.")
        (progn
          (setq side (getpoint "\nClick the side where dimensions should be placed: "))

          (if side
            (progn
              (initget 6)
              (setq offset
                (getdist
                  (strcat
                    "\nDimension offset <"
                    (rtos (max 1.0 (getvar "DIMDLI")) 2 2)
                    ">: "
                  )
                )
              )
              (if (null offset)
                (setq offset (max 1.0 (getvar "DIMDLI")))
              )

              (setq endp     (fix (vlax-curve-getEndParam ent))
                    closed   (= :vlax-true (vla-get-Closed obj))
                    segcount (if closed endp endp)
                    i        0
                    made     0
                    skipped  0
              )

              ;; For an open polyline, end parameter equals segment count.
              ;; For a closed polyline, the final segment ends at endParam.
              (while (< i segcount)
                (setq p1 (vlax-curve-getPointAtParam ent i)
                      p2 (vlax-curve-getPointAtParam ent (1+ i))
                )

                (if (and p1 p2 (> (distance p1 p2) 1.0e-10))
                  (progn
                    (setq dp (PLD:DimPoint p1 p2 side offset))
                    (if dp
                      (progn
                        (setq dimobj
                          (vla-AddDimAligned
                            space
                            (PLD:3DPoint p1)
                            (PLD:3DPoint p2)
                            (PLD:3DPoint dp)
                          )
                        )
                        (vla-Update dimobj)
                        (setq made (1+ made))
                      )
                      (setq skipped (1+ skipped))
                    )
                  )
                  (setq skipped (1+ skipped))
                )
                (setq i (1+ i))
              )

              (princ
                (strcat
                  "\nCreated " (itoa made) " aligned segment dimension(s)."
                  (if (> skipped 0)
                    (strcat " Skipped " (itoa skipped) " zero-length segment(s).")
                    ""
                  )
                )
              )
            )
          )
        )
      )
    )
  )

  (vla-EndUndoMark doc)
  (setvar "CMDECHO" oldecho)
  (princ)
)

(princ "\nPolyline Segment Dimensions loaded. Type PLDIM to run.")
(princ)
