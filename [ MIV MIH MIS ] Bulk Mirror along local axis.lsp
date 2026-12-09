;;; Bulk_Mirror_Local_Axis_FIXED.lsp
;;; Commands:
;;;   MIV - mirror each selected LWPOLYLINE about its longest vertical segment
;;;   MIH - mirror each selected LWPOLYLINE about its longest horizontal segment
;;;   MIS - mirror each selected LWPOLYLINE about its longest slanted segment

(vl-load-com)

(if (not *BMA-TOL*)
  (setq *BMA-TOL* 1.0e-6)
)

(defun BMA:VariantToList (x)
  (cond
    ((= (type x) 'VARIANT)
     (BMA:VariantToList (vlax-variant-value x)))
    ((= (type x) 'SAFEARRAY)
     (vlax-safearray->list x))
    ((listp x) x)
    (T nil)
  )
)

(defun BMA:GetOCSPoints (obj / coords elev pts)
  (setq coords (BMA:VariantToList (vla-get-Coordinates obj))
        elev   (vla-get-Elevation obj)
        pts    '()
  )
  (while (and coords (cadr coords))
    (setq pts
      (cons (list (car coords) (cadr coords) elev) pts)
    )
    (setq coords (cddr coords))
  )
  (reverse pts)
)

(defun BMA:BuildSegments (pts closed / segs p rest firstPt lastPt)
  (setq segs '()
        rest pts
  )
  (while (and rest (cdr rest))
    (setq segs (cons (list (car rest) (cadr rest)) segs))
    (setq rest (cdr rest))
  )
  (if (and closed (> (length pts) 1))
    (progn
      (setq firstPt (car pts)
            lastPt  (car (last pts))
      )
      (if (> (distance firstPt lastPt) *BMA-TOL*)
        (setq segs (cons (list lastPt firstPt) segs))
      )
    )
  )
  (reverse segs)
)

(defun BMA:Qualifies (mode p1 p2 / dx dy)
  (setq dx (abs (- (car p2) (car p1)))
        dy (abs (- (cadr p2) (cadr p1)))
  )
  (cond
    ((eq mode 'VERTICAL)
     (and (<= dx *BMA-TOL*) (> dy *BMA-TOL*)))
    ((eq mode 'HORIZONTAL)
     (and (<= dy *BMA-TOL*) (> dx *BMA-TOL*)))
    ((eq mode 'SLANT)
     (and (> dx *BMA-TOL*) (> dy *BMA-TOL*)))
    (T nil)
  )
)

(defun BMA:FindAxis (ent obj mode / pts segs seg p1o p2o p1w p2w len maxLen best)
  (setq pts (BMA:GetOCSPoints obj)
        segs (BMA:BuildSegments pts (= :vlax-true (vla-get-Closed obj)))
        maxLen -1.0
        best nil
  )
  (foreach seg segs
    (setq p1o (car seg)
          p2o (cadr seg)
          p1w (trans p1o ent 0)
          p2w (trans p2o ent 0)
    )
    (if (BMA:Qualifies mode p1w p2w)
      (progn
        (setq len (distance p1w p2w))
        (if (> len maxLen)
          (setq maxLen len
                best (list p1w p2w)
          )
        )
      )
    )
  )
  best
)

(defun BMA:MirrorOne (ent mode / obj axis result)
  (setq result
    (vl-catch-all-apply
      '(lambda (/ mirrored)
         (setq obj (vlax-ename->vla-object ent)
               axis (BMA:FindAxis ent obj mode)
         )
         (if axis
           (progn
             (setq mirrored
               (vla-Mirror
                 obj
                 (vlax-3d-point (car axis))
                 (vlax-3d-point (cadr axis))
               )
             )
             (if mirrored
               (progn
                 (vla-Delete obj)
                 'SUCCESS
               )
               'ERROR
             )
           )
           'NOAXIS
         )
       )
    )
  )
  (if (vl-catch-all-error-p result)
    'ERROR
    result
  )
)

(defun BMA:ModeName (mode)
  (cond
    ((eq mode 'VERTICAL) "vertical")
    ((eq mode 'HORIZONTAL) "horizontal")
    ((eq mode 'SLANT) "slanted")
    (T "requested")
  )
)

(defun BMA:Run (mode / *error* acad doc ss i ent status ok skip fail undoOpen)
  (setq acad (vlax-get-acad-object)
        doc (vla-get-ActiveDocument acad)
        undoOpen nil
        ok 0
        skip 0
        fail 0
  )

  (setq *error*
    (lambda (msg)
      (if undoOpen
        (progn
          (vl-catch-all-apply 'vla-EndUndoMark (list doc))
          (setq undoOpen nil)
        )
      )
      (if (and msg
               (/= msg "Function cancelled")
               (/= msg "quit / exit abort"))
        (princ (strcat "\nBulk Mirror error: " msg))
      )
      (princ)
    )
  )

  (prompt
    (strcat
      "\nSelect LWPOLYLINE objects to mirror about their longest "
      (BMA:ModeName mode)
      " segment: "
    )
  )
  (setq ss (ssget '((0 . "LWPOLYLINE"))))

  (if ss
    (progn
      (vla-StartUndoMark doc)
      (setq undoOpen T
            i 0
      )
      (while (< i (sslength ss))
        (setq ent (ssname ss i)
              status (BMA:MirrorOne ent mode)
        )
        (cond
          ((eq status 'SUCCESS) (setq ok (1+ ok)))
          ((eq status 'NOAXIS) (setq skip (1+ skip)))
          (T (setq fail (1+ fail)))
        )
        (setq i (1+ i))
      )
      (vla-EndUndoMark doc)
      (setq undoOpen nil)
      (princ
        (strcat
          "\nBulk Mirror complete - Mirrored: " (itoa ok)
          " | Skipped (no " (BMA:ModeName mode) " segment): " (itoa skip)
          " | Errors: " (itoa fail)
          "."
        )
      )
    )
    (princ "\nNothing selected.")
  )
  (princ)
)

(defun c:MIV () (BMA:Run 'VERTICAL))
(defun c:MIH () (BMA:Run 'HORIZONTAL))
(defun c:MIS () (BMA:Run 'SLANT))

(princ "\nBulk Mirror Local Axis loaded. Commands: MIV, MIH, MIS.")
(princ)
