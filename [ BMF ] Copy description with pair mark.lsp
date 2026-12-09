; JK_PPAIR_NUM_COM2_20261027.lsp
; Command: BMF
; Source attributes:
;   $NUM  = Bar Mark
;   $COM2 = Member / description
; Destination:
;   Numeric Bar Mark MTEXT
; Defaults:
;   Member width = 1380
;   Bar Mark cell width = 240
;   Offset = 810 left

(vl-load-com)

(defun jk:trim (s)
  (if s (vl-string-trim " \t\r\n{}" s) "")
)

(defun jk:digits-only-p (s / i c ok)
  (setq s (jk:trim s)
        i 1
        ok (> (strlen s) 0))
  (while (and ok (<= i (strlen s)))
    (setq c (ascii (substr s i 1)))
    (if (or (< c 48) (> c 57))
      (setq ok nil))
    (setq i (1+ i)))
  ok
)

(defun jk:strip-mtext (s / i n ch out)
  (setq s (if s s "")
        i 1
        n (strlen s)
        out "")
  (while (<= i n)
    (setq ch (substr s i 1))
    (cond
      ((or (= ch "{") (= ch "}"))
       nil)
      ((= ch "\\")
       (if (< i n)
         (progn
           (setq i (1+ i)
                 ch (substr s i 1))
           (cond
             ((member ch '("\\" "{" "}"))
              (setq out (strcat out ch)))
             ((= (strcase ch) "P")
              (setq out (strcat out " ")))
             (T
              (while (and (< i n)
                          (/= (substr s (1+ i) 1) ";"))
                (setq i (1+ i)))
              (if (and (< i n)
                       (= (substr s (1+ i) 1) ";"))
                (setq i (1+ i))))))))
      (T
       (setq out (strcat out ch))))
    (setq i (1+ i)))
  (jk:trim out)
)

(defun jk:clean-mark (s / p)
  (setq p (jk:strip-mtext s))
  (if (jk:digits-only-p p)
    (itoa (atoi p))
    nil)
)

(defun jk:assoc-set (key val alst / old)
  (if (setq old (assoc key alst))
    (subst (cons key val) old alst)
    (cons (cons key val) alst))
)

(defun jk:source-pair (ins / e d typ tag txt num com2 done)
  (setq e (entnext ins)
        num nil
        com2 nil
        done nil)
  (while (and e (not done))
    (setq d (entget e)
          typ (cdr (assoc 0 d)))
    (cond
      ((= typ "ATTRIB")
       (setq tag (cdr (assoc 2 d))
             txt (cdr (assoc 1 d)))
       (if tag
         (cond
           ((= (strcase tag) "$NUM")
            (setq num (jk:clean-mark txt)))
           ((= (strcase tag) "$COM2")
            (setq com2 (jk:trim txt))))))
      ((= typ "SEQEND")
       (setq done T)))
    (if (not done)
      (setq e (entnext e))))
  (if (and num com2 (/= com2 ""))
    (list num com2)
    nil)
)

(defun jk:get-inspt (obj / v)
  (setq v (vl-catch-all-apply 'vlax-get-property (list obj 'InsertionPoint)))
  (if (vl-catch-all-error-p v)
    nil
    (cond
      ((= (type v) 'VARIANT)
       (setq v (vlax-variant-value v))
       (if (= (type v) 'SAFEARRAY)
         (vlax-safearray->list v)
         nil))
      ((= (type v) 'SAFEARRAY)
       (vlax-safearray->list v))
      ((listp v) v)
      (T nil)))
)

(defun jk:get-rot (obj / r)
  (setq r (vl-catch-all-apply 'vlax-get-property (list obj 'Rotation)))
  (if (vl-catch-all-error-p r) 0.0 r)
)

(defun jk:dest-mark (e)
  (jk:clean-mark (cdr (assoc 1 (entget e))))
)

(defun jk:create-left-copy (srcObj newText memberW barW / ip rot off dx dy np cp)
  (setq ip (jk:get-inspt srcObj)
        rot (jk:get-rot srcObj))
  (if (null ip)
    nil
    (progn
      (setq off (+ (/ memberW 2.0) (/ barW 2.0))
            dx (* (- off) (cos rot))
            dy (* (- off) (sin rot))
            np (list (+ (car ip) dx)
                     (+ (cadr ip) dy)
                     (if (caddr ip) (caddr ip) 0.0)))
      (setq cp (vl-catch-all-apply 'vla-Copy (list srcObj)))
      (if (vl-catch-all-error-p cp)
        nil
        (progn
          (vl-catch-all-apply
            'vlax-put-property
            (list cp 'TextString newText))
          (if (vlax-property-available-p cp 'Width T)
            (vl-catch-all-apply
              'vlax-put-property
              (list cp 'Width memberW)))
          (vl-catch-all-apply
            'vlax-put-property
            (list cp 'InsertionPoint (vlax-3d-point np)))
          cp))))
)

(defun c:BMF (/ ss1 ss2 i e pair srcmap bad memberW barW obj mark rec made created)
  (vl-load-com)
  (prompt "\nJK Placeholder Pair - $NUM to $COM2.")

  (prompt "\nSelect SOURCE block references: ")
  (setq ss1 (ssget '((0 . "INSERT"))))
  (if (null ss1)
    (progn (prompt "\nNo source blocks selected.") (princ) (exit)))

  (setq srcmap '()
        bad 0
        i 0)

  (while (< i (sslength ss1))
    (setq e (ssname ss1 i)
          pair (jk:source-pair e))
    (if pair
      (progn
        (setq srcmap (jk:assoc-set (car pair) (cadr pair) srcmap))
        (prompt (strcat "\nSource " (car pair) " -> " (cadr pair))))
      (setq bad (1+ bad)))
    (setq i (1+ i)))

  (prompt
    (strcat
      "\nSource pairs found: " (itoa (length srcmap))
      (if (> bad 0) (strcat " | Unreadable: " (itoa bad)) "")))

  (if (null srcmap)
    (progn (prompt "\nNo valid $NUM / $COM2 pairs found.") (princ) (exit)))

  (prompt "\nSelect DESTINATION Bar Mark MTEXT objects: ")
  (setq ss2 (ssget '((0 . "MTEXT"))))
  (if (null ss2)
    (progn (prompt "\nNo destination MTEXT selected.") (princ) (exit)))

  (setq memberW (getdist "\nEnter MEMBER cell width <1380>: "))
  (if (null memberW) (setq memberW 1380.0))

  (setq barW (getdist "\nEnter BAR MARK cell width <240>: "))
  (if (null barW) (setq barW 240.0))

  (setq i 0
        created 0)

  (while (< i (sslength ss2))
    (setq e (ssname ss2 i)
          obj (vlax-ename->vla-object e)
          mark (jk:dest-mark e))

    (if (and mark (setq rec (assoc mark srcmap)))
      (progn
        (setq made (jk:create-left-copy obj (cdr rec) memberW barW))
        (if made
          (progn
            (setq created (1+ created))
            (prompt (strcat "\nCreated " mark " -> " (cdr rec))))
          (prompt (strcat "\nFailed Bar Mark " mark))))
      (if mark
        (prompt (strcat "\nNo source pair for Bar Mark " mark))))

    (setq i (1+ i)))

  (prompt (strcat "\nDone. Created: " (itoa created)))
  (princ)
)

(prompt "\nJK_PPAIR_NUM_COM2 loaded. Type BMF.")
(princ)
