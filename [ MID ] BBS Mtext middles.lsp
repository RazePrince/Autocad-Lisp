;;; add_first3_then2tabs.lsp -- revised 22-Oct-2026
;;; Command: MID
;;;
;;; Centers complete A=..., B=..., C=... entries in equal-width table cells.
;;; Arrow values such as B=2049->1825 remain one entry.
;;;
;;; USE
;;; 1. APPLOAD this file, then enter MID.
;;; 2. Select one or more TEXT/MTEXT data rows (window/crossing is allowed).
;;; 3. Pick the LEFT edge of the first cell, then the RIGHT edge of that cell.
;;; 4. MID detects the number of columns from the highest A=, B=, C=... label
;;;    found in the selected rows and repeats the first-cell width automatically.
;;;    The same column centers are applied to every selected row.
;;;
;;; Each row remains one editable MTEXT. TEXT is converted to MTEXT.
;;; For 2D tables, the box is measured along the current UCS X/Y axes.
;;; For a rotated 2D table, align the UCS with the table first.
;;; Labels A through Z map to fixed columns; omitted labels leave gaps.
;;; Existing spaces/tabs and paragraph tab settings are normalized.
;;; Each selected row keeps its own current vertical center.
;;; Tabs left inside a value by the old routine become ordinary spaces.
;;; Ordinary character formatting is retained. Fields, stacked fractions,
;;; multiple paragraphs, and unsupported codes are refused before editing.
;;; Text height is retained; the command does not shrink long values.
;;; Uses Windows AutoCAD ActiveX; no Express Tools or external libraries.
;;; Source logic/format checked offline; live AutoCAD rendering not tested.

(vl-load-com)

(defun jrmc-whitespace-p (ch)
  (or (= ch " ") (= ch (chr 9)))
)

(defun jrmc-tabs (n / s)
  (setq s "")
  (repeat n (setq s (strcat s (chr 9))))
  s
)

(defun jrmc-trim (s)
  (vl-string-trim (strcat " " (chr 9)) s)
)

(defun jrmc-fail (s)
  (setq *jrmc-message* s)
  nil
)

;;; Tokens are (raw-string visible-character-or-nil).
;;; Formatting instructions never participate in label detection.
(defun jrmc-tokenize (s / i n ch nx j raw vis tokens depth ok)
  (setq i 1 n (strlen s) tokens nil depth 0 ok T)
  (if (vl-string-search "%<" s)
    (progn
      (jrmc-fail "This row contains a field. Use ordinary text for this command.")
      (setq ok nil)
    )
  )
  (while (and ok (<= i n))
    (setq ch (substr s i 1)
          nx (if (< i n) (substr s (1+ i) 1) "")
          raw ch vis ch)
    (cond
      ((or (= ch (chr 10)) (= ch (chr 13)))
        (jrmc-fail "Select one data row; multiple paragraphs are not supported.")
        (setq ok nil)
      )
      ((= ch "\\")
        (cond
          ((member nx '("\\" "{" "}"))
            (setq raw (substr s i 2) vis nx i (1+ i)))
          ((= nx "~")
            (setq raw (substr s i 2) vis " " i (1+ i)))
          ((member nx '("P" "N"))
            (jrmc-fail "Select one data row; paragraph/column breaks are not supported.")
            (setq ok nil))
          ((and (= nx "U") (= (substr s (+ i 2) 1) "+")
                (<= (+ i 6) n))
            (setq raw (substr s i 7) vis "?" i (+ i 6)))
          ((member nx '("L" "l" "O" "o" "K" "k"))
            (setq raw (substr s i 2) vis nil i (1+ i)))
          ((= nx "S")
            (jrmc-fail "Stacked fractions are not supported; the source was not changed.")
            (setq ok nil))
          ((member nx '("A" "C" "c" "F" "f" "H" "W" "T" "Q" "p"))
            (setq j (+ i 2))
            (while (and (<= j n) (/= (substr s j 1) ";"))
              (setq j (1+ j)))
            (if (> j n)
              (progn
                (jrmc-fail "An MTEXT formatting code has no closing semicolon.")
                (setq ok nil))
              (progn
                ;; Remove previous paragraph properties; MID supplies new ones.
                (setq raw (if (= nx "p") "" (substr s i (1+ (- j i))))
                      vis nil i j))))
          (T
            (jrmc-fail "An unsupported MTEXT control code was found; no change made.")
            (setq ok nil))
        )
      )
      ((and (= ch "^") (= nx "I"))
        (setq raw (substr s i 2) vis (chr 9) i (1+ i)))
      ((and (= ch "^") (member nx '("J" "M")))
        (jrmc-fail "Select one data row; encoded line breaks are not supported.")
        (setq ok nil))
      ((= ch "{") (setq depth (1+ depth) vis nil))
      ((= ch "}")
        (setq depth (1- depth) vis nil)
        (if (< depth 0)
          (progn (jrmc-fail "Unbalanced MTEXT formatting braces.") (setq ok nil))))
    )
    (if ok (setq tokens (cons (list raw vis) tokens)))
    (setq i (1+ i))
  )
  (if (and ok (/= depth 0))
    (progn (jrmc-fail "Unbalanced MTEXT formatting braces.") (setq ok nil)))
  (if ok (reverse tokens) nil)
)

;;; Parse returns (tokens tab-insertions whitespace-removals max-column).
;;; Label records are (visible-start equals-position column token-index).
(defun jrmc-parse (s / tokens tok plain mapping ti vis i n ch k col labels
                        item rest nextitem firstitem prevcol stop value
                        inserts removals j ok)
  (setq *jrmc-message* nil
        tokens (jrmc-tokenize s)
        plain "" mapping nil ti 0)
  (if tokens
    (progn
      (foreach tok tokens
        (setq vis (cadr tok))
        (if vis
          (setq plain (strcat plain vis) mapping (cons ti mapping)))
        (setq ti (1+ ti)))
      (setq mapping (reverse mapping) i 1 n (strlen plain) labels nil)
      (while (<= i n)
        (setq ch (substr plain i 1))
        (if (and (wcmatch (strcase ch) "[A-Z]")
                 (or (= i 1) (jrmc-whitespace-p (substr plain (1- i) 1))))
          (progn
            (setq k (1+ i))
            (while (and (<= k n) (jrmc-whitespace-p (substr plain k 1)))
              (setq k (1+ k)))
            (if (and (<= k n) (= (substr plain k 1) "="))
              (progn
                (setq col (- (ascii (strcase ch)) 64))
                (setq labels (cons (list i k col (nth (1- i) mapping)) labels))))))
        (setq i (1+ i)))
      (setq labels (reverse labels) ok T prevcol 0 inserts nil removals nil)
      (cond
        ((null labels)
          (jrmc-fail "No A=, B=, C=... entries found in this text.")
          (setq ok nil))
        ((/= (jrmc-trim (substr plain 1 (1- (car (car labels))))) "")
          (jrmc-fail "The row must begin with a labeled entry such as A=309.")
          (setq ok nil)))
      (if ok
        (progn
          (setq rest labels)
          (while (and ok rest)
            (setq item (car rest) nextitem (cadr rest)
                  col (nth 2 item)
                  stop (if nextitem (1- (car nextitem)) n)
                  value (jrmc-trim (substr plain (1+ (cadr item)) (- stop (cadr item)))))
            (cond
              ((<= col prevcol)
                (jrmc-fail "Labels must be unique and in A, B, C... order.")
                (setq ok nil))
              ((= value "")
                (jrmc-fail "An entry has no value after its equals sign.")
                (setq ok nil)))
            (if ok
              (progn
                ;; Delta preserves missing columns, e.g. A=309 C=250.
                (setq inserts (cons (cons (nth 3 item) (- col prevcol)) inserts))
                ;; Remove the visible whitespace immediately before each label.
                (setq j (1- (car item)))
                (while (and (> j 0) (jrmc-whitespace-p (substr plain j 1)))
                  (setq removals (cons (nth (1- j) mapping) removals) j (1- j)))
                (setq prevcol col)))
            (setq rest (cdr rest)))
          ;; Remove the final gap, retaining closing formatting braces/codes.
          (setq j n)
          (while (and (> j 0) (jrmc-whitespace-p (substr plain j 1)))
            (setq removals (cons (nth (1- j) mapping) removals) j (1- j)))
        ))
      (if ok (list tokens (reverse inserts) removals prevcol) nil)
    )
    (if (null *jrmc-message*) (jrmc-fail "The selected text is empty."))
  )
)

(defun jrmc-build (parsed / tok idx add out)
  (setq out "" idx 0)
  (foreach tok (car parsed)
    (setq add (assoc idx (cadr parsed)))
    (if add (setq out (strcat out (jrmc-tabs (cdr add)))))
    (if (not (member idx (nth 2 parsed)))
      ;; Old versions could insert tabs inside 2049->1825. Preserve the
      ;; value as one centered run by changing those internal tabs to spaces.
      (setq out (strcat out (if (and (cadr tok) (= (cadr tok) (chr 9)))
                             " " (car tok)))))
    (setq idx (1+ idx)))
  out
)

;;; Explicit decimal notation, independent of current DIMZIN settings.
(defun jrmc-decimal (x / s)
  (setq s (rtos x 2 8))
  (if (= (substr s 1 1) ".") (setq s (strcat "0" s)))
  (if (= (substr s (strlen s) 1) ".") (setq s (strcat s "0")))
  s
)

;;; Center-tab distances are multiples of the entity's default text height.
(defun jrmc-prefix (width columns textheight / i stops cell)
  (setq cell (/ width columns) i 0 stops "")
  (repeat columns
    (setq stops (strcat stops (if (= i 0) "" ",") "c"
                        (jrmc-decimal (/ (* (+ i 0.5) cell) textheight))))
    (setq i (1+ i)))
  (strcat "\\pxi0,l0,r0,ql;\\pxt" stops ";")
)

;;; Escape literal TEXT so it has the same displayed characters as MTEXT.
(defun jrmc-escape-text (s / i ch out)
  (setq i 1 out "")
  (while (<= i (strlen s))
    (setq ch (substr s i 1))
    (if (member ch '("\\" "{" "}")) (setq out (strcat out "\\")))
    (setq out (strcat out ch) i (1+ i)))
  out
)

(defun jrmc-copy-property (source target property / val)
  (if (and (vlax-property-available-p source property)
           (vlax-property-available-p target property T))
    (progn
      (setq val (vl-catch-all-apply 'vlax-get-property (list source property)))
      (if (not (vl-catch-all-error-p val))
        (vl-catch-all-apply 'vlax-put-property (list target property val)))))
)

(defun jrmc-row-center-ucs (obj / mn mx a b ctr)
  ;; Use the current visible extents so each selected row keeps its own
  ;; vertical location when several rows are processed together.
  (vla-GetBoundingBox obj 'mn 'mx)
  (setq a (vlax-safearray->list mn)
        b (vlax-safearray->list mx)
        ctr (mapcar '(lambda (x y) (/ (+ x y) 2.0)) a b))
  (trans ctr 0 1)
)

(defun jrmc-prepare-row (ent / data etype layerdata obj raw h parsed center)
  ;; Return (entity data type object parsed height center-ucs), or NIL.
  ;; *jrmc-message* explains why a selected object was skipped.
  (setq *jrmc-message* nil
        data (entget ent)
        etype (cdr (assoc 0 data)))
  (cond
    ((not (member etype '("TEXT" "MTEXT")))
      (jrmc-fail "Not TEXT or MTEXT."))
    ((progn
       (setq layerdata (tblsearch "LAYER" (cdr (assoc 8 data))))
       (and layerdata (/= 0 (logand 4 (cdr (assoc 70 layerdata))))))
      (jrmc-fail "Object is on a locked layer."))
    ((and (= etype "TEXT") (assoc 71 data) (/= 0 (cdr (assoc 71 data))))
      (jrmc-fail "Mirrored TEXT is not supported."))
    (T
      (setq obj (vlax-ename->vla-object ent)
            raw (vla-get-TextString obj)
            h (cdr (assoc 40 data)))
      (if (= etype "TEXT") (setq raw (jrmc-escape-text raw)))
      (cond
        ((or (null h) (<= h 0.0))
          (jrmc-fail "Text height must be positive."))
        ((null (setq parsed (jrmc-parse raw))) nil)
        (T
          (setq center (jrmc-row-center-ucs obj))
          (list ent data etype obj parsed h center)))))
)

(defun jrmc-apply-row (row leftx width cols normal rot / ent data etype obj parsed h center
                           point prefix content target created scale oblique owner)
  (setq ent (nth 0 row)
        data (nth 1 row)
        etype (nth 2 row)
        obj (nth 3 row)
        parsed (nth 4 row)
        h (nth 5 row)
        center (nth 6 row)
        point (trans (list leftx (cadr center) (if (caddr center) (caddr center) 0.0)) 1 0)
        prefix (jrmc-prefix width cols h)
        content (jrmc-build parsed))

  ;; Preserve TEXT width and oblique overrides during conversion.
  (if (= etype "TEXT")
    (progn
      (setq scale (cdr (assoc 41 data))
            oblique (cdr (assoc 51 data)))
      (if (and scale (/= scale 1.0))
        (setq content (strcat "\\W" (jrmc-decimal scale) ";" content)))
      (if (and oblique (/= oblique 0.0))
        (setq content (strcat "\\Q" (jrmc-decimal (* oblique (/ 180.0 pi))) ";" content)))))

  (if (= etype "MTEXT")
    (setq target obj)
    (progn
      (setq owner (vlax-ename->vla-object (cdr (assoc 330 data)))
            target (vla-AddMText owner (vlax-3d-point point) width " ")
            created target)
      (jrmc-copy-property obj target 'Layer)
      (jrmc-copy-property obj target 'StyleName)
      (jrmc-copy-property obj target 'Color)
      (jrmc-copy-property obj target 'TrueColor)
      (jrmc-copy-property obj target 'Linetype)
      (jrmc-copy-property obj target 'Lineweight)
      (jrmc-copy-property obj target 'EntityTransparency)
      (vla-put-Height target h)))

  (vla-put-Normal target (vlax-3d-point normal))
  (vla-put-Rotation target rot)
  (vla-put-DrawingDirection target 1)
  ;; Middle-left anchors the tab ruler at the common table left edge.
  (vla-put-AttachmentPoint target 4)
  (vla-put-Width target width)
  (vla-put-TextString target (strcat prefix content))
  (vla-put-InsertionPoint target (vlax-3d-point point))
  (vla-Update target)

  ;; Delete source TEXT only after the replacement MTEXT is complete.
  (if (= etype "TEXT") (vla-Delete obj))
  T
)

(defun c:MID (/ *error* doc undo ss i ent row rows skipped maxcol cols
                p1 p2 cellwidth width normal xdir ocsdir rot result done failed)
  (defun *error* (msg)
    (if undo (vl-catch-all-apply 'vla-EndUndoMark (list doc)))
    (if (and msg (not (wcmatch (strcase msg) "*CANCEL*,*QUIT*,*EXIT*")))
      (princ (strcat "\nMID: " msg)))
    (princ)
  )

  (princ "\nSelect one or more TEXT/MTEXT data rows. Window/crossing selection is allowed.")
  (setq ss (ssget '((0 . "TEXT,MTEXT"))))
  (if ss
    (progn
      ;; Validate/parse everything first. Invalid rows are skipped rather than
      ;; blocking the valid rows in a multiple selection.
      (setq i 0 rows nil skipped nil maxcol 0)
      (repeat (sslength ss)
        (setq ent (ssname ss i)
              row (jrmc-prepare-row ent))
        (if row
          (progn
            (setq rows (cons row rows)
                  maxcol (max maxcol (nth 3 (nth 4 row)))))
          (setq skipped (cons (list ent *jrmc-message*) skipped)))
        (setq i (1+ i)))
      (setq rows (reverse rows))

      (if (null rows)
        (princ "\nMID: None of the selected objects contains a usable A=, B=, C=... data row.")
        (progn
          ;; The highest detected label determines the number of columns.
          ;; A/B/C -> 3, A/B/C/D -> 4. Missing intermediate labels still
          ;; preserve their column because labels map to fixed A-Z positions.
          (setq cols maxcol)

          ;; Only the first cell needs to be indicated. Its width is repeated
          ;; for all automatically detected columns. Each selected row retains
          ;; its own current vertical center.
          (princ (strcat "\nMID detected " (itoa cols) " column"
                         (if (= cols 1) "" "s") "."))
          (setq p1 (getpoint "\nPick the LEFT edge of the FIRST cell: "))
          (if p1
            (setq p2 (getpoint p1 "\nPick the RIGHT edge of the FIRST cell: ")))
          (if (and p1 p2)
            (progn
              (setq cellwidth (- (car p2) (car p1))
                    width (* cellwidth cols))
              (if (<= cellwidth 1e-8)
                (princ "\nPick the first-cell left boundary first, then its right boundary in the current UCS.")
                (progn
                  (setq normal (trans '(0.0 0.0 1.0) 1 0 T)
                        xdir (trans '(1.0 0.0 0.0) 1 0 T)
                        ocsdir (trans xdir 0 normal T)
                        rot (atan (cadr ocsdir) (car ocsdir))
                        doc (vla-get-ActiveDocument (vlax-get-acad-object))
                        done 0 failed 0)
                  (vla-StartUndoMark doc)
                  (setq undo T)
                  (foreach row rows
                    (setq result (vl-catch-all-apply
                                   'jrmc-apply-row
                                   (list row (car p1) width cols normal rot)))
                    (if (vl-catch-all-error-p result)
                      (setq failed (1+ failed))
                      (setq done (1+ done))))
                  (vla-EndUndoMark doc)
                  (setq undo nil)
                  (princ (strcat "\nMID: Centered " (itoa done) " row"
                                 (if (= done 1) "" "s") " across " (itoa cols)
                                 " detected equal columns (" (rtos cellwidth 2 3)
                                 " units each)."))
                  (if skipped
                    (princ (strcat " Skipped " (itoa (length skipped))
                                   " selected object" (if (= (length skipped) 1) "" "s")
                                   " that did not match the row format.")))
                  (if (> failed 0)
                    (princ (strcat " " (itoa failed)
                                   " row(s) could not be updated; use U if needed.")))
                ))))
        ))
    )
    (princ "\nNothing selected."))
  (princ)
)

(princ "\nLoaded MID: auto-detect A=, B=, C=... columns; pick only the first-cell width.")
(princ)
