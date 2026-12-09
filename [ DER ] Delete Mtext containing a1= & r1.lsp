(defun c:DER (/ ss i en txt deleted)

  (vl-load-com)

  ;; ------------------------------------------------------------
  ;; DER
  ;; Deletes TEXT / MTEXT containing parameter patterns such as:
  ;;
  ;;   a1=90
  ;;   a2=30->31
  ;;   a3=90
  ;;   r1=5421->6296
  ;;   r2=50
  ;;
  ;; The drawing font may DISPLAY "a" like Greek alpha,
  ;; but the stored AutoCAD text is actually normal Latin "a".
  ;;
  ;; To avoid deleting ordinary words containing "a" or "r",
  ;; DER only matches A/R followed by a number and "=".
  ;; ------------------------------------------------------------

  (defun DER:GetText (e / d s x)
    (setq d (entget e)
          s "")
    (foreach x d
      (if (or (= (car x) 1) (= (car x) 3))
        (setq s (strcat s (cdr x)))
      )
    )
    s
  )

  ;; Remove spaces and common MTEXT control characters that can
  ;; break a visible A1= / R1= sequence.
  (defun DER:Normalize (s / u chars)
    (setq u (strcase s))
    (foreach chars '(" " "\t" "\n" "\r" "\\P" "{" "}")
      (while (vl-string-search chars u)
        (setq u
          (strcat
            (substr u 1 (vl-string-search chars u))
            (substr u (+ (vl-string-search chars u) (strlen chars) 1))
          )
        )
      )
    )
    u
  )

  (defun DER:MatchP (s / u n hit)
    (setq u (DER:Normalize s)
          n 1
          hit nil)

    ;; Match A1= ... A99= and R1= ... R99=
    (while (and (<= n 99) (not hit))
      (if
        (or
          (vl-string-search (strcat "A" (itoa n) "=") u)
          (vl-string-search (strcat "R" (itoa n) "=") u)
        )
        (setq hit T)
      )
      (setq n (1+ n))
    )
    hit
  )

  (prompt "\nSelect TEXT/MTEXT to check, or press Enter to scan ALL: ")
  (setq ss (ssget '((0 . "TEXT,MTEXT"))))

  (if (null ss)
    (setq ss (ssget "_X" '((0 . "TEXT,MTEXT"))))
  )

  (setq deleted 0)

  (if ss
    (progn
      (setq i 0)
      (repeat (sslength ss)
        (setq en  (ssname ss i)
              txt (DER:GetText en))

        (if (DER:MatchP txt)
          (progn
            (entdel en)
            (setq deleted (1+ deleted))
          )
        )

        (setq i (1+ i))
      )

      (prompt
        (strcat
          "\nDER complete. Deleted "
          (itoa deleted)
          " matching TEXT/MTEXT object(s)."
        )
      )
    )
    (prompt "\nNo TEXT or MTEXT found.")
  )

  (princ)
)

(prompt "\nDER loaded. Type DER to run.")
(princ)
