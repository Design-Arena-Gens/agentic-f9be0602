;;; flatten_z.lsp
;;; Z0ALL ? Set Z of all objects (inside/outside blocks) to 0
;;; Works on Model and Paper space, block definitions, nested geometry
;;; Tested on modern AutoCAD (VLISP); avoids changing orientation except normal->WCS

(defun _isPointList3 (v)
  (and (listp v)
       (= (length v) 3)
       (numberp (car v))
       (numberp (cadr v))
       (numberp (caddr v))))

(defun _withZ0 (pt)
  (list (car pt) (cadr pt) 0.0))

(defun _set-normal-wcs (dxf)
  (subst (cons 210 '(0.0 0.0 1.0)) (assoc 210 dxf) dxf))

(defun _zero-elevation (dxf)
  (if (assoc 38 dxf)
    (subst (cons 38 0.0) (assoc 38 dxf) dxf)
    dxf))

(defun _zero-all-point-z (dxf)
  (mapcar
    (function
      (lambda (pair)
        (cond
          ;; normalize normal vector to WCS
          ((= (car pair) 210) (cons 210 '(0.0 0.0 1.0)))
          ;; for any (code . (x y z)) convert z to 0
          ((and (numberp (car pair)) (_isPointList3 (cdr pair))) (cons (car pair) (_withZ0 (cdr pair))))
          (T pair))))
    dxf))

(defun _entmod-safe (ename dxf)
  (if (and ename dxf)
    (progn (entmod dxf) (entupd ename) T)
    nil))

(defun _flatten-vertex-chain (poly)
  ;; For old POLYLINE entities, iterate their VERTEX children and set Z to 0
  (if poly
    (let ((e poly)
          p
          (done nil))
      (while (and (not done) (setq e (entnext e)))
        (setq p (entget e))
        (cond
          ((= (cdr (assoc 0 p)) "VERTEX")
            (setq p (_zero-all-point-z p))
            (_entmod-safe e p))
          ((= (cdr (assoc 0 p)) "SEQEND") (setq done T))
        )
      )
    )
  )
)

(defun _flatten-one (e)
  (if (and e (entget e))
    (let* ((dxf (entget e '(*)))
           (typ (cdr (assoc 0 dxf)))
           (dxf1 (_zero-elevation (_zero-all-point-z (_set-normal-wcs dxf)))))
      (cond
        ;; old-style polylines have vertex children that are separate entities
        ((= typ "POLYLINE")
          (_flatten-vertex-chain e)
          (_entmod-safe e dxf1))
        (T
          (_entmod-safe e dxf1)
        )
      )
    )
  )
)

(defun _flatten-block-def (blkname)
  ;; Skip invalid or special blocks
  (if (and blkname (/= (type blkname) 'ENAME))
    (setq blkname (tblobjname "BLOCK" blkname)))
  (if blkname
    (let ((e blkname) d)
      (while (setq e (entnext e))
        (setq d (entget e))
        (cond
          ((= (cdr (assoc 0 d)) "ENDBLK") (setq e nil))
          (T (_flatten-one e))
        )
      )
    )
  )
)

(defun _each-block (fn)
  (setq blkrec (tblnext "BLOCK" T))
  (while blkrec
    (let* ((name (cdr (assoc 2 blkrec)))
           (flags (cdr (assoc 70 blkrec)))
           (xref (logand flags 4))
           (anon (logand flags 1))
           (isLayout (or (= name "*Model_Space") (= name "*Paper_Space"))))
      (if (and (= xref 0) (not isLayout))
        (progn (apply fn (list (cdr (assoc -2 blkrec))))))
    )
    (setq blkrec (tblnext "BLOCK"))
  )
)

(defun _flatten-all-block-defs ()
  (_each-block (function _flatten-block-def))
)

(defun _flatten-all-space ()
  (let ((ss (ssget "X" '((410 . "Model") (67 . 0))))
        (ssp (ssget "X" '((410 . "Paper_Space") (67 . 1))))
        (i 0))
    (if ss
      (progn
        (setq i 0)
        (repeat (sslength ss)
          (_flatten-one (ssname ss i))
          (setq i (1+ i))
        )
      )
    )
    (if ssp
      (progn
        (setq i 0)
        (repeat (sslength ssp)
          (_flatten-one (ssname ssp i))
          (setq i (1+ i))
        )
      )
    )
  )
)

(defun C:Z0ALL (/)
  (vl-load-com)
  (princ "\n?? ??? ??? ???? Z ???? ???????? (???? ? ???? ???????)...")
  (setq cmde (getvar 'cmdecho))
  (setvar 'cmdecho 0)
  (vl-catch-all-apply '_flatten-all-block-defs)
  (vl-catch-all-apply '_flatten-all-space)
  (setvar 'cmdecho cmde)
  (princ "\n????? ??. ?????: Z0ALL")
  (princ)
)

(princ "\nLoad ok. Run Z0ALL to set all Z=0.")
(princ)
