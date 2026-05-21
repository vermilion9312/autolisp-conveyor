;;; joint_conveyor.lsp
;;; Command: WW
;;; Select two or more closed LWPOLYLINE objects.
;;; Fully or partially shared adjacent edges are removed and the remaining
;;; boundary is rebuilt.

(setq jc:*tol* 1e-6)

(defun jc:pt2 (pt)
  (list (car pt) (cadr pt))
)

(defun jc:same-point-p (a b)
  (and (equal (car a) (car b) jc:*tol*) (equal (cadr a) (cadr b) jc:*tol*))
)

(defun jc:v+ (a b)
  (list (+ (car a) (car b)) (+ (cadr a) (cadr b)))
)

(defun jc:v- (a b)
  (list (- (car a) (car b)) (- (cadr a) (cadr b)))
)

(defun jc:v* (v s)
  (list (* (car v) s) (* (cadr v) s))
)

(defun jc:dot (a b)
  (+ (* (car a) (car b)) (* (cadr a) (cadr b)))
)

(defun jc:cross (a b)
  (- (* (car a) (cadr b)) (* (cadr a) (car b)))
)

(defun jc:same-edge-p (e1 e2)
  (or
    (and (jc:same-point-p (car e1) (car e2)) (jc:same-point-p (cadr e1) (cadr e2)))
    (and (jc:same-point-p (car e1) (cadr e2)) (jc:same-point-p (cadr e1) (car e2)))
  )
)

(defun jc:edge-len2 (edge)
  (jc:dot (jc:v- (cadr edge) (car edge)) (jc:v- (cadr edge) (car edge)))
)

(defun jc:point-on-line-p (pt edge / a b)
  (setq a (car edge)
        b (cadr edge)
  )
  (equal (jc:cross (jc:v- b a) (jc:v- pt a)) 0.0 jc:*tol*)
)

(defun jc:edge-collinear-p (e1 e2)
  (and
    (jc:point-on-line-p (car e2) e1)
    (jc:point-on-line-p (cadr e2) e1)
  )
)

(defun jc:param-on-edge (pt edge / a b ab len2)
  (setq a (car edge)
        b (cadr edge)
        ab (jc:v- b a)
        len2 (jc:dot ab ab)
  )
  (if (equal len2 0.0 jc:*tol*)
    0.0
    (/ (jc:dot (jc:v- pt a) ab) len2)
  )
)

(defun jc:param-point (edge tval)
  (jc:v+ (car edge) (jc:v* (jc:v- (cadr edge) (car edge)) tval))
)

(defun jc:ranges-overlap-p (a1 a2 b1 b2 / lo1 hi1 lo2 hi2)
  (setq lo1 (min a1 a2)
        hi1 (max a1 a2)
        lo2 (min b1 b2)
        hi2 (max b1 b2)
  )
  (> (min hi1 hi2) (+ (max lo1 lo2) jc:*tol*))
)

(defun jc:add-param (tval params)
  (if (and (>= tval (- 0.0 jc:*tol*)) (<= tval (+ 1.0 jc:*tol*)))
    (progn
      (if (< tval 0.0) (setq tval 0.0))
      (if (> tval 1.0) (setq tval 1.0))
      (if (not (vl-some '(lambda (p) (equal p tval jc:*tol*)) params))
        (setq params (append params (list tval)))
      )
    )
  )
  params
)

(defun jc:split-params-for-edge (edge edges / params other t1 t2)
  (setq params (list 0.0 1.0))
  (foreach other edges
    (if (and (not (equal edge other)) (jc:edge-collinear-p edge other))
      (progn
        (setq t1 (jc:param-on-edge (car other) edge)
              t2 (jc:param-on-edge (cadr other) edge)
        )
        (if (jc:ranges-overlap-p 0.0 1.0 t1 t2)
          (progn
            (setq params (jc:add-param t1 params))
            (setq params (jc:add-param t2 params))
          )
        )
      )
    )
  )
  (vl-sort params '<)
)

(defun jc:split-edge-by-params (edge params / result idx a b p1 p2)
  (setq result nil
        idx 0
  )
  (while (< idx (1- (length params)))
    (setq a (nth idx params)
          b (nth (1+ idx) params)
    )
    (if (> (- b a) jc:*tol*)
      (progn
        (setq p1 (jc:param-point edge a)
              p2 (jc:param-point edge b)
        )
        (if (not (jc:same-point-p p1 p2))
          (setq result (append result (list (list p1 p2))))
        )
      )
    )
    (setq idx (1+ idx))
  )
  result
)

(defun jc:split-overlapping-edges (edges / result edge params)
  (setq result nil)
  (foreach edge edges
    (setq params (jc:split-params-for-edge edge edges)
          result (append result (jc:split-edge-by-params edge params))
    )
  )
  result
)

(defun jc:closed-flag-p (data / flag)
  (setq flag (cdr (assoc 70 data)))
  (and flag (= 1 (logand 1 flag)))
)

(defun jc:lwpoly-vertices (ent / data result item)
  (setq data (entget ent)
        result nil
  )
  (foreach item data
    (if (= (car item) 10)
      (setq result (append result (list (jc:pt2 (cdr item)))))
    )
  )
  result
)

(defun jc:remove-last-if-closed (pts)
  (if (and (> (length pts) 1) (jc:same-point-p (car pts) (last pts)))
    (reverse (cdr (reverse pts)))
    pts
  )
)

(defun jc:polyline-closed-p (ent pts / data)
  (setq data (entget ent))
  (or
    (jc:closed-flag-p data)
    (and (> (length pts) 1) (jc:same-point-p (car pts) (last pts)))
  )
)

(defun jc:add-or-remove-edge (edge edges / kept removed cur)
  (setq kept nil
        removed nil
  )
  (foreach cur edges
    (if (and (not removed) (jc:same-edge-p edge cur))
      (setq removed T)
      (setq kept (append kept (list cur)))
    )
  )
  (if removed
    kept
    (append edges (list edge))
  )
)

(defun jc:add-raw-polyline-edges (pts edges / clean idx a b)
  (setq clean (jc:remove-last-if-closed pts)
        idx 0
  )
  (while (< idx (length clean))
    (setq a (nth idx clean)
          b (nth (rem (1+ idx) (length clean)) clean)
    )
    (if (not (jc:same-point-p a b))
      (setq edges (append edges (list (list a b))))
    )
    (setq idx (1+ idx))
  )
  edges
)

(defun jc:find-connected-edge (pt edges / idx edge found)
  (setq idx 0
        found nil
  )
  (while (and (< idx (length edges)) (null found))
    (setq edge (nth idx edges))
    (if (or (jc:same-point-p pt (car edge)) (jc:same-point-p pt (cadr edge)))
      (setq found (list idx edge))
    )
    (setq idx (1+ idx))
  )
  found
)

(defun jc:remove-nth (idx items / n result)
  (setq n 0
        result nil
  )
  (foreach item items
    (if (/= n idx)
      (setq result (append result (list item)))
    )
    (setq n (1+ n))
  )
  result
)

(defun jc:trim-closing-point (pts)
  (if (and (> (length pts) 1) (jc:same-point-p (car pts) (last pts)))
    (reverse (cdr (reverse pts)))
    pts
  )
)

(defun jc:build-one-loop (edges / edge rest first current loop found idx next)
  (setq edge (car edges)
        rest (cdr edges)
        first (car edge)
        current (cadr edge)
        loop (list first current)
  )
  (while (and rest (not (jc:same-point-p current first)))
    (setq found (jc:find-connected-edge current rest))
    (if found
      (progn
        (setq idx (car found)
              edge (cadr found)
              next (if (jc:same-point-p current (car edge)) (cadr edge) (car edge))
              loop (append loop (list next))
              current next
              rest (jc:remove-nth idx rest)
        )
      )
      (setq rest nil)
    )
  )
  (if (jc:same-point-p current first)
    (list (jc:trim-closing-point loop) rest)
    nil
  )
)

(defun jc:build-loops (edges / loops built)
  (setq loops nil)
  (while edges
    (setq built (jc:build-one-loop edges))
    (if built
      (setq loops (append loops (list (car built)))
            edges (cadr built)
      )
      (setq edges nil
            loops nil
      )
    )
  )
  loops
)

(defun jc:make-lwpolyline (pts source / source-data layer data)
  (setq source-data (entget source)
        layer (cdr (assoc 8 source-data))
        data
          (append
            (list
              '(0 . "LWPOLYLINE")
              '(100 . "AcDbEntity")
              (cons 8 layer)
              '(100 . "AcDbPolyline")
              (cons 90 (length pts))
              '(70 . 1)
            )
            (apply 'append
              (mapcar
                '(lambda (pt)
                   (list (cons 10 (jc:pt2 pt)))
                 )
                pts
              )
            )
          )
  )
  (entmakex data)
)

(defun jc:selected-entities (ss / idx result)
  (setq idx 0
        result nil
  )
  (repeat (sslength ss)
    (setq result (append result (list (ssname ss idx)))
          idx (1+ idx)
    )
  )
  result
)

(defun jc:collect-raw-edges (ents / edges pts ent ok)
  (setq edges nil
        ok T
  )
  (foreach ent ents
    (setq pts (jc:lwpoly-vertices ent))
    (if (and (>= (length pts) 3) (jc:polyline-closed-p ent pts))
      (setq edges (jc:add-raw-polyline-edges pts edges))
      (setq ok nil)
    )
  )
  (if ok edges nil)
)

(defun jc:remove-shared-subedges (edges / boundary edge)
  (setq boundary nil)
  (foreach edge edges
    (setq boundary (jc:add-or-remove-edge edge boundary))
  )
  boundary
)

(defun jc:collect-boundary-edges (ents / raw split)
  (setq raw (jc:collect-raw-edges ents))
  (if raw
    (progn
      (setq split (jc:split-overlapping-edges raw))
      (jc:remove-shared-subedges split)
    )
    nil
  )
)

(defun c:ww (/ ss ents edges loops made ent)
  (setq ss (ssget '((0 . "LWPOLYLINE"))))
  (cond
    ((null ss)
      (princ "\nCanceled.")
    )
    ((< (sslength ss) 2)
      (princ "\nSelect two or more closed polylines.")
    )
    (T
      (setq ents (jc:selected-entities ss)
            edges (jc:collect-boundary-edges ents)
      )
      (cond
        ((null edges)
          (princ "\nOnly closed LWPOLYLINE objects with at least 3 vertices are supported.")
        )
        (T
          (setq loops (jc:build-loops edges))
          (if loops
            (progn
              (setq made nil)
              (foreach loop loops
                (setq ent (jc:make-lwpolyline loop (car ents)))
                (if ent
                  (setq made (append made (list ent)))
                )
              )
              (if (= (length made) (length loops))
                (progn
                  (foreach ent ents
                    (entdel ent)
                  )
                  (princ (strcat "\nCreated " (itoa (length made)) " joined polyline loop(s)."))
                )
                (princ "\nFailed to create joined polyline loop.")
              )
            )
            (princ "\nCould not build a closed loop. Shared edges may need to be collinear straight segments.")
          )
        )
      )
    )
  )
  (princ)
)

(princ "\njoint_conveyor.lsp loaded. Command: WW")
(princ)
