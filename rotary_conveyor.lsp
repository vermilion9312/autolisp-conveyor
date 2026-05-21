;;; rotary_conveyor.lsp
;;; Command: QQ
;;; Pick two or more inside-edge points, then pick the inside side.
;;; The command creates a closed outline 476 or 500 wide toward the outside.

(setq rc:*default-width* 500.0)
(setq rc:*slot-corner-radius* 111.4)
(setq rc:*preview-segments* nil)
(setq rc:*default-osmode* 679)
(setq rc:*osnap-mode* "_end,mid,cen,int,per,nea")

(defun rc:pt2 (pt)
  (list (car pt) (cadr pt))
)

(defun rc:v+ (a b)
  (list (+ (car a) (car b)) (+ (cadr a) (cadr b)))
)

(defun rc:v- (a b)
  (list (- (car a) (car b)) (- (cadr a) (cadr b)))
)

(defun rc:v* (v s)
  (list (* (car v) s) (* (cadr v) s))
)

(defun rc:vlen (v)
  (sqrt (+ (* (car v) (car v)) (* (cadr v) (cadr v))))
)

(defun rc:dot (a b)
  (+ (* (car a) (car b)) (* (cadr a) (cadr b)))
)

(defun rc:cross (a b)
  (- (* (car a) (cadr b)) (* (cadr a) (car b)))
)

(defun rc:dist2 (a b / dx dy)
  (setq dx (- (car a) (car b))
        dy (- (cadr a) (cadr b))
  )
  (+ (* dx dx) (* dy dy))
)

(defun rc:same-point-p (a b)
  (and (equal (car a) (car b) 1e-9) (equal (cadr a) (cadr b) 1e-9))
)

(defun rc:active-osmode (mode / stripped)
  (setq stripped
    (if (>= mode 16384)
      (- mode 16384)
      mode
    )
  )
  (if (= stripped 0)
    rc:*default-osmode*
    stripped
  )
)

(defun rc:snap-point (pt / snapped)
  (setq snapped (osnap pt rc:*osnap-mode*))
  (if snapped snapped pt)
)

(defun rc:unit (v / len)
  (setq len (rc:vlen v))
  (if (equal len 0.0 1e-9)
    nil
    (rc:v* v (/ 1.0 len))
  )
)

(defun rc:left-normal (a b / u)
  (setq u (rc:unit (rc:v- b a)))
  (if u
    (list (- (cadr u)) (car u))
  )
)

(defun rc:line-intersection (p1 p2 p3 p4 / x1 y1 x2 y2 x3 y3 x4 y4 den tval)
  (setq x1 (car p1)
        y1 (cadr p1)
        x2 (car p2)
        y2 (cadr p2)
        x3 (car p3)
        y3 (cadr p3)
        x4 (car p4)
        y4 (cadr p4)
        den (- (* (- x1 x2) (- y3 y4)) (* (- y1 y2) (- x3 x4)))
  )
  (if (equal den 0.0 1e-9)
    nil
    (progn
      (setq tval
        (/ (- (* (- x1 x3) (- y3 y4)) (* (- y1 y3) (- x3 x4))) den)
      )
      (list (+ x1 (* tval (- x2 x1))) (+ y1 (* tval (- y2 y1))))
    )
  )
)

(defun rc:offset-vertex (pts idx side half / cnt prev cur next n1 n2 p1 p2 p3 p4 hit avg)
  (setq cnt (length pts)
        cur (nth idx pts)
  )
  (cond
    ((= idx 0)
      (setq next (nth 1 pts)
            n1 (rc:v* (rc:left-normal cur next) side)
      )
      (rc:v+ cur (rc:v* n1 half))
    )
    ((= idx (1- cnt))
      (setq prev (nth (1- idx) pts)
            n1 (rc:v* (rc:left-normal prev cur) side)
      )
      (rc:v+ cur (rc:v* n1 half))
    )
    (T
      (setq prev (nth (1- idx) pts)
            next (nth (1+ idx) pts)
            n1 (rc:v* (rc:left-normal prev cur) side)
            n2 (rc:v* (rc:left-normal cur next) side)
            p1 (rc:v+ prev (rc:v* n1 half))
            p2 (rc:v+ cur (rc:v* n1 half))
            p3 (rc:v+ cur (rc:v* n2 half))
            p4 (rc:v+ next (rc:v* n2 half))
            hit (rc:line-intersection p1 p2 p3 p4)
      )
      (if hit
        hit
        (progn
          (setq avg (rc:unit (rc:v+ n1 n2)))
          (if avg
            (rc:v+ cur (rc:v* avg half))
            (rc:v+ cur (rc:v* n1 half))
          )
        )
      )
    )
  )
)

(defun rc:offset-side (pts side half / idx result)
  (setq idx 0
        result nil
  )
  (repeat (length pts)
    (setq result (append result (list (rc:offset-vertex pts idx side half)))
          idx (1+ idx)
    )
  )
  result
)

(defun rc:make-lwpolyline (pts closed / data)
  (setq data
    (append
      (list
        '(0 . "LWPOLYLINE")
        '(100 . "AcDbEntity")
        '(100 . "AcDbPolyline")
        (cons 90 (length pts))
        (cons 70 (if closed 1 0))
      )
      (apply 'append
        (mapcar
          '(lambda (pt)
             (list (cons 10 (rc:pt2 pt)))
           )
          pts
        )
      )
    )
  )
  (entmakex data)
)

(defun rc:first-found-file (names / found)
  (while (and names (null found))
    (setq found (findfile (car names))
          names (cdr names)
    )
  )
  found
)

(defun rc:ensure-linetype (name / found linfile)
  (setq found (tblsearch "LTYPE" name))
  (if (null found)
    (progn
      (setq linfile (rc:first-found-file (list "acad.lin" "acadlt.lin" "acadiso.lin" "acadltiso.lin")))
      (if linfile
        (command "_.-LINETYPE" "_Load" name linfile "")
      )
      (setq found (tblsearch "LTYPE" name))
    )
  )
  found
)

(defun rc:add-xdata (ent app values / data xdata)
  (if ent
    (progn
      (regapp app)
      (setq xdata (list -3 (append (list app) values))
            data (append (entget ent) (list xdata))
      )
      (entmod data)
      (entupd ent)
    )
  )
  ent
)

(defun rc:add-centerline-xdata (ent)
  (rc:add-xdata ent "CONVEYOR" (list (cons 1000 "CENTERLINE")))
)

(defun rc:add-chain-xdata (ent)
  (rc:add-xdata ent "CONVEYOR" (list (cons 1000 "CHAIN")))
)

(defun rc:make-centerline (pts / data ltype ent)
  (setq ltype (rc:ensure-linetype "CENTER2"))
  (setq data
    (append
      (list
        '(0 . "LWPOLYLINE")
        '(100 . "AcDbEntity")
        '(62 . 1)
      )
      (if ltype
        (list '(6 . "CENTER2"))
        nil
      )
      (list
        '(100 . "AcDbPolyline")
        (cons 90 (length pts))
        '(70 . 0)
      )
      (apply 'append
        (mapcar
          '(lambda (pt)
             (list (cons 10 (rc:pt2 pt)))
           )
          pts
        )
      )
    )
  )
  (setq ent (entmakex data))
  ent
)

(defun rc:make-center2-polyline (vertices closed / data ltype ent)
  (setq ltype (rc:ensure-linetype "CENTER2"))
  (setq data
    (append
      (list
        '(0 . "LWPOLYLINE")
        '(100 . "AcDbEntity")
        '(62 . 1)
      )
      (if ltype
        (list '(6 . "CENTER2"))
        nil
      )
      (list
        '(100 . "AcDbPolyline")
        (cons 90 (length vertices))
        (cons 70 (if closed 1 0))
      )
      (apply 'append vertices)
    )
  )
  (setq ent (entmakex data))
  ent
)

(defun rc:point-segment-dist2 (pt a b / ab ap len2 tval foot)
  (setq ab (rc:v- b a)
        ap (rc:v- pt a)
        len2 (rc:dot ab ab)
  )
  (if (equal len2 0.0 1e-9)
    (rc:dist2 pt a)
    (progn
      (setq tval (/ (rc:dot ap ab) len2))
      (cond
        ((< tval 0.0) (setq tval 0.0))
        ((> tval 1.0) (setq tval 1.0))
      )
      (setq foot (rc:v+ a (rc:v* ab tval)))
      (rc:dist2 pt foot)
    )
  )
)

(defun rc:add-point-if-new (pts pt)
  (if (or (null pts) (not (rc:same-point-p (last pts) pt)))
    (append pts (list pt))
    pts
  )
)

(defun rc:path-between-distances (pts start-dist end-dist / result acc a b seglen seg-start seg-end from to dir p1 p2)
  (setq result nil
        acc 0.0
  )
  (if (and (>= start-dist 0.0) (> end-dist start-dist))
    (progn
      (while (cdr pts)
        (setq a (car pts)
              b (cadr pts)
              seglen (rc:vlen (rc:v- b a))
              seg-start acc
              seg-end (+ acc seglen)
        )
        (if (and (> seglen 1e-9) (> seg-end start-dist) (< seg-start end-dist))
          (progn
            (setq from (max start-dist seg-start)
                  to (min end-dist seg-end)
                  dir (rc:unit (rc:v- b a))
                  p1 (rc:v+ a (rc:v* dir (- from seg-start)))
                  p2 (rc:v+ a (rc:v* dir (- to seg-start)))
                  result (rc:add-point-if-new result p1)
                  result (rc:add-point-if-new result p2)
            )
          )
        )
        (setq acc seg-end
              pts (cdr pts)
        )
      )
    )
  )
  result
)

(defun rc:slot-side-vertices (pts bulge-last / result pt remaining)
  (setq result nil
        remaining pts
  )
  (while remaining
    (setq pt (car remaining))
    (if (and bulge-last (null (cdr remaining)))
      (setq result (append result (list (list (cons 10 (rc:pt2 pt)) '(42 . -1.0)))))
      (setq result (append result (list (list (cons 10 (rc:pt2 pt))))))
    )
    (setq remaining (cdr remaining))
  )
  result
)

(defun rc:bulge-tan (angle)
  (/ (sin angle) (cos angle))
)

(defun rc:fillet-bulge (din dout / turn theta sign)
  (setq turn (rc:cross din dout)
        theta (abs (atan turn (rc:dot din dout)))
        sign (if (< turn 0.0) -1.0 1.0)
  )
  (* sign (rc:bulge-tan (/ theta 4.0)))
)

(defun rc:slot-fillet-vertex (prev cur next radius / din dout len1 len2 turn theta tanlen t1 t2 bulge)
  (setq din (rc:unit (rc:v- cur prev))
        dout (rc:unit (rc:v- next cur))
  )
  (if (and din dout)
    (progn
      (setq len1 (rc:vlen (rc:v- cur prev))
            len2 (rc:vlen (rc:v- next cur))
            turn (rc:cross din dout)
            theta (abs (atan turn (rc:dot din dout)))
      )
      (if (and (> theta 1e-6) (< theta (- pi 1e-6)))
        (progn
          (setq tanlen (* radius (/ (sin (/ theta 2.0)) (cos (/ theta 2.0)))))
          (if (and (< tanlen len1) (< tanlen len2))
            (progn
              (setq t1 (rc:v- cur (rc:v* din tanlen))
                    t2 (rc:v+ cur (rc:v* dout tanlen))
                    bulge (rc:fillet-bulge din dout)
              )
              (list t1 t2 bulge)
            )
          )
        )
      )
    )
  )
)

(defun rc:filleted-slot-side-vertices (pts radius bulge-last / result prev cur next fillet remaining)
  (setq result nil)
  (if pts
    (progn
      (setq result (list (list (cons 10 (rc:pt2 (car pts)))))
            remaining pts
      )
      (while (cddr remaining)
        (setq prev (car remaining)
              cur (cadr remaining)
              next (caddr remaining)
              fillet (rc:slot-fillet-vertex prev cur next radius)
        )
        (if fillet
          (setq result
            (append result
              (list
                (list (cons 10 (rc:pt2 (car fillet))) (cons 42 (caddr fillet)))
                (list (cons 10 (rc:pt2 (cadr fillet))))
              )
            )
          )
          (setq result (append result (list (list (cons 10 (rc:pt2 cur))))))
        )
        (setq remaining (cdr remaining))
      )
      (if bulge-last
        (setq result (append result (list (list (cons 10 (rc:pt2 (last pts))) '(42 . -1.0)))))
        (setq result (append result (list (list (cons 10 (rc:pt2 (last pts)))))))
      )
    )
  )
  result
)

(defun rc:make-slot-along-path (path radius / left right vertices)
  (if (>= (length path) 2)
    (progn
      (setq left (rc:offset-side path 1.0 radius)
            right (rc:offset-side path -1.0 radius)
            vertices
              (append
                (rc:filleted-slot-side-vertices left rc:*slot-corner-radius* T)
                (rc:filleted-slot-side-vertices (reverse right) rc:*slot-corner-radius* T)
              )
      )
      (rc:add-chain-xdata (rc:make-center2-polyline vertices T))
    )
  )
)

(defun rc:inside-side (pts inside / idx bestdist bestside a b dist side)
  (setq idx 0
        bestdist nil
        bestside 1.0
  )
  (while (< idx (1- (length pts)))
    (setq a (nth idx pts)
          b (nth (1+ idx) pts)
          dist (rc:point-segment-dist2 inside a b)
          side (rc:cross (rc:v- b a) (rc:v- inside a))
    )
    (if (or (null bestdist) (< dist bestdist))
      (setq bestdist dist
            bestside (if (< side 0.0) -1.0 1.0)
      )
    )
    (setq idx (1+ idx))
  )
  bestside
)

(defun rc:outside-side (pts inside)
  (* -1.0 (rc:inside-side pts inside))
)

(defun rc:midpoints-between (a-list b-list / result)
  (setq result nil)
  (while (and a-list b-list)
    (setq result
      (append result
        (list
          (rc:v* (rc:v+ (car a-list) (car b-list)) 0.5)
        )
      )
    )
    (setq a-list (cdr a-list)
          b-list (cdr b-list)
    )
  )
  result
)

(defun rc:polyline-length (pts / total a b)
  (setq total 0.0)
  (while (cdr pts)
    (setq a (car pts)
          b (cadr pts)
          total (+ total (rc:vlen (rc:v- b a)))
          pts (cdr pts)
    )
  )
  total
)

(defun rc:point-at-distance (pts dist / remain a b seglen dir point)
  (if (< dist 0.0)
    nil
    (progn
      (setq remain dist
            point nil
      )
      (while (and (cdr pts) (null point))
        (setq a (car pts)
              b (cadr pts)
              seglen (rc:vlen (rc:v- b a))
        )
        (if (and (> seglen 1e-9) (<= remain seglen))
          (progn
            (setq dir (rc:unit (rc:v- b a))
                  point (list (rc:v+ a (rc:v* dir remain)) dir)
            )
          )
          (setq remain (- remain seglen)
                pts (cdr pts)
          )
        )
      )
      point
    )
  )
)

(defun rc:make-perpendicular-centerline (center-data width / item pt dir normal half p1 p2)
  (if center-data
    (progn
      (setq pt (car center-data)
            dir (cadr center-data)
            normal (list (- (cadr dir)) (car dir))
            half (/ width 2.0)
            p1 (rc:v+ pt (rc:v* normal half))
            p2 (rc:v- pt (rc:v* normal half))
      )
      (rc:make-centerline (list p1 p2))
    )
  )
)

(defun rc:make-cross-centerlines (center width / total start-data end-data slot-path)
  (setq total (rc:polyline-length center)
        start-data (rc:point-at-distance center 388.0)
        end-data (rc:point-at-distance center (- total 311.0))
        slot-path (rc:path-between-distances center 388.0 (- total 311.0))
  )
  (list
    (rc:make-perpendicular-centerline start-data width)
    (rc:make-perpendicular-centerline end-data width)
    (rc:make-slot-along-path slot-path 135.0)
  )
)

(defun rc:make-wide-outline (pts width outside-side / outside outline center center-ent cross)
  (setq outside (rc:offset-side pts outside-side width)
        outline (append pts (reverse outside))
        center (rc:midpoints-between pts outside)
        center-ent (rc:add-centerline-xdata (rc:make-centerline center))
        cross (rc:make-cross-centerlines center width)
  )
  (append (list (rc:make-lwpolyline outline T) center-ent) cross)
)

(defun rc:select-width (/ choice width)
  (setq width nil)
  (while (null width)
    (initget "Q W")
    (setq choice (getkword "\nSelect conveyor width [Q=476/W=500] <Q>: "))
    (cond
      ((null choice) (setq width 476.0))
      ((= choice "Q") (setq width 476.0))
      ((= choice "W") (setq width 500.0))
      (T (princ "\nEnter Q or W."))
    )
  )
  width
)

(defun rc:draw-preview-segment (p1 p2)
  (grdraw p1 p2 -1)
  (setq rc:*preview-segments* (append rc:*preview-segments* (list (list p1 p2))))
)

(defun rc:clear-preview (/ seg)
  (foreach seg rc:*preview-segments*
    (grdraw (car seg) (cadr seg) -1)
  )
  (setq rc:*preview-segments* nil)
  (redraw)
)

(defun rc:collect-points (/ pt pts prev)
  (setq pts nil)
  (setq pt (getpoint "\nSpecify start point: "))
  (if pt
    (progn
      (setq pt (rc:snap-point pt))
      (setq pts (list (rc:pt2 pt)))
      (while
        (setq pt (getpoint (last pts) "\nSpecify next point or press Enter: "))
        (setq pt (rc:snap-point pt))
        (setq pt (rc:pt2 pt))
        (if (not (rc:same-point-p pt (last pts)))
          (progn
            (setq prev (last pts))
            (rc:draw-preview-segment prev pt)
            (setq pts (append pts (list pt)))
          )
        )
      )
    )
  )
  pts
)

(defun c:qq (/ pts made olderr oldosmode activeosmode width inside outside)
  (setq olderr *error*)
  (setq oldosmode (getvar "OSMODE"))
  (setq activeosmode (rc:active-osmode oldosmode))
  (setvar "OSMODE" activeosmode)
  (setq *error*
    (lambda (msg)
      (rc:clear-preview)
      (setvar "OSMODE" oldosmode)
      (setq *error* olderr)
      (if (and msg (/= msg "Function cancelled") (/= msg "quit / exit abort"))
        (princ (strcat "\nError: " msg))
      )
      (princ)
    )
  )
  (setq width (rc:select-width))
  (setq pts (rc:collect-points))
  (cond
    ((null pts)
      (rc:clear-preview)
      (setvar "OSMODE" oldosmode)
      (setq *error* olderr)
      (princ "\nCanceled.")
    )
    ((< (length pts) 2)
      (rc:clear-preview)
      (setvar "OSMODE" oldosmode)
      (setq *error* olderr)
      (princ "\nAt least two points are required.")
    )
    (T
      (setvar "OSMODE" 0)
      (setq inside (getpoint "\nSpecify point on INSIDE side: "))
      (rc:clear-preview)
      (setvar "OSMODE" oldosmode)
      (setq *error* olderr)
      (if inside
        (progn
          (setq inside (rc:pt2 inside)
                outside (rc:outside-side pts inside)
                made (rc:make-wide-outline pts width outside)
          )
          (if (and (nth 0 made) (nth 1 made) (nth 2 made) (nth 3 made) (nth 4 made))
            (princ (strcat "\nCreated closed " (rtos width 2 0) "-wide outside outline, red CENTER2 centerlines, and R135 slot."))
            (princ "\nFailed to create outline.")
          )
        )
        (princ "\nCanceled.")
      )
    )
  )
  (princ)
)

(princ "\nrotary_conveyor.lsp loaded. Command: QQ")
(princ)
