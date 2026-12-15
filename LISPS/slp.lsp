;;; ---------------------------------------------------------------
;;; SLP v3.5 - Slope semicircle layout generator (Windows AutoCAD)
;;; Pick facing line -> pick border line -> enter radius
;;; - works on open lines AND closed polylines (pond, rectangle)
;;; - semicircles are cut at the border line (no TRIM used)
;;; - near the ends, cells move closer so they touch each other
;;; - open ends are cut at connectors between the selected curves
;;; - nonzero slope legs are kept
;;; - one polyline per slope, layer of the facing line
;;; ---------------------------------------------------------------
(vl-load-com)

(defun slp:pick (msg / s res)
  (while (and (not res) (setq s (entsel msg)))
    (if (member (cdr (assoc 0 (entget (car s))))
                '("LINE" "LWPOLYLINE" "POLYLINE" "ARC" "SPLINE"))
      (setq res s)
      (princ "\nMust be a line / polyline / arc / spline.")))
  res)

(defun slp:len (e)
  (vlax-curve-getDistAtParam e (vlax-curve-getEndParam e)))

(defun slp:unit (d / l)
  (setq l (sqrt (+ (* (car d) (car d)) (* (cadr d) (cadr d)))))
  (if (< l 1e-12) (list 1.0 0.0) (list (/ (car d) l) (/ (cadr d) l))))

;; Delete a COM object without allowing cleanup to mask the real error.
(defun slp:del (obj)
  (if obj (vl-catch-all-apply 'vla-delete (list obj))))

(defun slp:best (res / val lst best bl o l)
  ;; Offset returns a VARIANT containing a SAFEARRAY.  Some AutoCAD
  ;; versions return the SAFEARRAY directly, so handle both forms.
  (setq val (vl-catch-all-apply 'vlax-variant-value (list res)))
  (if (vl-catch-all-error-p val) (setq val res))
  (setq lst (vl-catch-all-apply 'vlax-safearray->list (list val)))
  (if (vl-catch-all-error-p lst)
    nil
    (progn
      (setq bl -1.0)
      (foreach o lst
        (setq l (slp:len o))
        (if (> l bl) (setq bl l best o)))
      (foreach o lst
        (if (not (eq o best)) (slp:del o)))
      best)))

(defun slp:off (obj dist / res)
  (setq res (vl-catch-all-apply 'vla-offset (list obj dist)))
  (if (vl-catch-all-error-p res) nil (slp:best res)))

;; average distance of a curve from the border (20 sample points)
(defun slp:avgd (o eB / L k sum p)
  (setq L (slp:len o) k 0 sum 0.0)
  (while (< k 20)
    (setq p (vlax-curve-getPointAtDist o (* L (/ (+ k 0.5) 20.0))))
    (setq sum (+ sum (distance p (vlax-curve-getClosestPointTo eB p))))
    (setq k (1+ k)))
  (/ sum 20.0))

;; Direction of the guide at distance d.
(defun slp:mu (M d len / prm)
  (setq prm (cond ((<= d 0.0) (vlax-curve-getStartParam M))
                  ((>= d len) (vlax-curve-getEndParam M))
                  (T (vlax-curve-getParamAtDist M d))))
  (slp:unit (vlax-curve-getFirstDeriv M prm)))

(defun slp:step (p u d)
  (list (+ (car p) (* d (car u))) (+ (cadr p) (* d (cadr u))) (caddr p)))

(defun slp:dot (a b)
  (+ (* (car a) (car b)) (* (cadr a) (cadr b))))

(defun slp:vec (a b)
  (mapcar '- b a))

;; Open ends can need a circle centre beyond the actual offset curve.
(defun slp:mp (M d len)
  (cond ((< d 0.0) (slp:step (vlax-curve-getStartPoint M) (slp:mu M 0.0 len) d))
        ((> d len) (slp:step (vlax-curve-getEndPoint M) (slp:mu M len len) (- d len)))
        (T (vlax-curve-getPointAtDist M d))))

;; Next circle centre is one radius from the previous arc endpoint.
(defun slp:ctr (M dprev len S R limit / h eps dp d dd below res lo hi md k)
  (setq h (/ R 20.0) eps (* R 1e-4) dp dprev below nil)
  (if (< (distance (slp:mp M dp len) S) (- R eps)) (setq below T))
  (while (and (not res) (< dp limit))
    (setq d  (min limit (+ dp h))
          dd (distance (slp:mp M d len) S))
    (if (< dd (- R eps)) (setq below T))
    (if (and below (>= dd R))
      (progn
        (setq lo dp hi d k 0)
        (while (< k 40)
          (setq md (/ (+ lo hi) 2.0))
          (if (>= (distance (slp:mp M md len) S) R)
            (setq hi md)
            (setq lo md))
          (setq k (1+ k)))
        (setq res hi))
      (setq dp d)))
  res)

;; signed side of point pt relative to curve E
(defun slp:side (E pt / cp prm d dl)
  (setq cp  (vlax-curve-getClosestPointTo E pt)
        prm (vlax-curve-getParamAtPoint E cp))
  (if (null prm)
    0.0
    (progn
      (setq d  (vlax-curve-getFirstDeriv E prm)
            dl (sqrt (+ (* (car d) (car d)) (* (cadr d) (cadr d)))))
      (if (< dl 1e-12)
        0.0
        (/ (- (* (car d) (- (cadr pt) (cadr cp)))
              (* (cadr d) (- (car pt) (car cp))))
           dl)))))

(defun slp:out (eB pt sr tol)
  ;; sr is a sign, so tol is measured in drawing units.
  (< (* (slp:side eB pt) sr) (- tol)))

(defun slp:mid (a b)
  (mapcar '(lambda (x y) (/ (+ x y) 2.0)) a b))

(defun slp:heading (a b)
  ;; WCS heading: AutoLISP's angle uses the current construction plane.
  (atan (- (cadr b) (cadr a)) (- (car b) (car a))))

(defun slp:bulge (a b c sign / ax ay bx by quarter)
  (setq ax (- (car a) (car c)) ay (- (cadr a) (cadr c))
        bx (- (car b) (car c)) by (- (cadr b) (cadr c))
        quarter (/ (atan (abs (- (* ax by) (* ay bx)))
                         (+ (* ax bx) (* ay by))) 4.0))
  (* sign (/ (sin quarter) (cos quarter))))

;; Always erase the temporary entity, even if object conversion fails.
(defun slp:intersect (tmp border / result)
  (if tmp
    (progn
      (setq result (vl-catch-all-apply
                     '(lambda () (vlax-invoke (vlax-ename->vla-object tmp)
                                              'IntersectWith
                                              (vlax-ename->vla-object border) 0))
                     nil))
      (entdel tmp)
      (if (not (vl-catch-all-error-p result)) result))))

;; Where the circle crosses the border on the facing half.
;; want = 'L (behind) or 'R (ahead).
(defun slp:cross (C R eB u nf want / tmp pts k p v al lw best ba)
  (setq tmp (entmakex (list '(0 . "CIRCLE") (cons 10 C) (cons 40 R)))
        pts (slp:intersect tmp eB))
  (if pts
    (progn
      (setq k 0)
      (while (< (+ k 2) (length pts))
        (setq p  (list (nth k pts) (nth (+ k 1) pts) (nth (+ k 2) pts))
              v  (list (- (car p) (car C)) (- (cadr p) (cadr C)))
              lw (+ (* (car v) (car nf)) (* (cadr v) (cadr nf)))
              al (+ (* (car v) (car u)) (* (cadr v) (cadr u))))
        (if (>= lw (* -1e-3 R))
          (if (or (null best)
                  (if (= want 'R) (> al ba) (< al ba)))
            (setq best p ba al)))
        (setq k (+ k 3)))))
  best)

;; point where a ray from P hits the border; falls back to the
;; closest point on the border if the ray misses
(defun slp:border (P ang eB / cpB L far tmp pts best bd k Q)
  (setq cpB (vlax-curve-getClosestPointTo eB P)
        L   (max 1.0 (* 20.0 (distance P cpB)))
        far (list (+ (car P) (* L (cos ang))) (+ (cadr P) (* L (sin ang))) (caddr P))
        tmp (entmakex (list '(0 . "LINE") (cons 10 P) (cons 11 far)))
        pts (slp:intersect tmp eB)
        bd  1e99)
  (if pts
    (progn
      (setq k 0)
      (while (< (+ k 2) (length pts))
        (setq Q (list (nth k pts) (nth (+ k 1) pts) (nth (+ k 2) pts)))
        (if (< (distance P Q) bd) (setq bd (distance P Q) best Q))
        (setq k (+ k 3)))))
  (if best best cpB))

(defun slp:pl (lay vl / data v)
  (setq data (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") (cons 8 lay)
                   '(100 . "AcDbPolyline") (cons 90 (length vl)) '(70 . 0)
                   (cons 38 (caddr (caar vl)))))
  (foreach v vl
    (setq data (append data
                 (list (cons 10 (list (car (car v)) (cadr (car v))))
                       (cons 42 (cdr v))))))
  (entmake data))

;; Pair the endpoints in guide order, even if a selected curve is reversed.
(defun slp:ends (M E / a b p q)
  (setq a (vlax-curve-getStartPoint M) b (vlax-curve-getEndPoint M)
        p (vlax-curve-getStartPoint E) q (vlax-curve-getEndPoint E))
  (if (<= (+ (distance a p) (distance b q)) (+ (distance a q) (distance b p)))
    (list p q) (list q p)))

(defun slp:caps (M eA eB / a b)
  (setq a (slp:ends M eA) b (slp:ends M eB))
  (list (list (car a) (car b)) (list (cadr a) (cadr b))))

(defun slp:det (a b)
  (- (* (car a) (cadr b)) (* (cadr a) (car b))))

;; Where the start tangent meets the first connector (as a station).
(defun slp:start-station (M len cap / p u v w den frac)
  (setq p (vlax-curve-getStartPoint M) u (slp:mu M 0.0 len)
        v (slp:vec (car cap) (cadr cap)) w (slp:vec p (car cap))
        den (slp:det u v))
  (if (and (> (abs den) 1e-10)
           (setq frac (/ (slp:det w u) den)) (<= 0.0 frac 1.0))
    (/ (slp:det w v) den)
    0.0))

(defun slp:sweep (c a b sign / ang)
  (setq ang (* sign (- (slp:heading c b) (slp:heading c a))))
  (if (< ang 0.0) (+ ang (* 2.0 pi)) ang))

;; First hit along the arc, using the finite end connector, not its extension.
(defun slp:end-hit (cap c a b sign tol / p v w vv t0 h2 t1 t2 f q ang best sweep r)
  (setq p (car cap) v (slp:vec p (cadr cap)) w (slp:vec p c)
        vv (slp:dot v v) r (distance c a) sweep (slp:sweep c a b sign))
  (if (> vv (* tol tol))
    (progn
      (setq t0 (/ (slp:dot w v) vv)
            h2 (- (* r r) (/ (expt (slp:det w v) 2.0) vv)))
      (if (>= h2 0.0)
        (progn
          (setq t1 (sqrt (/ h2 vv)))
          (foreach f (list (- t0 t1) (+ t0 t1))
            (if (<= -1e-9 f (+ 1.0 1e-9))
              (progn
                (setq q (slp:step p v (max 0.0 (min 1.0 f)))
                      ang (slp:sweep c a q sign))
                (if (and (> (distance q a) tol)
                         (<= ang (+ sweep 1e-8)) (or (null best) (< ang t2)))
                  (setq best q t2 ang)))))))))
  best)

;; A cell stores (start end centre), plus the uncut end if clipped at a cap.
(defun slp:cells (M eB R closed sign side caps / len limit tol d start first dc c u nf a b cut uncut cells count done)
  (setq len (slp:len M)
        limit (if closed len (+ len (* 2.0 R)))
        tol (* R 1e-6)
        d (if caps (slp:start-station M len (car caps)) 0.0)
        start (slp:mp M d len) first start count 0)
  (while (and (not done) (< count 2000))
    (setq dc (slp:ctr M d len start R limit))
    (cond
      ((or (null dc) (and closed (>= dc len)))
       ;; A closed guide may never reach another full radius before the seam.
       ;; Only bridge the remainder when the endpoints are near the seam.
       (if (and closed cells (> (- len d) tol) (<= (- len d) (* 2.0 R))
                (> (distance start first) tol) (<= (distance start first) (* 2.0 R)))
         (setq cells (cons (list start first (slp:mid start first)) cells)))
       (setq done T))
      (T
       (setq c (slp:mp M dc len)
             u (slp:mu M dc len)
             nf (list (* sign (cadr u)) (* (- sign) (car u)))
             a (if (slp:out eB start side tol) (slp:cross c R eB u nf 'L) start)
             b (list (+ (car c) (* R (car u))) (+ (cadr c) (* R (cadr u))) (caddr c)))
       (if (and caps a (> (distance a b) tol))
         (setq cut (slp:end-hit (cadr caps) c a b sign tol)))
       (setq uncut (if cut b))
       (cond (cut (setq b cut done T))
             ((slp:out eB b side tol) (setq b (slp:cross c R eB u nf 'R))))
       (if (and a b (or cut (and (<= dc len)
                                  (> (slp:dot (slp:vec a b) u) (* 0.05 R)))))
         (progn
           (if (null cells) (setq first a))
           (setq cells (cons (list a b c uncut) cells) start b d dc count (1+ count)))
         (setq done T)))))
  (if (= count 2000) (princ "\nStopped at the 2000-cell limit."))
  (reverse cells))

(defun slp:on-cap (p cap tol / v w len)
  (setq v (slp:vec (car cap) (cadr cap)) w (slp:vec (car cap) p)
        len (distance (car cap) (cadr cap)))
  (and (> len tol) (<= (abs (slp:det v w)) (* tol len))
       (<= (- (* len tol)) (slp:dot v w) (* len (+ len tol)))))

;; Draw one editable polyline per cell; adjacent cells share their endpoint.
(defun slp:draw (cells eB lay R closed sign caps / tail cell a b c prev lastcell
                                          looped tol angle leg bulge count vertices endpoint q heading-end)
  (setq lastcell (last cells)
        looped (and closed (cadr cells)
                    (equal (caar cells) (cadr lastcell) (* R 1e-6)))
        prev (if looped (car lastcell))
        tail cells tol (* R 1e-8) count 0)
  (while tail
    (setq cell (car tail) a (car cell) b (cadr cell)
          ;; A clipped arc still uses the original chord to aim its leg.
          heading-end (if (cadddr cell) (cadddr cell) b)
          angle (slp:heading (if prev prev a) heading-end)
          leg (if (and caps (null prev) (slp:on-cap a (car caps) (* R 1e-6)))
                (cadr (car caps))
                (slp:border a (+ angle (* sign (/ pi 2.0))) eB))
          c (caddr cell))
    (setq bulge (if caps
                  (progn (setq q (/ (slp:sweep c a b sign) 4.0))
                         (* sign (/ (sin q) (cos q))))
                  (slp:bulge a b c sign))
          vertices (list (cons a bulge) (cons b 0.0)))
    (if (and leg (> (distance a leg) tol))
      (setq vertices (cons (cons leg 0.0) vertices)))
    (if (and caps (null (cdr tail)) (slp:on-cap b (cadr caps) (* R 1e-6))
             ;; The clipped arc replaces the facing-side part of the cap.
             ;; Close the remaining span to the border-side endpoint.
             (> (distance b (setq endpoint (cadr (cadr caps)))) tol))
      (setq vertices (append vertices (list (cons endpoint 0.0)))))
    (if (slp:pl lay vertices)
      (setq count (1+ count)))
    (setq prev a tail (cdr tail)))
  (if (and (not closed) (not caps))
    (progn
      (setq leg (slp:border b (+ (slp:heading a b) (* sign (/ pi 2.0))) eB))
      (if (and leg (> (distance b leg) tol))
        (slp:pl lay (list (cons leg 0.0) (cons b 0.0))))))
  count)

;; Only use the corner-aware path for straight, horizontal rectangles.
;; Preserve the general curve routine for other shapes.
(defun slp:rect-points (e / data p q u v pts i ok)
  (setq data (entget e))
  (if (and (= (cdr (assoc 0 data)) "LWPOLYLINE")
           (vlax-curve-isClosed e) (= (cdr (assoc 90 data)) 4)
           (not (vl-some '(lambda (x) (and (= (car x) 42) (/= (cdr x) 0.0))) data))
           (equal (cdr (assoc 210 data)) '(0.0 0.0 1.0) 1e-9))
    (progn
      (setq i 0 ok T)
      (repeat 4
        (setq pts (cons (vlax-curve-getPointAtParam e i) pts) i (1+ i)))
      (setq pts (reverse pts) i 0)
      (repeat 4
        (setq p (nth i pts) q (nth (rem (1+ i) 4) pts)
              u (slp:vec p q) v (slp:vec q (nth (rem (+ i 2) 4) pts)))
        (if (or (< (distance p q) 1e-9)
                (> (abs (slp:dot (slp:unit u) (slp:unit v))) 1e-8))
          (setq ok nil))
        (setq i (1+ i)))
      (if ok pts))))

;; Align the second rectangle by winding and edge direction, not its start vertex.
(defun slp:rect-align (a b / u i)
  (if (< (* (slp:det (slp:vec (car a) (cadr a)) (slp:vec (cadr a) (caddr a)))
            (slp:det (slp:vec (car b) (cadr b)) (slp:vec (cadr b) (caddr b)))) 0.0)
    (setq b (reverse b)))
  (setq u (slp:unit (slp:vec (car a) (cadr a))) i 0)
  (while (and (< i 4) (< (slp:dot u (slp:unit (slp:vec (car b) (cadr b)))) (- 1.0 1e-9)))
    (setq b (append (cdr b) (list (car b))) i (1+ i)))
  (if (< i 4) b))

;; Each side gets evenly spaced cells at most 2R wide. All four corners
;; are exact join points; the first cell of each side owns the corner leg.
(defun slp:rect-count (length radius / ratio n)
  (setq ratio (/ length radius 2.0))
  (if (> ratio 2000.0)
    2001
    (progn
      (setq n (max 1 (fix ratio)))
      (if (> (- ratio n) 1e-9) (1+ n) n))))

(defun slp:rect-layout (eA eB R / a b p q x y u s depth tol i ok guide
                                     g h n width j start finish leg bulge rows inward counts arc row)
  (if (and (setq a (slp:rect-points eA) b (slp:rect-points eB))
           (setq b (slp:rect-align a b)))
    (progn
      (setq u (slp:unit (slp:vec (car a) (cadr a)))
            s (slp:det u (slp:vec (car a) (car b))) depth (abs s)
            tol (max 1e-8 (* depth 1e-8)) i 0
            ok (and (> depth tol) (<= (abs (- (caddr (car a)) (caddr (car b)))) tol)))
      ;; Only accept a uniform inset/outset in the same plane.
      (repeat 4
        (setq p (nth i a) q (nth (rem (1+ i) 4) a)
              x (nth i b) y (nth (rem (1+ i) 4) b)
              u (slp:unit (slp:vec p q)))
        (if (or (> (abs (- (slp:det u (slp:vec p x)) s)) tol)
                (> (abs (- (slp:det u (slp:vec p y)) s)) tol))
          (setq ok nil))
        (setq i (1+ i)))
      (cond
        ((not ok) nil)
        ((> R (+ depth tol)) 'radius-too-large)
        (T
         (setq R (min R depth)
               guide (mapcar '(lambda (p x) (slp:step p (slp:vec p x) (/ R depth))) a b)
               bulge (if (minusp s) -1.0 1.0)
               inward (< (distance (car a) (cadr a)) (distance (car b) (cadr b)))
               counts (mapcar '(lambda (g h) (slp:rect-count (distance g h) R))
                               guide (append (cdr guide) (list (car guide)))))
         (if (> (apply '+ counts) 2000)
           'too-many
           (progn
             (setq i 0)
             (repeat 4
               (setq g (nth i guide) h (nth (rem (1+ i) 4) guide)
                     u (slp:unit (slp:vec g h)) n (nth i counts)
                     width (/ (distance g h) n) j 0)
               (repeat n
                 (setq start (if (= j 0) g (slp:step g u (* j width)))
                       finish (if (= j (1- n)) h (slp:step g u (* (1+ j) width))))
                 ;; A 90-degree arc stays inside the corner bisector.
                 (setq arc (if (and inward (or (= j 0) (= j (1- n))))
                             (* bulge (- (sqrt 2.0) 1.0)) bulge)
                       row (list (cons start arc) (cons finish 0.0))
                       leg (if (= j 0) (nth i b)
                             (slp:step start (list (- (cadr u)) (car u))
                                       (* bulge (- depth R)))))
                 (if (> (distance leg start) tol)
                   (setq row (cons (cons leg 0.0) row)))
                 (setq rows (cons row rows) j (1+ j)))
               (setq i (1+ i)))
             (reverse rows))))))))

(defun c:SLP (/ *error* doc undo selA selB eA eB lay R o1 o2 guide closed
                ref side p tangent near sign caps cells count rows row)
  (defun *error* (msg)
    (slp:del o1)
    (slp:del o2)
    (if undo (vl-catch-all-apply 'vla-endundomark (list doc)))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\nError: " msg)))
    (princ))

  (if (and (setq selA (slp:pick "\nClick the FACING line (side where semicircles touch): "))
           (setq selB (slp:pick "\nClick the BORDER line (other side): ")))
    (progn
      (setq eA (car selA) eB (car selB) lay (cdr (assoc 8 (entget eA)))
            closed (vlax-curve-isClosed eA))
      (cond
        ((eq eA eB) (princ "\nPick two different curves."))
        ((or (not (> (slp:len eA) 0.0)) (not (> (slp:len eB) 0.0)))
         (princ "\nBoth curves must have a nonzero length."))
        (T
         (initget 6)
         (setq R (getdist (strcat "\nSemicircle radius"
                                  (if *slp-r* (strcat " <" (rtos *slp-r*) ">") "") ": ")))
         (if (null R) (setq R *slp-r*))
         (if (null R)
           (princ "\nNo radius given.")
           (progn
             (setq *slp-r* R doc (vla-get-activedocument (vlax-get-acad-object)))
             (vla-startundomark doc)
             (setq undo T rows (if closed (slp:rect-layout eA eB R)))
             (cond
               ((eq rows 'too-many)
                (princ "\nThis radius would create more than 2000 slopes. Try a larger radius."))
               ((eq rows 'radius-too-large)
                (princ "\nThe radius exceeds the distance between the pond boundaries."))
               (rows
                (setq count 0)
                (foreach row rows
                  (if (slp:pl lay row) (setq count (1+ count))))
                (princ (strcat "\nCreated " (itoa count) " rectangular pond slopes.")))
               (T
                (setq o1 (slp:off (vlax-ename->vla-object eA) R)
                   o2 (slp:off (vlax-ename->vla-object eA) (- R)))
             (setq guide (cond ((and o1 o2) (if (<= (slp:avgd o1 eB) (slp:avgd o2 eB)) o1 o2))
                               (o1 o1) (o2 o2)))
             (if (or (null guide) (<= (slp:len guide) 0.0))
               (princ "\nOffset failed - check the radius and curves.")
               (progn
                 (setq ref (vlax-curve-getPointAtDist eA (/ (slp:len eA) 2.0))
                       side (if (minusp (slp:side eB ref)) -1.0 1.0)
                       ;; Sample just inside the guide rather than across a corner.
                       p (min (* R 0.1) (* (slp:len guide) 0.5))
                       tangent (slp:mu guide p (slp:len guide))
                       p (vlax-curve-getPointAtDist guide p)
                       near (vlax-curve-getClosestPointTo eA p)
                       sign (if (> (- (* (car tangent) (- (cadr near) (cadr p)))
                                      (* (cadr tangent) (- (car near) (car p)))) 0.0)
                              -1.0 1.0)
                       caps (if (and (not closed) (not (vlax-curve-isClosed eB)))
                              (slp:caps guide eA eB))
                       cells (slp:cells guide eB R (vlax-curve-isClosed guide) sign side caps))))
             ;; Delete both guides before creating the final geometry.
             (slp:del o1)
             (slp:del o2)
             (setq o1 nil o2 nil)
             (if cells
               (progn
                 (setq count (slp:draw cells eB lay R closed sign caps))
                 (princ (strcat "\nCreated " (itoa count) " of " (itoa (length cells)) " slopes.")))
               (princ "\nNo slopes could be made - check the curves and radius."))
               ))
             (vla-endundomark doc)
             (setq undo nil)))))))
  (princ))

(princ "\nSLP v3.5 loaded. Type SLP to run.")
(princ)
