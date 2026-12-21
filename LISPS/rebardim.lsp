;;; ==========================================================================
;;; SYSTEM      : Civil & Structural CAD Automation Suite
;;; MODULE      : LISPS/rebardim.lsp
;;; COMMAND     : REBARDIM (Aliases: RDIM4, RBDIM, BARCALL)
;;; DESCRIPTION : Automated 4-Circle Rebar "X-Spider" Detail Callout Generator
;;;               - Click 4 circular rebar dots in ANY order (works on dots
;;;                 inside rotated Rectangular Arrays, Blocks, Donuts, or Circles!)
;;;               - Automatically draws concentric white outer rings around all
;;;                 4 bars, sorts them cyclically, and draws 2 diagonal white
;;;                 X-lines trimmed cleanly at the outer rings
;;;               - Snaps a white Open-30 Leader arrow to the exact X-crossing,
;;;                 adds a horizontal dogleg landing, and places green rebar
;;;                 callout text (e.g. "T10-300") with auto-detected spacing
;;; COMPATIBILITY: AutoCAD 2018-2026, AutoCAD LT 2024+, GstarCAD, ZWCAD, BricsCAD
;;; ==========================================================================

(vl-load-com)

;; Persistent session settings tuned to JRK Staircase & Slab Detail Templates
(if (null *rbd:prefix*)     (setq *rbd:prefix*     "T10"))     ; Default bar size prefix (T10, T12, etc.)
(if (null *rbd:lastLabel*)  (setq *rbd:lastLabel*  "T10-300")) ; Fallback / last used label
(if (null *rbd:dimLayer*)   (setq *rbd:dimLayer*   "JRK-DIM")) ; White rings, X-lines & leader layer
(if (null *rbd:ringRatio*)  (setq *rbd:ringRatio*  1.42))      ; Outer ring radius / dot radius (~42% gap)
(if (null *rbd:txtHgtOv*)   (setq *rbd:txtHgtOv*   nil))       ; nil = Auto from active DimStyle (DIMTXT*DIMSCALE)

(defun c:rebardim ( / *error* oldCmd oldOs oldDyn undoOpen tempRings lastGroup
                      ;; --- internal helpers ---
                      rb:ensure-layer rb:xform-4x4 rb:mat-scale rb:extract-dot
                      rb:make-circle rb:make-line rb:make-leader rb:make-text
                      rb:sort-cyclic4 rb:detect-pitch
                      ;; --- workflow state ---
                      keepGoing dots ringRad curGroup kw rVal inStr
                      promptStr nsel dotInfo dup p c r
                      q0 q1 q2 q3 r0 r1 r2 r3 pX
                      u02 d02 a0 a2 u13 d13 a1 a3
                      effStyle effTxtH effTxtSty effTxtCol dimScl cannoVal avgR
                      pXUcs elbUcs elbWcs goRight dogLen landWcs
                      pitch sugLabel rawLbl finalLbl txtX txtY txtJust e )

  (setq oldCmd    (getvar "CMDECHO")
        oldOs     (getvar "OSMODE")
        oldDyn    (getvar "DYNMODE")
        undoOpen  nil
        tempRings nil
        lastGroup nil)
  (setvar "CMDECHO" 0)

  (defun *error* (msg)
    (if tempRings
      (foreach e tempRings
        (if (and e (entget e)) (entdel e))
      )
    )
    (if undoOpen
      (progn
        (if (boundp 'command-s)
          (vl-catch-all-apply '(lambda () (command-s "_.UNDO" "_End")))
          (vl-catch-all-apply '(lambda () (command "_.UNDO" "_End")))
        )
        (setq undoOpen nil)
      )
    )
    (if oldDyn (vl-catch-all-apply 'setvar (list "DYNMODE" oldDyn)))
    (if oldOs  (setvar "OSMODE" oldOs))
    (if oldCmd (setvar "CMDECHO" oldCmd))
    (if (and msg (not (member (strcase msg) '("CONSOLE BREAK" "FUNCTION CANCELLED" "QUIT / EXIT ABORT"))))
      (princ (strcat "\n[REBARDIM Error]: " msg))
    )
    (princ)
  )

  ;; =========================================================================
  ;; 1. NESTED ARRAY / BLOCK / DONUT / CIRCLE EXTRACTION & GEOMETRY HELPERS
  ;; =========================================================================

  (defun rb:ensure-layer (layName aci)
    (if (not (tblsearch "LAYER" layName))
      (entmake
        (list '(0 . "LAYER")
              '(100 . "AcDbSymbolTableRecord")
              '(100 . "AcDbLayerTableRecord")
              (cons 2 layName) '(70 . 0) (cons 62 aci) '(6 . "Continuous")))
    )
    layName
  )

  ;; Transforms a 3D point (x y z) by a 4x4 homogeneous row-major matrix from (nentselp)
  (defun rb:xform-4x4 (pt mat / x y z r0 r1 r2)
    (setq x  (float (car pt))
          y  (float (cadr pt))
          z  (if (caddr pt) (float (caddr pt)) 0.0)
          r0 (nth 0 mat)
          r1 (nth 1 mat)
          r2 (nth 2 mat))
    (list (+ (* (nth 0 r0) x) (* (nth 1 r0) y) (* (nth 2 r0) z) (nth 3 r0))
          (+ (* (nth 0 r1) x) (* (nth 1 r1) y) (* (nth 2 r1) z) (nth 3 r1))
          (+ (* (nth 0 r2) x) (* (nth 1 r2) y) (* (nth 2 r2) z) (nth 3 r2)))
  )

  ;; Extracts uniform XY scale factor from a 4x4 matrix
  (defun rb:mat-scale (mat / r0 r1 r2)
    (setq r0 (nth 0 mat)
          r1 (nth 1 mat)
          r2 (nth 2 mat))
    (sqrt (+ (* (nth 0 r0) (nth 0 r0))
             (* (nth 0 r1) (nth 0 r1))
             (* (nth 0 r2) (nth 0 r2))))
  )

  ;; Extracts exact WCS ((cx cy) rDot) from a (nentselp) pick on ANY rebar dot:
  ;; Supports Associative Rectangular Arrays, Blocks, Donuts (LWPOLYLINE), Circles & Arcs!
  (defun rb:extract-dot (nsel / _leaf-info ent ed typ pickWcs mat hasMat scl
                                minX maxX minY maxY
                                parents blkEnt blkName blkHdr sub subEd found)
    (if (and (listp nsel) (setq ent (car nsel)))
      (progn
        (setq ed      (entget ent)
              typ     (cdr (assoc 0 ed))
              pickWcs (trans (cadr nsel) 1 0)
              mat     (if (and (>= (length nsel) 3) (listp (nth 2 nsel))) (nth 2 nsel) nil)
              hasMat  (and mat (= (length mat) 4) (= (length (car mat)) 4))
              scl     (if hasMat (rb:mat-scale mat) 1.0))

        ;; Helper for a single leaf CIRCLE / ARC / LWPOLYLINE
        (defun _leaf-info (lEnt lEd / lTyp cPt lR el gW lXs lYs pr wP)
          (setq lTyp (cdr (assoc 0 lEd)))
          (cond
            ((or (= lTyp "CIRCLE") (= lTyp "ARC"))
             (setq cPt (cdr (assoc 10 lEd))
                   lR  (float (cdr (assoc 40 lEd))))
             (if hasMat
               (setq cPt (rb:xform-4x4 cPt mat)
                     lR  (* lR scl))
               (setq cPt (trans cPt lEnt 0))
             )
             (list (list (car cPt) (cadr cPt)) (max 1.0 lR)))

            ((= lTyp "LWPOLYLINE")
             (setq el  (if (assoc 38 lEd) (float (cdr (assoc 38 lEd))) 0.0)
                   gW  (if (assoc 43 lEd) (float (cdr (assoc 43 lEd)))
                         (if (assoc 40 lEd) (float (cdr (assoc 40 lEd))) 0.0))
                   lXs nil lYs nil)
             (foreach pr lEd
               (if (= (car pr) 10)
                 (progn
                   (setq wP (if hasMat
                              (rb:xform-4x4 (list (cadr pr) (caddr pr) el) mat)
                              (trans (list (cadr pr) (caddr pr) el) lEnt 0)))
                   (setq lXs (cons (car wP) lXs)
                         lYs (cons (cadr wP) lYs))
                 )
               )
             )
             (if (and lXs (>= (length lXs) 2))
               (progn
                 (setq minX (apply 'min lXs) maxX (apply 'max lXs)
                       minY (apply 'min lYs) maxY (apply 'max lYs)
                       lR   (* 0.5 (+ (max (- maxX minX) (- maxY minY)) (* gW scl))))
                 ;; Sanity check: reject long straight rebar polylines (>120mm) if accidentally clicked
                 (if (<= (max (- maxX minX) (- maxY minY)) (* 8.0 (max 5.0 (* gW scl) 15.0)))
                   (list (list (* 0.5 (+ minX maxX)) (* 0.5 (+ minY maxY))) (max 1.0 lR))
                   nil
                 )
               )
               nil
             ))
            (t nil)
          )
        )

        (setq found (_leaf-info ent ed))

        ;; Fallback if user hit a HATCH/SOLID inside a rebar-dot block or array item block:
        ;; inspect sibling CIRCLE/LWPOLYLINE inside innermost container block!
        (if (and (null found) (>= (length nsel) 4) (setq parents (nth 3 nsel)))
          (progn
            (setq blkEnt  (car parents)
                  blkName (cdr (assoc 2 (entget blkEnt))))
            (if (and blkName (setq blkHdr (tblobjname "BLOCK" blkName)))
              (progn
                (setq sub (entnext blkHdr))
                (while (and sub (null found)
                            (setq subEd (entget sub))
                            (/= (cdr (assoc 0 subEd)) "ENDBLK"))
                  (if (member (cdr (assoc 0 subEd)) '("CIRCLE" "LWPOLYLINE" "ARC"))
                    (setq found (_leaf-info sub subEd))
                  )
                  (setq sub (entnext sub))
                )
              )
            )
          )
        )
        found
      )
      nil
    )
  )

  ;; Entity builders (100% pure WCS DXF entmake)
  (defun rb:make-circle (cx cy rad layName)
    (if (entmake
          (list '(0 . "CIRCLE") '(100 . "AcDbEntity")
                (cons 8 layName) '(62 . 256)
                '(100 . "AcDbCircle") '(210 0.0 0.0 1.0)
                (list 10 (float cx) (float cy) 0.0)
                (cons 40 (float rad))))
      (entlast) nil
    )
  )

  (defun rb:make-line (p1 p2 layName)
    (if (entmake
          (list '(0 . "LINE") '(100 . "AcDbEntity")
                (cons 8 layName) '(62 . 256)
                '(100 . "AcDbLine")
                (list 10 (float (car p1)) (float (cadr p1)) 0.0)
                (list 11 (float (car p2)) (float (cadr p2)) 0.0)))
      (entlast) nil
    )
  )

  (defun rb:make-leader (pTip pElbow pLand layName dStyle)
    (if (entmake
          (list '(0 . "LEADER")
                '(100 . "AcDbEntity")
                (cons 8 layName)
                '(62 . 256)
                '(100 . "AcDbLeader")
                (cons 3 dStyle)
                '(71 . 1) ; Arrowhead ON
                '(72 . 0) ; Straight leader segments
                '(73 . 3) ; Standalone (no block/mtext hard-link offset bug)
                '(74 . 1)
                '(75 . 0) ; Explicit 3rd landing vertex = exact 3 grips!
                '(76 . 3)
                (list 10 (float (car pTip))   (float (cadr pTip))   0.0)
                (list 10 (float (car pElbow)) (float (cadr pElbow)) 0.0)
                (list 10 (float (car pLand))  (float (cadr pLand))  0.0)))
      (entlast) nil
    )
  )

  ;; Places single-line green callout TEXT with single bottom-left (or bottom-right) grip
  ;; vertically centered on the leader landing line (matching JRK Screenshot 1!)
  (defun rb:make-text (str x y txtH txtSty aciCol rightJust layName / elist)
    (setq elist
      (list '(0 . "TEXT")
            (cons 8 layName)
            (cons 62 aciCol)
            (list 10 (float x) (float y) 0.0)
            (cons 40 (float txtH))
            (cons 1 str)
            '(50 . 0.0)
            (cons 7 txtSty)))
    (if rightJust
      (setq elist
        (append elist
          (list '(72 . 2) ; Right-justified when leader pulls left
                (list 11 (float x) (float y) 0.0)
                '(73 . 0))))
    )
    (if (entmake elist) (entlast) nil)
  )

  ;; Sorts 4 dot records ((cx cy) ringRad) in cyclic CCW order around their centroid
  ;; so (Q0 <-> Q2) and (Q1 <-> Q3) ALWAYS form a true crossing "X"!
  (defun rb:sort-cyclic4 (dotList / mx my)
    (setq mx (/ (apply '+ (mapcar '(lambda (d) (caar d)) dotList)) 4.0)
          my (/ (apply '+ (mapcar '(lambda (d) (cadar d)) dotList)) 4.0))
    (vl-sort dotList
      '(lambda (a b)
         (< (atan (- (cadar a) my) (- (caar a) mx))
            (atan (- (cadar b) my) (- (caar b) mx)))
       )
    )
  )

  ;; Auto-detects standard rebar c/c pitch (100..400mm) from the 4 cyclic rebar centers
  (defun rb:detect-pitch (q0 q1 q2 q3 / dA dB raw rounded)
    (setq dA  (* 0.5 (+ (distance q0 q1) (distance q2 q3)))
          dB  (* 0.5 (+ (distance q1 q2) (distance q3 q0)))
          raw (max dA dB)
          rounded (* 5 (fix (+ (/ raw 5.0) 0.5))))
    (if (member rounded '(75 100 125 150 175 200 225 250 300 350 400 450))
      rounded
      nil
    )
  )

  ;; =========================================================================
  ;; 2. CONTINUOUS 4-CIRCLE REBAR CALLOUT WORKFLOW
  ;; =========================================================================
  (princ "\n================================================================")
  (princ "\n  REBARDIM - 4-Circle Rebar X-Spider Detail Callout Generator   ")
  (princ "\n================================================================")

  (setq keepGoing T)
  (while keepGoing
    (princ (strcat "\n  [Active] Bar Prefix = " *rbd:prefix*
                   " | Layer = " *rbd:dimLayer*
                   " | Ring Ratio = " (rtos *rbd:ringRatio* 2 2)
                   " | Last Label = " *rbd:lastLabel*))

    (setq dots      nil
          tempRings nil)

    ;; Pick Circle #1 (or Settings / Undo / Exit)
    (initget "Prefix Layer Ring TextH Undo")
    (setq nsel
      (nentselp "\nClick 1st of 4 circle rebars [Prefix/Layer/Ring/TextH/Undo] <Exit>: "))

    (cond
      ((null nsel)
       (setq keepGoing nil))

      ((= nsel "Prefix")
       (setq inStr (getstring (strcat "\n  Default rebar bar-size prefix (e.g. T10, T12, T16, R8) <"
                                      *rbd:prefix* ">: ")))
       (if (/= inStr "") (setq *rbd:prefix* (strcase inStr))))

      ((= nsel "Layer")
       (setq inStr (getstring (strcat "\n  Output detail layer <" *rbd:dimLayer* ">: ")))
       (if (/= inStr "") (setq *rbd:dimLayer* inStr)))

      ((= nsel "Ring")
       (setq rVal (getreal (strcat "\n  Outer white ring ratio vs rebar dot radius (e.g. 1.42) <"
                                   (rtos *rbd:ringRatio* 2 2) ">: ")))
       (if (and rVal (> rVal 1.0)) (setq *rbd:ringRatio* (float rVal))))

      ((= nsel "TextH")
       (setq rVal (getreal (strcat "\n  Callout text height override (0 = Auto from DimStyle) <"
                                   (if *rbd:txtHgtOv* (rtos *rbd:txtHgtOv* 2 1) "Auto") ">: ")))
       (if rVal (setq *rbd:txtHgtOv* (if (<= rVal 0.0) nil (float rVal)))))

      ((= nsel "Undo")
       (if lastGroup
         (progn
           (foreach e lastGroup
             (if (and e (entget e)) (entdel e))
           )
           (setq lastGroup nil)
           (princ "\n  -> Removed last 4-circle rebar callout detail."))
         (princ "\n  Nothing to undo in current session.")
       ))

      ;; Valid 1st entity pick -> collect all 4 rebar circles!
      ((listp nsel)
       (setq dotInfo (rb:extract-dot nsel))
       (if (null dotInfo)
         (princ "\n  Could not detect a circular rebar dot there. Click directly on a rebar circle/donut.")
         (progn
           (rb:ensure-layer *rbd:dimLayer* 7)
           (vl-catch-all-apply '(lambda () (command "_.UNDO" "_Begin")))
           (setq undoOpen T)

           ;; Store 1st dot & immediately draw its white outer ring for live visual feedback!
           (setq c       (car dotInfo)
                 r       (* *rbd:ringRatio* (cadr dotInfo))
                 dots    (list (list c r))
                 e       (rb:make-circle (car c) (cadr c) r *rbd:dimLayer*))
           (if e (setq tempRings (list e)))

           ;; Collect remaining dots 2, 3, 4 (also allows pressing Enter after 2 dots for 2-bar callout!)
           (while (and (< (length dots) 4) undoOpen)
             (setq promptStr
               (if (= (length dots) 2)
                 "\n  Click 3rd circle rebar (or press ENTER for 2-bar callout): "
                 (strcat "\n  Click " (itoa (1+ (length dots)))
                         (if (= (length dots) 1) "nd" "th") " of 4 circle rebars: ")))
             (setq nsel (nentselp promptStr))
             (cond
               ;; Allow 2-bar callout shortcut if user hits Enter after 2 dots
               ((and (null nsel) (= (length dots) 2))
                (setq undoOpen 'TWO_BAR_DONE))

               ((null nsel)
                ;; Cancelled before 2 or 4 dots -> clean up partial rings
                (foreach e tempRings (if (and e (entget e)) (entdel e)))
                (setq tempRings nil dots nil)
                (vl-catch-all-apply '(lambda () (command "_.UNDO" "_End")))
                (setq undoOpen nil)
                (princ "\n  Cancelled current callout."))

               ((listp nsel)
                (setq dotInfo (rb:extract-dot nsel))
                (if (null dotInfo)
                  (princ "\n  Not a circular rebar dot - please click directly on a rebar circle/donut.")
                  (progn
                    (setq c   (car dotInfo)
                          r   (* *rbd:ringRatio* (cadr dotInfo))
                          dup nil)
                    (foreach p dots
                      (if (< (distance c (car p)) (* 0.5 r))
                        (setq dup T)
                      )
                    )
                    (if dup
                      (princ "\n  That rebar dot is already selected - click a different rebar circle.")
                      (progn
                        (setq dots (append dots (list (list c r)))
                              e    (rb:make-circle (car c) (cadr c) r *rbd:dimLayer*))
                        (if e (setq tempRings (cons e tempRings)))
                      )
                    )
                  )
                ))
             )
           )

           ;; Proceed once we have 4 dots (or 2-bar shortcut)
           (if (or (= (length dots) 4) (= undoOpen 'TWO_BAR_DONE))
             (progn
               (setq undoOpen T
                     curGroup tempRings)

               (if (= (length dots) 4)
                 ;; --- 4-CIRCLE "X-SPIDER" DIAGONALS ---
                 (progn
                   (setq dots (rb:sort-cyclic4 dots)
                         q0   (car (nth 0 dots)) r0 (cadr (nth 0 dots))
                         q1   (car (nth 1 dots)) r1 (cadr (nth 1 dots))
                         q2   (car (nth 2 dots)) r2 (cadr (nth 2 dots))
                         q3   (car (nth 3 dots)) r3 (cadr (nth 3 dots))
                         d02  (distance q0 q2)
                         d13  (distance q1 q3))

                   ;; Trimmed Diagonal 1 (Q0 <-> Q2, stopping cleanly on outer white rings!)
                   (if (> d02 (+ r0 r2))
                     (progn
                       (setq u02 (list (/ (- (car q2) (car q0)) d02)
                                       (/ (- (cadr q2) (cadr q0)) d02))
                             a0  (list (+ (car q0) (* r0 (car u02)))
                                       (+ (cadr q0) (* r0 (cadr u02))))
                             a2  (list (- (car q2) (* r2 (car u02)))
                                       (- (cadr q2) (* r2 (cadr u02))))
                             e   (rb:make-line a0 a2 *rbd:dimLayer*))
                       (if e (setq curGroup (cons e curGroup)))
                     )
                   )

                   ;; Trimmed Diagonal 2 (Q1 <-> Q3, stopping cleanly on outer white rings!)
                   (if (> d13 (+ r1 r3))
                     (progn
                       (setq u13 (list (/ (- (car q3) (car q1)) d13)
                                       (/ (- (cadr q3) (cadr q1)) d13))
                             a1  (list (+ (car q1) (* r1 (car u13)))
                                       (+ (cadr q1) (* r1 (cadr u13))))
                             a3  (list (- (car q3) (* r3 (car u13)))
                                       (- (cadr q3) (* r3 (cadr u13))))
                             e   (rb:make-line a1 a3 *rbd:dimLayer*))
                       (if e (setq curGroup (cons e curGroup)))
                     )
                   )

                   ;; Exact X-intersection point Px where Leader Arrow snaps!
                   (setq pX (inters q0 q2 q1 q3 nil))
                   (if (null pX)
                     (setq pX (list (/ (+ (car q0) (car q1) (car q2) (car q3)) 4.0)
                                    (/ (+ (cadr q0) (cadr q1) (cadr q2) (cadr q3)) 4.0)))
                   )
                   (setq pitch (rb:detect-pitch q0 q1 q2 q3))
                 )

                 ;; --- 2-CIRCLE LINK ---
                 (progn
                   (setq q0  (car (nth 0 dots)) r0 (cadr (nth 0 dots))
                         q1  (car (nth 1 dots)) r1 (cadr (nth 1 dots))
                         d02 (distance q0 q1))
                   (if (> d02 (+ r0 r1))
                     (progn
                       (setq u02 (list (/ (- (car q1) (car q0)) d02)
                                       (/ (- (cadr q1) (cadr q0)) d02))
                             a0  (list (+ (car q0) (* r0 (car u02)))
                                       (+ (cadr q0) (* r0 (cadr u02))))
                             a2  (list (- (car q1) (* r1 (car u02)))
                                       (- (cadr q1) (* r1 (cadr u02))))
                             e   (rb:make-line a0 a2 *rbd:dimLayer*))
                       (if e (setq curGroup (cons e curGroup)))
                     )
                   )
                   (setq pX    (list (* 0.5 (+ (car q0) (car q1)))
                                     (* 0.5 (+ (cadr q0) (cadr q1))))
                         pitch (* 5 (fix (+ (/ d02 5.0) 0.5))))
                   (if (not (member pitch '(75 100 125 150 175 200 225 250 300 350 400 450)))
                     (setq pitch nil)
                   )
                 )
               )

               ;; Read active DimStyle metrics so arrow & green text scale automatically to drawing!
               (setq effStyle (getvar "DIMSTYLE")
                     dimScl   (float (getvar "DIMSCALE"))
                     cannoVal (vl-catch-all-apply 'getvar '("CANNOSCALEVALUE"))
                     avgR     (/ (apply '+ (mapcar 'cadr dots)) (float (length dots))))
               (if (<= dimScl 0.0)
                 (setq dimScl
                   (if (and (not (vl-catch-all-error-p cannoVal))
                            (numberp cannoVal)
                            (> cannoVal 0.0))
                     (/ 1.0 (float cannoVal))
                     1.0
                   )
                 )
               )
               (setq effTxtH   (if *rbd:txtHgtOv*
                                 *rbd:txtHgtOv*
                                 (max (* 2.2 avgR)
                                      (* (float (getvar "DIMTXT")) dimScl)))
                     effTxtSty (if (and (getvar "DIMTXSTY") (tblsearch "STYLE" (getvar "DIMTXSTY")))
                                 (getvar "DIMTXSTY")
                                 (getvar "TEXTSTYLE"))
                     effTxtCol (getvar "DIMCLRT"))
               ;; Default text color to Green (ACI 3) matching JRK "T10-300" if DimStyle text is ByBlock/ByLayer
               (if (or (null effTxtCol) (= effTxtCol 0) (= effTxtCol 256))
                 (setq effTxtCol 3)
               )

               ;; Prompt user for Leader Elbow Point (rubber-band anchored at X-crossing pX!)
               (setq pXUcs  (trans (list (car pX) (cadr pX) 0.0) 0 1)
                     elbUcs (getpoint pXUcs "\n  Pick leader elbow / label position: "))

               (if (null elbUcs)
                 (progn
                   ;; User cancelled at leader placement -> remove rings & X-lines cleanly
                   (foreach e curGroup (if (and e (entget e)) (entdel e)))
                   (setq tempRings nil)
                   (vl-catch-all-apply '(lambda () (command "_.UNDO" "_End")))
                   (setq undoOpen nil)
                   (princ "\n  Callout cancelled.")
                 )
                 (progn
                   (setq elbWcs  (trans elbUcs 1 0)
                         goRight (>= (car elbWcs) (car pX))
                         dogLen  (* 1.15 effTxtH)
                         landWcs (list (+ (car elbWcs) (if goRight dogLen (- dogLen)))
                                       (cadr elbWcs)
                                       0.0))

                   ;; Auto-suggest rebar label (e.g. "T10-300") from measured dot pitch!
                   (setq sugLabel
                     (if pitch
                       (strcat *rbd:prefix* "-" (itoa pitch))
                       *rbd:lastLabel*
                     )
                   )

                   ;; Temporarily disable DYNMODE so Spacebar works cleanly inside (getstring T ...)
                   (if oldDyn (vl-catch-all-apply 'setvar (list "DYNMODE" 0)))
                   (setq rawLbl (getstring T (strcat "\n  Enter rebar callout label <" sugLabel ">: ")))
                   (if oldDyn (vl-catch-all-apply 'setvar (list "DYNMODE" oldDyn)))

                   (setq finalLbl (if (= (vl-string-trim " \t" rawLbl) "")
                                    sugLabel
                                    (vl-string-trim " \t" rawLbl))
                         *rbd:lastLabel* finalLbl)

                   ;; Create 3-grip Open-30 Leader + vertically centered Green Callout Text
                   (setvar "OSMODE" 0)
                   (setq e (rb:make-leader pX elbWcs landWcs *rbd:dimLayer* effStyle))
                   (if e (setq curGroup (cons e curGroup)))

                   (setq txtX (+ (car landWcs) (if goRight (* 0.22 effTxtH) (- (* 0.22 effTxtH))))
                         txtY (- (cadr landWcs) (* 0.50 effTxtH))
                         e    (rb:make-text finalLbl txtX txtY effTxtH effTxtSty effTxtCol (not goRight) *rbd:dimLayer*))
                   (if e (setq curGroup (cons e curGroup)))

                   (setvar "OSMODE" oldOs)
                   (setq tempRings nil
                         lastGroup curGroup)
                   (vl-catch-all-apply '(lambda () (command "_.UNDO" "_End")))
                   (setq undoOpen nil)

                   (princ (strcat "\n  -> Created " (itoa (length dots)) "-bar X-spider callout \""
                                  finalLbl "\" on \"" *rbd:dimLayer* "\"."))
                 )
               )
             )
           )
         )
       ))
    )
  )

  (if oldDyn (vl-catch-all-apply 'setvar (list "DYNMODE" oldDyn)))
  (setvar "OSMODE" oldOs)
  (setvar "CMDECHO" oldCmd)
  (princ)
)

;; Quick structural detailing aliases
(defun c:rdim4   () (c:rebardim))
(defun c:rbdim   () (c:rebardim))
(defun c:barcall () (c:rebardim))

(princ)
