;;; ==========================================================================
;;; SYSTEM      : Civil & Structural CAD Automation Suite
;;; MODULE      : LISPS/setout.lsp
;;; COMMAND     : SETOUT (Aliases: AUTOSETOUT, COLSET, GRIDDIM)
;;; DESCRIPTION : Automated Structural Column / Pile Setting-Out Dimensioner
;;;               - Click Grid object (loose LINE/LWPOLYLINE or nested GRID
;;;                 Block Reference like "GRID" on "JRK-DIM-GRID")
;;;               - Click Column object (LWPOLYLINE, CIRCLE, or INSERT on
;;;                 "JRK-COLUMN")
;;;               - Auto-extracts true structural gridlines (including inside
;;;                 nested blocks, rejecting breaklines, bubbles & header boxes)
;;;               - Auto-finds exact geometric center ("center of the middle")
;;;                 of every column via Shoelace centroid + optionally stamps
;;;                 center '+' crosshair if missing
;;;               - Auto-detects enclosing pilecap/footing polygons so setting-
;;;                 out Rotated Dimensions sit cleanly outside pilecaps
;;;               - Auto-places X & Y Rotated Dimensions on "JRK-DIM" using
;;;                 "JRK SC-100" (or active DimStyle), skipping 0-offset axes
;;;               - Smart XDATA refresh: re-running SETOUT cleanly updates old
;;;                 setting-out dimensions without duplicates
;;; COMPATIBILITY: AutoCAD 2018-2026, AutoCAD LT 2024+, GstarCAD, ZWCAD, BricsCAD
;;; ==========================================================================

(vl-load-com)

(if (not (tblsearch "APPID" "JRK_SETOUT"))
  (regapp "JRK_SETOUT")
)

;; Persistent session defaults across runs
(if (null *setout:dimLayer*)  (setq *setout:dimLayer*  "JRK-DIM"))
(if (null *setout:zeroTol*)   (setq *setout:zeroTol*   nil))     ; nil = Auto (1.0mm or 0.001m)
(if (null *setout:dimGap*)    (setq *setout:dimGap*    nil))     ; nil = Auto from DimStyle arrow size
(if (null *setout:maxSearch*) (setq *setout:maxSearch* nil))     ; nil = Auto (12000mm or 12m)
(if (null *setout:crosshair*) (setq *setout:crosshair* "Auto"))  ; "Auto" | "Yes" | "No"
(if (null *setout:avoidCap*)  (setq *setout:avoidCap*  "Yes"))   ; "Yes" | "No"
(if (null *setout:dimStyle*)  (setq *setout:dimStyle*  "AUTO"))  ; "AUTO" prefers JRK SC-100 or active

(defun c:setout ( / *error* oldCmd oldOs oldDimStyle undoStarted curTab
                    ;; --- internal helpers ---
                    so:esc-filter so:ensure-layer so:resolve-dimstyle so:eff-arrow-size
                    so:eff-linetype so:xform-pt so:compose-mat so:poly-collinear-ends so:collect-block-segs
                    so:collect-grid-axes so:get-col-info so:collect-pilecaps
                    so:collect-short-line-mids so:has-crosshair-p so:draw-crosshair
                    so:attach-xdata so:clear-old-dims so:make-rot-dim so:dot so:norm-angle-pi
                    ;; --- workflow variables ---
                    doneGrid kw gridSel gridEnt gridEd gridLayer
                    colSel colEnt colEd colLayer escColLay escGridLay
                    ssCols ssAllGrids i ent info cols medCol unitScale
                    effZeroTol effMaxSearch effDimStyle effArr effDimGap
                    gridAxes hGrids vGrids primaryAng uxH uyH uxV uyV
                    pilecaps shortMids envMinX envMinY envMaxX envMaxY pc
                    envCorners envDropV envDropH midX midY
                    col cPt cx cy cMinX cMinY cMaxX cMaxY cHandle
                    bestV bestDistV bestFootV bestH bestDistH bestFootH
                    g p1 ux uy nx ny sDist proj segLen
                    ptA ptB dimPt halfW halfH
                    cntCols cntDimX cntDimY cntOnGrid cntOrphan cntCross
                    inStr rVal )

  (setq oldCmd      (getvar "CMDECHO")
        oldOs       (getvar "OSMODE")
        oldDimStyle (getvar "DIMSTYLE")
        curTab      (getvar "CTAB")
        undoStarted nil)
  (setvar "CMDECHO" 0)

  (defun *error* (msg)
    (if (and oldDimStyle (/= (strcase (getvar "DIMSTYLE")) (strcase oldDimStyle)))
      (vl-catch-all-apply '(lambda ()
        (if (boundp 'command-s)
          (command-s "_.-DIMSTYLE" "_Restore" oldDimStyle)
          (command "_.-DIMSTYLE" "_Restore" oldDimStyle))))
    )
    (if undoStarted
      (progn
        (if (boundp 'command-s)
          (vl-catch-all-apply '(lambda () (command-s "_.UNDO" "_End")))
          (vl-catch-all-apply '(lambda () (command "_.UNDO" "_End")))
        )
        (setq undoStarted nil)
      )
    )
    (if oldOs  (setvar "OSMODE" oldOs))
    (if oldCmd (setvar "CMDECHO" oldCmd))
    (if (and msg (not (member (strcase msg) '("CONSOLE BREAK" "FUNCTION CANCELLED" "QUIT / EXIT ABORT"))))
      (princ (strcat "\n[SETOUT Error]: " msg))
    )
    (princ)
  )

  ;; =========================================================================
  ;; 1. CORE GEOMETRIC & DXF HELPERS
  ;; =========================================================================

  (defun so:esc-filter (str / idx ch out)
    (if (boundp 'jrk:esc-filter)
      (jrk:esc-filter str)
      (progn
        (setq out "" idx 1)
        (if str
          (while (<= idx (strlen str))
            (setq ch (substr str idx 1))
            (if (member ch '("`" "*" "?" "#" "@" "." "~" "[" "]" ","))
              (setq out (strcat out "`" ch))
              (setq out (strcat out ch))
            )
            (setq idx (1+ idx))
          )
        )
        out
      )
    )
  )

  (defun so:ensure-layer (layName aci)
    (if (not (tblsearch "LAYER" layName))
      (entmake
        (list
          '(0 . "LAYER")
          '(100 . "AcDbSymbolTableRecord")
          '(100 . "AcDbLayerTableRecord")
          (cons 2 layName)
          '(70 . 0)
          (cons 62 aci)
          '(6 . "Continuous")
        )
      )
    )
    layName
  )

  ;; Auto-resolves DimStyle: keeps user's active DimStyle unless active is "Standard"/"ISO-25"
  ;; and a "JRK*" style (e.g. "JRK SC-100") exists in the drawing
  (defun so:resolve-dimstyle ( / act rec nm foundJrk )
    (if (and (/= (strcase *setout:dimStyle*) "AUTO")
             (tblsearch "DIMSTYLE" *setout:dimStyle*))
      *setout:dimStyle*
      (progn
        (setq act (getvar "DIMSTYLE"))
        (if (not (member (strcase act) '("STANDARD" "ISO-25" "ANNOTATIVE")))
          act
          (progn
            (if (tblsearch "DIMSTYLE" "JRK SC-100")
              "JRK SC-100"
              (progn
                (setq rec (tblnext "DIMSTYLE" T) foundJrk nil)
                (while (and rec (null foundJrk))
                  (setq nm (cdr (assoc 2 rec)))
                  (if (wcmatch (strcase nm) "JRK*")
                    (setq foundJrk nm)
                  )
                  (setq rec (tblnext "DIMSTYLE"))
                )
                (if foundJrk foundJrk act)
              )
            )
          )
        )
      )
    )
  )

  ;; Reads effective arrow size (DIMASZ * DIMSCALE) from target DimStyle table record
  (defun so:eff-arrow-size (dStyle / rec asz scl)
    (setq rec (tblsearch "DIMSTYLE" dStyle))
    (if rec
      (setq asz (if (cdr (assoc 41 rec)) (cdr (assoc 41 rec)) (getvar "DIMASZ"))
            scl (if (and (cdr (assoc 40 rec)) (> (cdr (assoc 40 rec)) 0.0))
                  (cdr (assoc 40 rec))
                  (max 1.0 (getvar "DIMSCALE"))))
      (setq asz (getvar "DIMASZ")
            scl (max 1.0 (getvar "DIMSCALE")))
    )
    (* (max 0.1 (float asz)) (float scl))
  )

  ;; Resolves effective linetype of an entity (accounting for ByLayer & ByBlock)
  (defun so:eff-linetype (ed parentLtype parentLay / lt lay layRec)
    (setq lt  (cdr (assoc 6 ed))
          lay (cdr (assoc 8 ed)))
    (if (and (= lay "0") parentLay) (setq lay parentLay))
    (cond
      ((and lt (not (member (strcase lt) '("BYLAYER" "BYBLOCK")))) (strcase lt))
      ((and lt (= (strcase lt) "BYBLOCK") parentLtype) (strcase parentLtype))
      (t
       (setq layRec (if lay (tblsearch "LAYER" lay) nil))
       (if (and layRec (cdr (assoc 6 layRec)))
         (strcase (cdr (assoc 6 layRec)))
         "CONTINUOUS"
       )
      )
    )
  )

  ;; 2D dot product
  (defun so:dot (ax ay bx by) (+ (* ax bx) (* ay by)))

  ;; Normalizes angle into [0, pi)
  (defun so:norm-angle-pi (ang / a)
    (setq a (rem (float ang) pi))
    (if (< a 0.0) (setq a (+ a pi)))
    (if (>= a (- pi 1e-9)) (setq a 0.0))
    a
  )

  ;; Applies a 2D affine matrix ((m00 m01 tx) (m10 m11 ty)) to point (x y)
  (defun so:xform-pt (pt mat / x y r0 r1)
    (setq x  (float (car pt))
          y  (float (cadr pt))
          r0 (car mat)
          r1 (cadr mat))
    (list (+ (* (car r0) x) (* (cadr r0) y) (caddr r0))
          (+ (* (car r1) x) (* (cadr r1) y) (caddr r1)))
  )

  ;; Composes parent matrix M_p with child INSERT transform (bx by sx sy rot ix iy)
  (defun so:compose-mat (mp bx by sx sy rot ix iy / c s a00 a01 a10 a11 tx ty p0 p1)
    (setq c   (cos rot)
          s   (sin rot)
          a00 (* sx c)
          a01 (* (- sy) s)
          a10 (* sx s)
          a11 (* sy c)
          tx  (- ix (+ (* a00 bx) (* a01 by)))
          ty  (- iy (+ (* a10 bx) (* a11 by)))
          p0  (car mp)
          p1  (cadr mp))
    (list
      (list (+ (* (car p0) a00) (* (cadr p0) a10))
            (+ (* (car p0) a01) (* (cadr p0) a11))
            (+ (* (car p0) tx)  (* (cadr p0) ty)  (caddr p0)))
      (list (+ (* (car p1) a00) (* (cadr p1) a10))
            (+ (* (car p1) a01) (* (cadr p1) a11))
            (+ (* (car p1) tx)  (* (cadr p1) ty)  (caddr p1)))
    )
  )

  ;; Checks if an open LWPOLYLINE is a single straight collinear line (rejects closed boxes & zig-zag breaklines!)
  ;; Returns (list pStart pEnd) in local 2D or nil
  (defun so:poly-collinear-ends (ed / flag pts hasBulge pair p1 p2 dx dy len nx ny ok p dev)
    (setq flag (if (assoc 70 ed) (cdr (assoc 70 ed)) 0))
    (if (= (logand flag 1) 1)
      nil ; Closed polyline = frame/box, NEVER a gridline
      (progn
        (setq pts nil hasBulge nil)
        (foreach pair ed
          (cond
            ((= (car pair) 10)
             (setq pts (cons (list (cadr pair) (caddr pair)) pts)))
            ((and (= (car pair) 42) (> (abs (cdr pair)) 1e-4))
             (setq hasBulge T))
          )
        )
        (setq pts (reverse pts))
        (if (or hasBulge (< (length pts) 2))
          nil
          (progn
            (setq p1  (car pts)
                  p2  (last pts)
                  dx  (- (car p2) (car p1))
                  dy  (- (cadr p2) (cadr p1))
                  len (sqrt (+ (* dx dx) (* dy dy))))
            (if (<= len 1e-6)
              nil
              (progn
                (setq nx (- (/ dy len))
                      ny (/ dx len)
                      ok T)
                ;; Verify all intermediate vertices lie strictly on the line (rejects breaklines ----/\----)
                (foreach p (cdr pts)
                  (setq dev (abs (so:dot (- (car p) (car p1)) (- (cadr p) (cadr p1)) nx ny)))
                  (if (> dev (* 0.002 len))
                    (setq ok nil)
                  )
                )
                (if ok (list p1 p2) nil)
              )
            )
          )
        )
      )
    )
  )

  ;; Recursively extracts straight segments from inside a BLOCK definition
  ;; Returns list of (p1Wcs p2Wcs effLtype)
  (defun so:collect-block-segs (bname mat parentLtype parentLay depth
                                / blkHdr hdrEd basePt bx by sub subEd typ ends lt
                                  subName sx sy rot insPt childMat out)
    (setq out nil)
    (if (and (<= depth 5) (setq blkHdr (tblobjname "BLOCK" bname)))
      (progn
        (setq hdrEd  (entget blkHdr)
              basePt (if (assoc 10 hdrEd) (cdr (assoc 10 hdrEd)) '(0.0 0.0 0.0))
              bx     (float (car basePt))
              by     (float (cadr basePt))
              mat    (so:compose-mat mat bx by 1.0 1.0 0.0 0.0 0.0)
              sub    (entnext blkHdr))
        (while (and sub (setq subEd (entget sub)) (/= (cdr (assoc 0 subEd)) "ENDBLK"))
          (setq typ (cdr (assoc 0 subEd)))
          (cond
            ((= typ "LINE")
             (setq lt  (so:eff-linetype subEd parentLtype parentLay)
                   out (cons (list (so:xform-pt (cdr (assoc 10 subEd)) mat)
                                   (so:xform-pt (cdr (assoc 11 subEd)) mat)
                                   lt)
                             out)))
            ((= typ "LWPOLYLINE")
             (if (setq ends (so:poly-collinear-ends subEd))
               (setq lt  (so:eff-linetype subEd parentLtype parentLay)
                     out (cons (list (so:xform-pt (car ends) mat)
                                     (so:xform-pt (cadr ends) mat)
                                     lt)
                               out))
             ))
            ((= typ "INSERT")
             (setq subName  (cdr (assoc 2 subEd))
                   insPt    (cdr (assoc 10 subEd))
                   sx       (if (assoc 41 subEd) (float (cdr (assoc 41 subEd))) 1.0)
                   sy       (if (assoc 42 subEd) (float (cdr (assoc 42 subEd))) 1.0)
                   rot      (if (assoc 50 subEd) (float (cdr (assoc 50 subEd))) 0.0)
                   lt       (so:eff-linetype subEd parentLtype parentLay)
                   childMat (so:compose-mat mat 0.0 0.0 sx sy rot (car insPt) (cadr insPt))
                   out      (append (so:collect-block-segs subName childMat lt
                                      (if (= (cdr (assoc 8 subEd)) "0") parentLay (cdr (assoc 8 subEd)))
                                      (1+ depth))
                                    out)))
          )
          (setq sub (entnext sub))
        )
      )
    )
    out
  )

  ;; Extracts, filters, and merges true structural gridlines from selection set ssGrids
  ;; Returns list of clean grid axes: (p1 p2 ux uy nx ny len angPi)
  (defun so:collect-grid-axes (ssGrids uScale / rawSegs fromBlock i ent ed typ
                                                p1 p2 elev ends lt bname insWcs sx sy rot initMat
                                                maxLen minLen longSegs dashedSegs useSegs
                                                axes seg dx dy len ang ux uy nx ny
                                                merged newAxes ax dPerp t1 t2 a1 a2 tMin tMax)
    (setq rawSegs nil fromBlock nil i 0)
    (while (< i (sslength ssGrids))
      (setq ent (ssname ssGrids i)
            ed  (entget ent)
            typ (cdr (assoc 0 ed)))
      (cond
        ((= typ "LINE")
         ;; Top-level LINE endpoints (10, 11) are natively in WCS
         (setq p1 (cdr (assoc 10 ed))
               p2 (cdr (assoc 11 ed))
               lt (so:eff-linetype ed nil nil)
               rawSegs (cons (list (list (car p1) (cadr p1))
                                   (list (car p2) (cadr p2))
                                   lt)
                             rawSegs)))
        ((= typ "LWPOLYLINE")
         (if (setq ends (so:poly-collinear-ends ed))
           (setq elev (if (assoc 38 ed) (cdr (assoc 38 ed)) 0.0)
                 p1   (trans (list (caar ends) (cadar ends) elev) ent 0)
                 p2   (trans (list (caadr ends) (cadadr ends) elev) ent 0)
                 lt   (so:eff-linetype ed nil nil)
                 rawSegs (cons (list (list (car p1) (cadr p1))
                                     (list (car p2) (cadr p2))
                                     lt)
                               rawSegs))
         ))
        ((= typ "INSERT")
         (setq fromBlock T
               bname     (cdr (assoc 2 ed))
               insWcs    (trans (cdr (assoc 10 ed)) ent 0)
               sx        (if (assoc 41 ed) (float (cdr (assoc 41 ed))) 1.0)
               sy        (if (assoc 42 ed) (float (cdr (assoc 42 ed))) 1.0)
               rot       (if (assoc 50 ed) (float (cdr (assoc 50 ed))) 0.0)
               lt        (so:eff-linetype ed nil nil)
               initMat   (so:compose-mat '((1.0 0.0 0.0) (0.0 1.0 0.0))
                                         0.0 0.0 sx sy rot (car insWcs) (cadr insWcs))
               rawSegs   (append (so:collect-block-segs bname initMat lt (cdr (assoc 8 ed)) 1)
                                 rawSegs)))
      )
      (setq i (1+ i))
    )

    ;; Stage A: Reject short tick marks, bubble tails, crosshairs & breakline teeth
    (setq maxLen 0.0)
    (foreach seg rawSegs
      (setq p1  (car seg) p2 (cadr seg)
            len (distance p1 p2))
      (if (> len maxLen) (setq maxLen len))
    )
    (setq minLen (max (* 1200.0 uScale) (* 0.16 maxLen))
          longSegs nil
          dashedSegs nil)
    (foreach seg rawSegs
      (setq len (distance (car seg) (cadr seg)))
      (if (>= len minLen)
        (progn
          (setq longSegs (cons seg longSegs))
          (if (/= (caddr seg) "CONTINUOUS")
            (setq dashedSegs (cons seg dashedSegs))
          )
        )
      )
    )

    ;; Stage B: Inside multi-element GRID blocks (like JRK's "GRID" block),
    ;; prefer dashed/centerline linetypes so continuous title strips & breaklines are ignored!
    (setq useSegs
      (if (and fromBlock (>= (length dashedSegs) 2))
        dashedSegs
        longSegs
      )
    )

    ;; Stage C: Normalize orientation & merge collinear overlapping grid segments
    (setq axes nil)
    (foreach seg useSegs
      (setq p1  (car seg)
            p2  (cadr seg)
            dx  (- (car p2) (car p1))
            dy  (- (cadr p2) (cadr p1))
            len (sqrt (+ (* dx dx) (* dy dy))))
      (if (> len 1e-4)
        (progn
          (setq ang (so:norm-angle-pi (atan dy dx))
                ux  (cos ang)
                uy  (sin ang)
                nx  (- uy)
                ny  ux
                t1  (so:dot (car p1) (cadr p1) ux uy)
                t2  (so:dot (car p2) (cadr p2) ux uy))
          (if (> t1 t2)
            (setq p1 (cadr seg) p2 (car seg)
                  a1 t1 t1 t2 t2 a1)
          )
          ;; Check if collinear with an existing axis
          (setq merged nil newAxes nil)
          (foreach ax axes
            (if (and (not merged)
                     (or (< (abs (- ang (nth 7 ax))) 0.015)
                         (> (abs (- ang (nth 7 ax))) (- pi 0.015)))
                     (< (abs (so:dot (- (car p1) (caar ax))
                                     (- (cadr p1) (cadar ax))
                                     (nth 4 ax) (nth 5 ax)))
                        (* 2.0 uScale)))
              (progn
                ;; Check if intervals overlap or are within 500mm gap
                (setq a1 (so:dot (caar ax)  (cadar ax)  (nth 2 ax) (nth 3 ax))
                      a2 (so:dot (caadr ax) (cadadr ax) (nth 2 ax) (nth 3 ax)))
                (if (and (<= (min t1 t2) (+ (max a1 a2) (* 500.0 uScale)))
                         (>= (max t1 t2) (- (min a1 a2) (* 500.0 uScale))))
                  (progn
                    (setq tMin (min t1 t2 a1 a2)
                          tMax (max t1 t2 a1 a2)
                          p1   (list (+ (caar ax) (* (- tMin a1) (nth 2 ax)))
                                     (+ (cadar ax) (* (- tMin a1) (nth 3 ax))))
                          p2   (list (+ (caar ax) (* (- tMax a1) (nth 2 ax)))
                                     (+ (cadar ax) (* (- tMax a1) (nth 3 ax))))
                          newAxes (cons (list p1 p2 (nth 2 ax) (nth 3 ax)
                                              (nth 4 ax) (nth 5 ax)
                                              (- tMax tMin) (nth 7 ax))
                                        newAxes)
                          merged T)
                  )
                  (setq newAxes (cons ax newAxes))
                )
              )
              (setq newAxes (cons ax newAxes))
            )
          )
          (if merged
            (setq axes newAxes)
            (setq axes (cons (list p1 p2 ux uy nx ny (- t2 t1) ang) axes))
          )
        )
      )
    )
    axes
  )

  ;; Extracts Column exact geometric center ("center of the middle") + WCS bbox + handle
  ;; Returns (list (cx cy) (minX minY) (maxX maxY) handle ent) or nil
  (defun so:get-col-info (ent / ed typ handle pts pair elev wcsPts n i p1 p2
                                cross aSum cxSum cySum cx cy xs ys minX minY maxX maxY
                                cen r vla pMin pMax)
    (setq ed     (entget ent)
          typ    (cdr (assoc 0 ed))
          handle (cdr (assoc 5 ed)))
    (cond
      ((= typ "LWPOLYLINE")
       (setq elev (if (assoc 38 ed) (cdr (assoc 38 ed)) 0.0)
             pts  nil)
       (foreach pair ed
         (if (= (car pair) 10)
           (setq pts (cons (trans (list (cadr pair) (caddr pair) elev) ent 0) pts))
         )
       )
       (setq wcsPts (reverse pts)
             n      (length wcsPts))
       (if (>= n 3)
         (progn
           (setq xs   (mapcar 'car  wcsPts)
                 ys   (mapcar 'cadr wcsPts)
                 minX (apply 'min xs) maxX (apply 'max xs)
                 minY (apply 'min ys) maxY (apply 'max ys))
           (if (and (> (- maxX minX) 1e-4) (> (- maxY minY) 1e-4))
             (progn
               ;; True Shoelace Area Centroid (immune to duplicate closing vertices!)
               (setq aSum 0.0 cxSum 0.0 cySum 0.0 i 0)
               (while (< i n)
                 (setq p1    (nth i wcsPts)
                       p2    (nth (rem (1+ i) n) wcsPts)
                       cross (- (* (car p1) (cadr p2)) (* (car p2) (cadr p1)))
                       aSum  (+ aSum cross)
                       cxSum (+ cxSum (* (+ (car p1) (car p2)) cross))
                       cySum (+ cySum (* (+ (cadr p1) (cadr p2)) cross))
                       i     (1+ i))
               )
               (if (> (abs aSum) 1e-6)
                 (setq cx (/ cxSum (* 3.0 aSum))
                       cy (/ cySum (* 3.0 aSum)))
                 (setq cx (/ (+ minX maxX) 2.0)
                       cy (/ (+ minY maxY) 2.0))
               )
               (list (list cx cy) (list minX minY) (list maxX maxY) handle ent)
             )
           )
         )
       ))

      ((= typ "CIRCLE")
       (setq cen (trans (cdr (assoc 10 ed)) ent 0)
             r   (float (cdr (assoc 40 ed)))
             cx  (car cen)
             cy  (cadr cen))
       (if (> r 1e-4)
         (list (list cx cy) (list (- cx r) (- cy r)) (list (+ cx r) (+ cy r)) handle ent)
       ))

      ((or (= typ "INSERT") (= typ "POLYLINE"))
       (setq *so_tmp_min* nil *so_tmp_max* nil)
       (setq vla (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
       (if (and vla (not (vl-catch-all-error-p vla))
                (not (vl-catch-all-error-p
                       (vl-catch-all-apply '(lambda () (vla-getboundingbox vla '*so_tmp_min* '*so_tmp_max*))))))
         (progn
           (setq pMin (vlax-safearray->list *so_tmp_min*)
                 pMax (vlax-safearray->list *so_tmp_max*)
                 minX (car pMin) minY (cadr pMin)
                 maxX (car pMax) maxY (cadr pMax))
           (if (and (> (- maxX minX) 1e-4) (> (- maxY minY) 1e-4))
             (list (list (/ (+ minX maxX) 2.0) (/ (+ minY maxY) 2.0))
                   (list minX minY) (list maxX maxY) handle ent)
           )
         )
       ))
    )
  )

  ;; Collects closed pilecap / pad footing bounding boxes so dimensions clear pilecaps cleanly
  (defun so:collect-pilecaps (gridLay colLay minCapSz maxCapSz / ss i ent ed lay elev xs ys pair w h boxes)
    (setq boxes nil)
    (if (setq ss (ssget "_X" (list '(0 . "LWPOLYLINE") (cons 410 curTab))))
      (progn
        (setq i 0)
        (while (< i (sslength ss))
          (setq ent (ssname ss i)
                ed  (entget ent)
                lay (strcase (cdr (assoc 8 ed))))
          (if (and (/= lay (strcase gridLay))
                   (/= lay (strcase colLay))
                   (= (logand 1 (if (assoc 70 ed) (cdr (assoc 70 ed)) 0)) 1))
            (progn
              (setq elev (if (assoc 38 ed) (cdr (assoc 38 ed)) 0.0)
                    xs nil ys nil)
              (foreach pair ed
                (if (= (car pair) 10)
                  (progn
                    (setq pair (trans (list (cadr pair) (caddr pair) elev) ent 0)
                          xs   (cons (car pair) xs)
                          ys   (cons (cadr pair) ys))
                  )
                )
              )
              (if (>= (length xs) 3)
                (progn
                  (setq w (- (apply 'max xs) (apply 'min xs))
                        h (- (apply 'max ys) (apply 'min ys)))
                  (if (and (>= w minCapSz) (<= w maxCapSz)
                           (>= h minCapSz) (<= h maxCapSz))
                    (setq boxes (cons (list (apply 'min xs) (apply 'min ys)
                                            (apply 'max xs) (apply 'max ys))
                                      boxes))
                  )
                )
              )
            )
          )
          (setq i (1+ i))
        )
      )
    )
    boxes
  )

  ;; Zoom-independent pre-collector of short LINE midpoints to detect existing '+' crosshairs
  (defun so:collect-short-line-mids (maxMarkLen / ss i ent ed p1 p2 mids)
    (setq mids nil)
    (if (setq ss (ssget "_X" (list '(0 . "LINE") (cons 410 curTab))))
      (progn
        (setq i 0)
        (while (< i (sslength ss))
          (setq ent (ssname ss i)
                ed  (entget ent)
                p1  (cdr (assoc 10 ed))
                p2  (cdr (assoc 11 ed)))
          (if (<= (distance (list (car p1) (cadr p1)) (list (car p2) (cadr p2))) maxMarkLen)
            (setq mids (cons (list (/ (+ (car p1) (car p2)) 2.0)
                                   (/ (+ (cadr p1) (cadr p2)) 2.0))
                             mids))
          )
          (setq i (1+ i))
        )
      )
    )
    mids
  )

  ;; Checks if at least 2 short crosshair lines already pass near (cx, cy) (zoom-independent!)
  (defun so:has-crosshair-p (cx cy tol mids / cnt m)
    (setq cnt 0)
    (foreach m mids
      (if (and (<= (abs (- (car m) cx)) tol)
               (<= (abs (- (cadr m) cy)) tol))
        (setq cnt (1+ cnt))
      )
    )
    (>= cnt 2)
  )

  ;; Attaches JRK_SETOUT XDATA with column handle for clean refresh on re-runs
  (defun so:attach-xdata (ent colHandle kind / ed)
    (if (and ent (setq ed (entget ent)))
      (entmod (append ed (list (list -3 (list "JRK_SETOUT"
                                              (cons 1000 colHandle)
                                              (cons 1000 kind))))))
    )
  )

  ;; Clears previous SETOUT dimensions/crosshairs belonging to selected column handles
  (defun so:clear-old-dims (handleList / ss i ent ed xd app h)
    (if handleList
      (if (setq ss (ssget "_X" (list (cons 410 curTab) '(-3 ("JRK_SETOUT")))))
        (progn
          (setq i 0)
          (while (< i (sslength ss))
            (setq ent (ssname ss i)
                  ed  (entget ent '("JRK_SETOUT")))
            (if (setq xd (cdr (assoc -3 ed)))
              (if (setq app (assoc "JRK_SETOUT" xd))
                (progn
                  (setq h (cdr (cadr app)))
                  (if (member h handleList)
                    (entdel ent)
                  )
                )
              )
            )
            (setq i (1+ i))
          )
        )
      )
    )
  )

  ;; Draws a crisp center '+' crosshair along grid axes (uxH,uyH) & (uxV,uyV)
  (defun so:draw-crosshair (cx cy armX armY uxH uyH uxV uyV layName colHandle / e1 e2)
    (so:ensure-layer layName 7)
    (if (entmake
          (list '(0 . "LINE") '(100 . "AcDbEntity") (cons 8 layName) '(62 . 7)
                '(100 . "AcDbLine")
                (list 10 (- cx (* armX uxH)) (- cy (* armX uyH)) 0.0)
                (list 11 (+ cx (* armX uxH)) (+ cy (* armX uyH)) 0.0)))
      (progn (setq e1 (entlast)) (so:attach-xdata e1 colHandle "CROSS_X"))
    )
    (if (entmake
          (list '(0 . "LINE") '(100 . "AcDbEntity") (cons 8 layName) '(62 . 7)
                '(100 . "AcDbLine")
                (list 10 (- cx (* armY uxV)) (- cy (* armY uyV)) 0.0)
                (list 11 (+ cx (* armY uxV)) (+ cy (* armY uyV)) 0.0)))
      (progn (setq e2 (entlast)) (so:attach-xdata e2 colHandle "CROSS_Y"))
    )
  )

  ;; Creates an exact Rotated Dimension (AcDbRotatedDimension) on dimLayer with dimStyle
  (defun so:make-rot-dim (pt13 pt14 dimLinePt rotRad dimLayer dimStyle colHandle kind / dEnt)
    (if (entmake
          (list
            '(0 . "DIMENSION")
            '(100 . "AcDbEntity")
            (cons 8 dimLayer)
            '(100 . "AcDbDimension")
            '(210 0.0 0.0 1.0)
            (cons 3 dimStyle)
            (list 10 (float (car dimLinePt)) (float (cadr dimLinePt)) 0.0)
            '(70 . 32)
            '(1 . "")
            '(100 . "AcDbAlignedDimension")
            (list 13 (float (car pt13)) (float (cadr pt13)) 0.0)
            (list 14 (float (car pt14)) (float (cadr pt14)) 0.0)
            (cons 50 (float rotRad))
            '(100 . "AcDbRotatedDimension")
          )
        )
      (progn
        (setq dEnt (entlast))
        (so:attach-xdata dEnt colHandle kind)
        dEnt
      )
      nil
    )
  )

  ;; =========================================================================
  ;; 2. INTERACTIVE WORKFLOW: CLICK GRID LAYER -> CLICK COLUMN LAYER -> SCOPE
  ;; =========================================================================
  (princ "\n================================================================")
  (princ "\n  SETOUT - Automated Grid-to-Column Center Setting-Out Engine   ")
  (princ "\n================================================================")
  (princ (strcat "\n  Dim Layer: " *setout:dimLayer*
                 " | DimStyle: " *setout:dimStyle*
                 " | Crosshair: " *setout:crosshair*
                 " | Clear Pilecaps: " *setout:avoidCap*))

  ;; Step 1: Pick Grid object (or adjust Settings)
  (setq doneGrid nil gridEnt nil)
  (while (not doneGrid)
    (initget "Settings")
    (setq gridSel (entsel "\n[Step 1/3] Click any GRID line or GRID block to lock Grid Layer [Settings]: "))
    (cond
      ((= gridSel "Settings")
       (setq inStr (getstring (strcat "\n  Output Dimension Layer <" *setout:dimLayer* ">: ")))
       (if (/= inStr "") (setq *setout:dimLayer* inStr))

       (setq inStr (getstring T (strcat "\n  Dimension Style (or AUTO for JRK SC-100 / active) <" *setout:dimStyle* ">: ")))
       (if (/= inStr "") (setq *setout:dimStyle* inStr))

       (setq rVal (getreal (strcat "\n  Zero-offset skip tolerance (0 = Auto 1.0mm) <"
                                   (if *setout:zeroTol* (rtos *setout:zeroTol* 2 2) "Auto") ">: ")))
       (if rVal (setq *setout:zeroTol* (if (<= rVal 0.0) nil rVal)))

       (setq rVal (getreal (strcat "\n  Dimension clearance gap outside pilecap/column (0 = Auto) <"
                                   (if *setout:dimGap* (rtos *setout:dimGap* 2 1) "Auto") ">: ")))
       (if rVal (setq *setout:dimGap* (if (<= rVal 0.0) nil rVal)))

       (initget "Auto Yes No")
       (setq kw (getkword (strcat "\n  Draw column center '+' crosshair? [Auto/Yes/No] <" *setout:crosshair* ">: ")))
       (if kw (setq *setout:crosshair* kw))

       (initget "Yes No")
       (setq kw (getkword (strcat "\n  Push dimensions outside enclosing pilecap polygons? [Yes/No] <" *setout:avoidCap* ">: ")))
       (if kw (setq *setout:avoidCap* kw))
      )
      ((and (listp gridSel) (setq gridEnt (car gridSel)))
       (setq gridEd    (entget gridEnt)
             gridLayer (cdr (assoc 8 gridEd))
             doneGrid  T)
       (princ (strcat "\n  -> Grid Layer Locked: \"" gridLayer "\" (" (cdr (assoc 0 gridEd))
                      (if (= (cdr (assoc 0 gridEd)) "INSERT")
                        (strcat " \"" (cdr (assoc 2 gridEd)) "\"")
                        "")
                      ")")))
      (t
       (princ "\n  Nothing clicked. Please click a Grid line/block (or press ESC to cancel)."))
    )
  )

  ;; Step 2: Pick Column object
  (setq colEnt nil)
  (while (null colEnt)
    (setq colSel (entsel "\n[Step 2/3] Click any COLUMN polyline/circle/block to lock Column Layer: "))
    (if (and (listp colSel) (setq colEnt (car colSel)))
      (progn
        (setq colEd    (entget colEnt)
              colLayer (cdr (assoc 8 colEd)))
        (princ (strcat "\n  -> Column Layer Locked: \"" colLayer "\" (" (cdr (assoc 0 colEd)) ")"))
      )
      (princ "\n  Nothing clicked. Please click a Column object (or press ESC to cancel).")
    )
  )

  ;; Step 3: Select target columns (Window/Crossing or Enter for ALL on active tab)
  (setq escColLay  (so:esc-filter colLayer)
        escGridLay (so:esc-filter gridLayer))
  (princ (strcat "\n[Step 3/3] Select area / columns on \"" colLayer "\" (or press ENTER for ALL on " curTab "): "))
  (setq ssCols (ssget (list '(0 . "LWPOLYLINE,POLYLINE,CIRCLE,INSERT") (cons 8 escColLay))))
  (if (null ssCols)
    (setq ssCols (ssget "_X" (list '(0 . "LWPOLYLINE,POLYLINE,CIRCLE,INSERT")
                                   (cons 8 escColLay)
                                   (cons 410 curTab))))
  )

  (if (or (null ssCols) (= (sslength ssCols) 0))
    (princ (strcat "\n[SETOUT] No valid columns found on layer \"" colLayer "\"."))
    (progn
      ;; Extract column centers & bounding boxes
      (setq cols nil i 0)
      (while (< i (sslength ssCols))
        (setq ent  (ssname ssCols i)
              info (so:get-col-info ent))
        (if info (setq cols (cons info cols)))
        (setq i (1+ i))
      )
      (setq cols (reverse cols))

      (if (null cols)
        (princ "\n[SETOUT] Selected entities on Column layer had no measurable closed area.")
        (progn
          ;; Auto-detect drawing scale (mm vs meters) from median column width
          (setq medCol
            (nth (/ (length cols) 2)
                 (vl-sort
                   (mapcar '(lambda (c)
                              (min (- (car (nth 2 c)) (car (nth 1 c)))
                                   (- (cadr (nth 2 c)) (cadr (nth 1 c)))))
                           cols)
                   '<)))
          (setq unitScale    (if (> medCol 10.0) 1.0 0.001)
                effZeroTol   (if *setout:zeroTol*   *setout:zeroTol*   (* 1.0 unitScale))
                effMaxSearch (if *setout:maxSearch* *setout:maxSearch* (* 12000.0 unitScale))
                effDimStyle  (so:resolve-dimstyle)
                effArr       (so:eff-arrow-size effDimStyle)
                effDimGap    (if *setout:dimGap*
                               *setout:dimGap*
                               (max (* 260.0 unitScale) (* 2.0 effArr))))

          ;; Collect ALL Grid entities on gridLayer across active tab (supports nested GRID blocks!)
          (setq ssAllGrids
            (ssget "_X" (list '(0 . "LINE,LWPOLYLINE,POLYLINE,INSERT")
                              (cons 8 escGridLay)
                              (cons 410 curTab))))

          (if (or (null ssAllGrids) (= (sslength ssAllGrids) 0))
            (princ (strcat "\n[SETOUT] No grid lines or grid blocks found on layer \"" gridLayer "\"."))
            (progn
              (setq gridAxes (so:collect-grid-axes ssAllGrids unitScale))
              (if (null gridAxes)
                (princ (strcat "\n[SETOUT] Could not extract straight gridlines from layer \"" gridLayer "\"."))
                (progn
                  ;; Separate gridlines into Horizontal-ish (Axis 1) & Vertical-ish (Axis 2) families
                  ;; Determine dominant building orientation from longest horizontal-ish axis (or longest axis)
                  (setq gridAxes (vl-sort gridAxes '(lambda (a b) (> (nth 6 a) (nth 6 b))))
                        primaryAng (nth 7 (car gridAxes)))
                  ;; Normalize primaryAng into [0, pi/2) so primaryAng is the Horizontal-ish family
                  (if (>= primaryAng (/ pi 2.0))
                    (setq primaryAng (- primaryAng (/ pi 2.0)))
                  )

                  (setq hGrids nil vGrids nil)
                  (foreach g gridAxes
                    (if (or (< (abs (- (nth 7 g) primaryAng)) 0.35)
                            (> (abs (- (nth 7 g) primaryAng)) (- pi 0.35)))
                      (setq hGrids (cons g hGrids))
                      (if (< (abs (- (nth 7 g) (+ primaryAng (/ pi 2.0)))) 0.35)
                        (setq vGrids (cons g vGrids))
                      )
                    )
                  )

                  (setq uxH (cos primaryAng)
                        uyH (sin primaryAng)
                        uxV (- uyH)
                        uyV uxH)

                  ;; Collect pilecaps if pilecap clearance is enabled
                  (setq pilecaps
                    (if (= (strcase *setout:avoidCap*) "YES")
                      (so:collect-pilecaps gridLayer colLayer (* 1.25 medCol) (* 30.0 medCol))
                      nil
                    )
                  )
                  (setq shortMids
                    (if (= (strcase *setout:crosshair*) "AUTO")
                      (so:collect-short-line-mids (* 4.0 medCol))
                      nil
                    )
                  )

                  ;; Start single UNDO transaction, activate target DimStyle & clear old SETOUT dims
                  (vl-catch-all-apply '(lambda () (command "_.UNDO" "_Begin")))
                  (setq undoStarted T)
                  (setvar "OSMODE" 0)
                  (if (/= (strcase (getvar "DIMSTYLE")) (strcase effDimStyle))
                    (vl-catch-all-apply '(lambda () (command "_.-DIMSTYLE" "_Restore" effDimStyle)))
                  )
                  (so:ensure-layer *setout:dimLayer* 7)
                  (so:clear-old-dims (mapcar '(lambda (c) (nth 3 c)) cols))

                  (setq cntCols   0
                        cntDimX   0
                        cntDimY   0
                        cntOnGrid 0
                        cntOrphan 0
                        cntCross  0)

                  ;; ===========================================================
                  ;; 3. AUTO-SEARCH GRID & PLACE SETTING-OUT DIMENSIONS
                  ;; ===========================================================
                  (foreach col cols
                    (setq cntCols (1+ cntCols)
                          cPt     (nth 0 col)
                          cx      (car cPt)
                          cy      (cadr cPt)
                          cMinX   (car  (nth 1 col))
                          cMinY   (cadr (nth 1 col))
                          cMaxX   (car  (nth 2 col))
                          cMaxY   (cadr (nth 2 col))
                          cHandle (nth 3 col)
                          halfW   (/ (- cMaxX cMinX) 2.0)
                          halfH   (/ (- cMaxY cMinY) 2.0))

                    ;; Optional center '+' crosshair at exact middle of column
                    (if (or (= (strcase *setout:crosshair*) "YES")
                            (and (= (strcase *setout:crosshair*) "AUTO")
                                 (not (so:has-crosshair-p cx cy (* 0.25 medCol) shortMids))))
                      (progn
                        (so:draw-crosshair cx cy (* 1.20 halfW) (* 1.20 halfH)
                                           uxH uyH uxV uyV *setout:dimLayer* cHandle)
                        (setq cntCross (1+ cntCross))
                      )
                    )

                    ;; Expand obstacle clearance box to include enclosing pilecap if present
                    (setq envMinX cMinX envMinY cMinY envMaxX cMaxX envMaxY cMaxY)
                    (foreach pc pilecaps
                      (if (and (>= cx (nth 0 pc)) (<= cx (nth 2 pc))
                               (>= cy (nth 1 pc)) (<= cy (nth 3 pc)))
                        (setq envMinX (min envMinX (nth 0 pc))
                              envMinY (min envMinY (nth 1 pc))
                              envMaxX (max envMaxX (nth 2 pc))
                              envMaxY (max envMaxY (nth 3 pc)))
                      )
                    )
                    ;; Vector-projected clearance distances along -(uxV,uyV) and -(uxH,uyH) (works at ANY grid angle!)
                    (setq envCorners
                      (list (list envMinX envMinY) (list envMaxX envMinY)
                            (list envMaxX envMaxY) (list envMinX envMaxY))
                      envDropV
                      (apply 'max
                        (mapcar '(lambda (p) (so:dot (- cx (car p)) (- cy (cadr p)) uxV uyV)) envCorners))
                      envDropH
                      (apply 'max
                        (mapcar '(lambda (p) (so:dot (- cx (car p)) (- cy (cadr p)) uxH uyH)) envCorners))
                    )

                    ;; --- A. Search Nearest Vertical Gridline -> Horizontal Setting-Out Dim ---
                    (setq bestV nil bestDistV 1e99 bestFootV nil)
                    (foreach g vGrids
                      (setq p1     (nth 0 g)
                            ux     (nth 2 g)
                            uy     (nth 3 g)
                            nx     (nth 4 g)
                            ny     (nth 5 g)
                            segLen (nth 6 g)
                            proj   (so:dot (- cx (car p1)) (- cy (cadr p1)) ux uy)
                            sDist  (so:dot (- cx (car p1)) (- cy (cadr p1)) nx ny))
                      ;; Verify column falls within gridline span (+ generous edge allowance)
                      (if (and (>= proj (- (* 3500.0 unitScale)))
                               (<= proj (+ segLen (* 3500.0 unitScale)))
                               (< (abs sDist) bestDistV))
                        (setq bestDistV (abs sDist)
                              bestV     g
                              bestFootV (list (- cx (* sDist nx))
                                              (- cy (* sDist ny))))
                      )
                    )

                    ;; --- B. Search Nearest Horizontal Gridline -> Vertical Setting-Out Dim ---
                    (setq bestH nil bestDistH 1e99 bestFootH nil)
                    (foreach g hGrids
                      (setq p1     (nth 0 g)
                            ux     (nth 2 g)
                            uy     (nth 3 g)
                            nx     (nth 4 g)
                            ny     (nth 5 g)
                            segLen (nth 6 g)
                            proj   (so:dot (- cx (car p1)) (- cy (cadr p1)) ux uy)
                            sDist  (so:dot (- cx (car p1)) (- cy (cadr p1)) nx ny))
                      (if (and (>= proj (- (* 3500.0 unitScale)))
                               (<= proj (+ segLen (* 3500.0 unitScale)))
                               (< (abs sDist) bestDistH))
                        (setq bestDistH (abs sDist)
                              bestH     g
                              bestFootH (list (- cx (* sDist nx))
                                              (- cy (* sDist ny))))
                      )
                    )

                    ;; Check orphan status
                    (if (and (> bestDistV effMaxSearch) (> bestDistH effMaxSearch))
                      (setq cntOrphan (1+ cntOrphan))
                      (progn
                        (if (and (< bestDistV effZeroTol) (< bestDistH effZeroTol))
                          (setq cntOnGrid (1+ cntOnGrid))
                        )

                        ;; Place Horizontal Setting-Out Dimension (below column/pilecap)
                        ;; Extension origins sit at bottom face of column so extension lines
                        ;; never slice across the red column hatch!
                        (if (and bestV (>= bestDistV effZeroTol) (<= bestDistV effMaxSearch))
                          (progn
                            (setq ptA   (list (- (car bestFootV) (* halfH uxV))
                                              (- (cadr bestFootV) (* halfH uyV)))
                                  ptB   (list (- cx (* halfH uxV))
                                              (- cy (* halfH uyV)))
                                  midX  (/ (+ (car bestFootV) cx) 2.0)
                                  midY  (/ (+ (cadr bestFootV) cy) 2.0)
                                  dimPt (list (- midX (* (+ envDropV effDimGap) uxV))
                                              (- midY (* (+ envDropV effDimGap) uyV))))
                            ;; Order pt13 (right) -> pt14 (left) so outside text kicks LEFT (JRK convention)
                            (if (> (so:dot (car ptA) (cadr ptA) uxH uyH)
                                   (so:dot (car ptB) (cadr ptB) uxH uyH))
                              (so:make-rot-dim ptA ptB dimPt primaryAng *setout:dimLayer* effDimStyle cHandle "DIM_X")
                              (so:make-rot-dim ptB ptA dimPt primaryAng *setout:dimLayer* effDimStyle cHandle "DIM_X")
                            )
                            (setq cntDimX (1+ cntDimX))
                          )
                        )

                        ;; Place Vertical Setting-Out Dimension (left of column/pilecap)
                        ;; Extension origins sit at left face of column so extension lines
                        ;; never slice across the red column hatch!
                        (if (and bestH (>= bestDistH effZeroTol) (<= bestDistH effMaxSearch))
                          (progn
                            (setq ptA   (list (- (car bestFootH) (* halfW uxH))
                                              (- (cadr bestFootH) (* halfW uyH)))
                                  ptB   (list (- cx (* halfW uxH))
                                              (- cy (* halfW uyH)))
                                  midX  (/ (+ (car bestFootH) cx) 2.0)
                                  midY  (/ (+ (cadr bestFootH) cy) 2.0)
                                  dimPt (list (- midX (* (+ envDropH effDimGap) uxH))
                                              (- midY (* (+ envDropH effDimGap) uyH))))
                            ;; Order pt13 (top) -> pt14 (bottom) so outside text kicks DOWN (clear of P1/C6 label above!)
                            (if (> (so:dot (car ptA) (cadr ptA) uxV uyV)
                                   (so:dot (car ptB) (cadr ptB) uxV uyV))
                              (so:make-rot-dim ptA ptB dimPt (+ primaryAng (/ pi 2.0)) *setout:dimLayer* effDimStyle cHandle "DIM_Y")
                              (so:make-rot-dim ptB ptA dimPt (+ primaryAng (/ pi 2.0)) *setout:dimLayer* effDimStyle cHandle "DIM_Y")
                            )
                            (setq cntDimY (1+ cntDimY))
                          )
                        )
                      )
                    )
                  )

                  (vl-catch-all-apply '(lambda () (command "_.DIMREGEN")))
                  (if (and oldDimStyle (/= (strcase (getvar "DIMSTYLE")) (strcase oldDimStyle)))
                    (vl-catch-all-apply '(lambda () (command "_.-DIMSTYLE" "_Restore" oldDimStyle)))
                  )
                  (vl-catch-all-apply '(lambda () (command "_.UNDO" "_End")))
                  (setq undoStarted nil)
                  (setvar "OSMODE" oldOs)
                  (setvar "CMDECHO" oldCmd)

                  ;; ===========================================================
                  ;; 4. QA/QC SETTING-OUT AUDIT REPORT
                  ;; ===========================================================
                  (princ "\n================================================================")
                  (princ "\n  SETOUT - AUTOMATED SETTING-OUT DIMENSION REPORT               ")
                  (princ "\n================================================================")
                  (princ (strcat "\n  Grid Layer Scanned   : " gridLayer
                                 " (" (itoa (length vGrids)) " Vertical, "
                                 (itoa (length hGrids)) " Horizontal axes)"))
                  (princ (strcat "\n  Column Layer Scanned : " colLayer
                                 " (" (itoa cntCols) " columns analyzed)"))
                  (princ (strcat "\n  Dim Layer / DimStyle : " *setout:dimLayer* " | " effDimStyle))
                  (if pilecaps
                    (princ (strcat "\n  Pilecaps Cleared     : " (itoa (length pilecaps)) " pilecap envelopes detected"))
                  )
                  (princ "\n----------------------------------------------------------------")
                  (princ (strcat "\n  Horizontal (X) Dims  : " (itoa cntDimX) " created"))
                  (princ (strcat "\n  Vertical   (Y) Dims  : " (itoa cntDimY) " created"))
                  (princ (strcat "\n  Total Dimensions     : " (itoa (+ cntDimX cntDimY))))
                  (if (> cntCross 0)
                    (princ (strcat "\n  Center '+' Marks     : " (itoa cntCross) " added"))
                  )
                  (princ (strcat "\n  Dead-Center (0, 0)   : " (itoa cntOnGrid) " column(s) exactly on grid intersection"))
                  (if (> cntOrphan 0)
                    (princ (strcat "\n  [QA WARNING] Orphans : " (itoa cntOrphan) " column(s) > "
                                   (rtos effMaxSearch 2 0) " units from any gridline!"))
                  )
                  (princ "\n================================================================")
                )
              )
            )
          )
        )
      )
    )
  )
  (princ)
)

;; Convenient aliases for structural & civil drafters
(defun c:autosetout () (c:setout))
(defun c:colset     () (c:setout))
(defun c:griddim    () (c:setout))

(princ)
