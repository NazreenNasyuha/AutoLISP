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
;;;                 "JRK SC-100" (or active DimStyle), auto-following the text
;;;                 height found in the Grid layer and skipping 0-offset axes
;;;               - Smart XDATA refresh: re-running SETOUT cleanly updates old
;;;                 setting-out dimensions without duplicates
;;; COMPATIBILITY: AutoCAD 2018-2026, AutoCAD LT 2024+, GstarCAD, ZWCAD, BricsCAD
;;; ==========================================================================

(vl-load-com)

(if (not (tblsearch "APPID" "ACAD"))
  (regapp "ACAD")
)
(if (not (tblsearch "APPID" "JRK_SETOUT"))
  (regapp "JRK_SETOUT")
)

;; Persistent session defaults across runs
(if (null *setout:dimLayer*)  (setq *setout:dimLayer*  "JRK-DIM"))
(if (null *setout:zeroTol*)   (setq *setout:zeroTol*   nil))     ; nil = Auto (1.0mm or 0.001m)
(if (null *setout:dimGap*)    (setq *setout:dimGap*    nil))     ; nil = Auto from DimStyle arrow & text size
(if (null *setout:maxSearch*) (setq *setout:maxSearch* nil))     ; nil = Auto (12000mm or 12m)
(if (null *setout:txtHeight*) (setq *setout:txtHeight* nil))     ; nil = Auto (follow Grid Layer text height)
(if (null *setout:crosshair*) (setq *setout:crosshair* "Auto"))  ; "Auto" | "Yes" | "No"
(if (null *setout:avoidCap*)  (setq *setout:avoidCap*  "Yes"))   ; "Yes" | "No"
(if (null *setout:dimStyle*)  (setq *setout:dimStyle*  "AUTO"))  ; "AUTO" prefers JRK SC-100 or active

(defun c:setout ( / *error* oldCmd oldOs oldDimStyle oldDimTxt undoStarted curTab
                    ;; --- internal helpers ---
                    so:esc-filter so:ensure-layer so:resolve-dimstyle so:eff-dimscale
                    so:eff-arrow-size so:eff-dimstyle-txtheight so:ensure-unfixed-txstyle
                    so:eff-linetype so:xform-pt so:compose-mat so:mat-scale
                    so:read-heavy-poly-pts so:extract-poly-segs so:collect-block-segs
                    so:axes-intersect-p so:filter-intersecting-grids so:collect-grid-axes
                    so:mode-height so:dim-ent-txtheight so:collect-block-txtheights
                    so:detect-grid-text-height so:col-centroid-bboxes so:get-col-info
                    so:collect-pilecaps so:collect-short-line-mids so:has-crosshair-p
                    so:draw-crosshair so:attach-xdata so:clear-old-dims so:make-rot-dim
                    so:dot so:norm-angle-pi so:ang-diff-pi so:ray-grid-hit
                    ;; --- workflow variables ---
                    doneGrid kw gridSel gridEnt gridEd gridLayer
                    colSel colEnt colEd colLayer escColLay escGridLay
                    ssCols ssAllGrids i ent info cols medCol unitScale colRefPt
                    effZeroTol effMaxSearch effDimStyle effDimScale effArr
                    gridTxtH effTxtHeight txtHeightSrc targetDimTxt zeroTxStyH effDimGap
                    gridAxes hGrids vGrids filteredPair primaryAng perpAng uxH uyH uxV uyV
                    pilecaps shortMids envMinX envMinY envMaxX envMaxY pc
                    envCorners envDropV envDropH midX midY
                    col cPt cx cy cMinX cMinY cMaxX cMaxY cHandle
                    bestV bestDistV bestFootV bestH bestDistH bestFootH
                    g hit hitDist hitPt
                    ptA ptB dimPt halfW halfH
                    cntCols cntDimX cntDimY cntOnGrid cntOrphan cntCross
                    inStr rVal )

  (setq oldCmd      (getvar "CMDECHO")
        oldOs       (getvar "OSMODE")
        oldDimStyle (getvar "DIMSTYLE")
        oldDimTxt   (getvar "DIMTXT")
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
    (if (and oldDimTxt (> oldDimTxt 0.0) (> (abs (- (getvar "DIMTXT") oldDimTxt)) 1e-6))
      (vl-catch-all-apply '(lambda () (setvar "DIMTXT" oldDimTxt)))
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

  ;; Resolves effective DIMSCALE of a DimStyle (handles DIMSCALE=0 & Annotative styles)
  (defun so:eff-dimscale (dStyle / rec scl dObj xd cVal)
    (setq rec (tblsearch "DIMSTYLE" dStyle)
          scl (if (and rec (assoc 40 rec))
                (float (cdr (assoc 40 rec)))
                (float (getvar "DIMSCALE"))))
    (if (> scl 1e-6)
      scl
      (progn
        (setq dObj (tblobjname "DIMSTYLE" dStyle)
              xd   (if dObj (cdr (assoc -3 (entget dObj '("AcadAnnotative")))) nil))
        (if (and xd (assoc "AcadAnnotative" xd)
                 (setq cVal (getvar "CANNOSCALEVALUE"))
                 (> (float cVal) 1e-9))
          (/ 1.0 (float cVal))
          1.0
        )
      )
    )
  )

  ;; Reads effective arrow size (DIMASZ * effDimScale) from target DimStyle table record
  (defun so:eff-arrow-size (dStyle / rec asz scl)
    (setq rec (tblsearch "DIMSTYLE" dStyle)
          scl (so:eff-dimscale dStyle)
          asz (if (and rec (cdr (assoc 41 rec)))
                (cdr (assoc 41 rec))
                (getvar "DIMASZ")))
    (* (max 0.1 (float asz)) scl)
  )

  ;; Reads default rendered text height (DIMTXT * effDimScale) from target DimStyle
  (defun so:eff-dimstyle-txtheight (dStyle / rec dtxt scl)
    (setq rec  (tblsearch "DIMSTYLE" dStyle)
          scl  (so:eff-dimscale dStyle)
          dtxt (if (and rec (cdr (assoc 140 rec)) (> (cdr (assoc 140 rec)) 0.0))
                 (float (cdr (assoc 140 rec)))
                 (float (getvar "DIMTXT"))))
    (* (max 0.1 dtxt) scl)
  )

  ;; If target DimStyle's TextStyle (DXF 340) has a conflicting fixed height (> 0),
  ;; creates/reuses a zero-height clone TextStyle "JRK-SETOUT-TXT" and returns its handle
  ;; so DIMTXT overrides always take effect in AutoCAD! Returns nil if already 0-height.
  (defun so:ensure-unfixed-txstyle (dStyle targetH / dObj dEd txEnt txEd fixH cloneName cloneObj fFile bFile wFac obAng extXd)
    (setq dObj (tblobjname "DIMSTYLE" dStyle))
    (if (and dObj
             (setq dEd   (entget dObj))
             (setq txEnt (cdr (assoc 340 dEd)))
             (setq txEd  (entget txEnt))
             (setq fixH  (if (assoc 40 txEd) (float (cdr (assoc 40 txEd))) 0.0))
             (> fixH 1e-6)
             (> (abs (- fixH targetH)) 1e-4))
      (progn
        (setq cloneName "JRK-SETOUT-TXT")
        (if (not (setq cloneObj (tblobjname "STYLE" cloneName)))
          (progn
            (setq fFile (if (assoc 3 txEd) (cdr (assoc 3 txEd)) "txt.shx")
                  bFile (if (assoc 4 txEd) (cdr (assoc 4 txEd)) "")
                  wFac  (if (assoc 41 txEd) (float (cdr (assoc 41 txEd))) 1.0)
                  obAng (if (assoc 50 txEd) (float (cdr (assoc 50 txEd))) 0.0)
                  extXd (cdr (assoc -3 (entget txEnt '("ACAD")))))
            (entmake
              (append
                (list
                  '(0 . "STYLE")
                  '(100 . "AcDbSymbolTableRecord")
                  '(100 . "AcDbTextStyleTableRecord")
                  (cons 2 cloneName)
                  '(70 . 0)
                  '(40 . 0.0)
                  (cons 41 wFac)
                  (cons 50 obAng)
                  '(71 . 0)
                  (cons 42 targetH)
                  (cons 3 fFile)
                  (cons 4 bFile)
                )
                (if extXd (list (cons -3 extXd)) nil)
              )
            )
            (setq cloneObj (tblobjname "STYLE" cloneName))
          )
        )
        (if cloneObj (cdr (assoc 5 (entget cloneObj))) nil)
      )
      nil
    )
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

  ;; Normalizes angle strictly into [0, pi) with wrap tolerance near 0 and pi
  (defun so:norm-angle-pi (ang / a)
    (setq a (rem (float ang) pi))
    (if (< a 0.0) (setq a (+ a pi)))
    (if (or (< a 1e-5) (>= a (- pi 1e-5))) (setq a 0.0))
    a
  )

  ;; True modulo-pi angular difference in [0, pi/2] (immune to 0 vs pi wrap-around!)
  (defun so:ang-diff-pi (a b / d)
    (setq d (abs (- (so:norm-angle-pi a) (so:norm-angle-pi b))))
    (if (> d (/ pi 2.0)) (- pi d) d)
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

  ;; Extracts average linear scale factor from 2D affine matrix
  (defun so:mat-scale (mat / r0 r1 sx sy)
    (setq r0 (car mat)
          r1 (cadr mat)
          sx (sqrt (+ (* (car r0) (car r0)) (* (car r1) (car r1))))
          sy (sqrt (+ (* (cadr r0) (cadr r0)) (* (cadr r1) (cadr r1)))))
    (if (> sx 1e-9)
      (if (> sy 1e-9) (* 0.5 (+ sx sy)) sx)
      1.0
    )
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

  ;; Reads vertices & bulges of a heavy 2D/3D POLYLINE up to SEQEND
  ;; Returns (list pts bulges closedFlag nextEntAfterSeqend)
  (defun so:read-heavy-poly-pts (polyEnt toWcsP / ed flag pts bulges cur curEd typ pt)
    (setq ed     (entget polyEnt)
          flag   (if (assoc 70 ed) (cdr (assoc 70 ed)) 0)
          pts    nil
          bulges nil
          cur    (entnext polyEnt))
    (while (and cur (setq curEd (entget cur)) (/= (setq typ (cdr (assoc 0 curEd))) "SEQEND"))
      (if (= typ "VERTEX")
        (progn
          (setq pt (cdr (assoc 10 curEd)))
          (if toWcsP (setq pt (trans pt polyEnt 0)))
          (setq pts    (cons (list (float (car pt)) (float (cadr pt))) pts)
                bulges (cons (if (assoc 42 curEd) (float (cdr (assoc 42 curEd))) 0.0) bulges))
        )
      )
      (setq cur (entnext cur))
    )
    (list (reverse pts)
          (reverse bulges)
          (= (logand flag 1) 1)
          (if cur (entnext cur) nil))
  )

  ;; Extracts dominant straight grid segment(s) from an LWPOLYLINE or POLYLINE vertex list:
  ;; - Preserves cranked/jogged bubble-neck gridlines (e.g. Grids 3, 4, 5, BL, C, D)!
  ;; - Discards the short 45-deg bubble neck & shifted bubble stub automatically!
  ;; - Rejects closed / visually-closed boxes (columns, pilecaps, header frames)!
  ;; - Rejects zig-zag breaklines (----/\----) via sharp backward turn detection!
  ;; Returns list of (pStart pEnd) pairs or nil
  (defun so:extract-poly-segs (pts bulges closedFlag closeTol / n i p1 p2 b dx dy len
                                                                segs prevVec sharpRev maxSegLen s out)
    (setq n (length pts))
    (if (or closedFlag
            (< n 2)
            (and (>= n 4) (<= (distance (car pts) (last pts)) closeTol)))
      nil
      (progn
        (setq segs nil prevVec nil sharpRev nil maxSegLen 0.0 i 0)
        (while (< i (1- n))
          (setq p1  (nth i pts)
                p2  (nth (1+ i) pts)
                b   (if (nth i bulges) (abs (nth i bulges)) 0.0)
                dx  (- (car p2) (car p1))
                dy  (- (cadr p2) (cadr p1))
                len (sqrt (+ (* dx dx) (* dy dy))))
          (if (> len 1e-4)
            (progn
              (setq dx (/ dx len)
                    dy (/ dy len))
              ;; Sharp backward turn (> ~93 deg) indicates a zig-zag breakline tooth (----/\----)
              (if (and prevVec (< (so:dot (car prevVec) (cadr prevVec) dx dy) -0.05))
                (setq sharpRev T)
              )
              (setq prevVec (list dx dy))
              (if (<= b 1e-4)
                (progn
                  (if (> len maxSegLen) (setq maxSegLen len))
                  (setq segs (cons (list p1 p2 len) segs))
                )
              )
            )
          )
          (setq i (1+ i))
        )
        (if (or sharpRev (<= maxSegLen 1e-4))
          nil
          (progn
            ;; Keep dominant grid segment(s) (>= 35% of polyline's longest segment),
            ;; cleanly dropping short cranked bubble necks & shifted bubble stubs!
            (setq out nil)
            (foreach s segs
              (if (>= (caddr s) (* 0.35 maxSegLen))
                (setq out (cons (list (car s) (cadr s)) out))
              )
            )
            out
          )
        )
      )
    )
  )

  ;; Recursively extracts straight segments from inside a BLOCK definition
  ;; Returns list of (p1Wcs p2Wcs effLtype)
  (defun so:collect-block-segs (bname mat parentLtype parentLay closeTol refPt depth
                                / blkHdr hdrEd basePt bx by mScale localCloseTol
                                  sub subEd typ lt pts bulges pair flag pSegs seg
                                  heavyInfo xBase xDir pA pB
                                  subName subLay sx sy rot insPt childMat out)
    (setq out nil)
    (if (and (<= depth 5) (setq blkHdr (tblobjname "BLOCK" bname)))
      (progn
        (setq hdrEd         (entget blkHdr)
              basePt        (if (assoc 10 hdrEd) (cdr (assoc 10 hdrEd)) '(0.0 0.0 0.0))
              bx            (float (car basePt))
              by            (float (cadr basePt))
              mat           (so:compose-mat mat bx by 1.0 1.0 0.0 0.0 0.0)
              mScale        (max 1e-6 (so:mat-scale mat))
              localCloseTol (/ closeTol mScale)
              sub           (entnext blkHdr))
        (while (and sub (setq subEd (entget sub)) (/= (cdr (assoc 0 subEd)) "ENDBLK"))
          (setq typ (cdr (assoc 0 subEd)))
          (cond
            ((= typ "LINE")
             (setq lt  (so:eff-linetype subEd parentLtype parentLay)
                   out (cons (list (so:xform-pt (cdr (assoc 10 subEd)) mat)
                                   (so:xform-pt (cdr (assoc 11 subEd)) mat)
                                   lt)
                             out)
                   sub (entnext sub)))

            ((= typ "LWPOLYLINE")
             (setq flag   (if (assoc 70 subEd) (cdr (assoc 70 subEd)) 0)
                   pts    nil
                   bulges nil)
             (foreach pair subEd
               (cond
                 ((= (car pair) 10)
                  (setq pts    (cons (list (float (cadr pair)) (float (caddr pair))) pts)
                        bulges (cons 0.0 bulges)))
                 ((and (= (car pair) 42) bulges)
                  (setq bulges (cons (float (cdr pair)) (cdr bulges))))
               )
             )
             (setq pts    (reverse pts)
                   bulges (reverse bulges)
                   pSegs  (so:extract-poly-segs pts bulges (= (logand flag 1) 1) localCloseTol))
             (if pSegs
               (progn
                 (setq lt (so:eff-linetype subEd parentLtype parentLay))
                 (foreach seg pSegs
                   (setq out (cons (list (so:xform-pt (car seg) mat)
                                         (so:xform-pt (cadr seg) mat)
                                         lt)
                                   out))
                 )
               )
             )
             (setq sub (entnext sub)))

            ((= typ "POLYLINE")
             (setq heavyInfo (so:read-heavy-poly-pts sub nil)
                   pSegs     (so:extract-poly-segs (nth 0 heavyInfo) (nth 1 heavyInfo)
                                                   (nth 2 heavyInfo) localCloseTol))
             (if pSegs
               (progn
                 (setq lt (so:eff-linetype subEd parentLtype parentLay))
                 (foreach seg pSegs
                   (setq out (cons (list (so:xform-pt (car seg) mat)
                                         (so:xform-pt (cadr seg) mat)
                                         lt)
                                   out))
                 )
               )
             )
             (setq sub (nth 3 heavyInfo)))

            ((or (= typ "XLINE") (= typ "RAY"))
             (setq xBase (so:xform-pt (cdr (assoc 10 subEd)) mat)
                   xDir  (cdr (assoc 11 subEd))
                   pA    (so:xform-pt (list (+ (car (cdr (assoc 10 subEd))) (car xDir))
                                            (+ (cadr (cdr (assoc 10 subEd))) (cadr xDir)))
                                      mat)
                   xDir  (list (- (car pA) (car xBase)) (- (cadr pA) (cadr xBase))))
             (if (> (distance '(0.0 0.0) xDir) 1e-9)
               (progn
                 (setq xDir (list (/ (car xDir) (distance '(0.0 0.0) xDir))
                                  (/ (cadr xDir) (distance '(0.0 0.0) xDir)))
                       lt   (so:eff-linetype subEd parentLtype parentLay)
                       pA   (if (= typ "RAY")
                              xBase
                              (list (- (car xBase) (* 100000.0 closeTol (car xDir)))
                                    (- (cadr xBase) (* 100000.0 closeTol (cadr xDir)))))
                       pB   (list (+ (car xBase) (* 100000.0 closeTol (car xDir)))
                                  (+ (cadr xBase) (* 100000.0 closeTol (cadr xDir))))
                       out  (cons (list pA pB lt) out))
               )
             )
             (setq sub (entnext sub)))

            ((= typ "INSERT")
             (setq subName (cdr (assoc 2 subEd))
                   subLay  (cdr (assoc 8 subEd))
                   insPt   (cdr (assoc 10 subEd))
                   sx      (if (assoc 41 subEd) (float (cdr (assoc 41 subEd))) 1.0)
                   sy      (if (assoc 42 subEd) (float (cdr (assoc 42 subEd))) 1.0)
                   rot     (if (assoc 50 subEd) (float (cdr (assoc 50 subEd))) 0.0)
                   lt      (so:eff-linetype subEd parentLtype parentLay))
             ;; Advance past any attached ATTRIBs up to SEQEND before recursing
             (if (= (if (assoc 66 subEd) (cdr (assoc 66 subEd)) 0) 1)
               (progn
                 (setq sub (entnext sub))
                 (while (and sub (setq subEd (entget sub)) (/= (cdr (assoc 0 subEd)) "SEQEND"))
                   (setq sub (entnext sub))
                 )
                 (if sub (setq sub (entnext sub)))
               )
               (setq sub (entnext sub))
             )
             (setq childMat (so:compose-mat mat 0.0 0.0 sx sy rot (car insPt) (cadr insPt))
                   out      (append (so:collect-block-segs subName childMat lt
                                      (if (= subLay "0") parentLay subLay)
                                      closeTol refPt (1+ depth))
                                    out)))

            (t
             (setq sub (entnext sub)))
          )
        )
      )
    )
    out
  )

  ;; Checks whether two orthogonal grid axes g1 and g2 cross each other within endpoint margin
  (defun so:axes-intersect-p (g1 g2 margin / p1a p1b nx1 ny1 p2a p2b nx2 ny2 d1a d1b d2a d2b)
    (setq p1a (nth 0 g1) p1b (nth 1 g1) nx1 (nth 4 g1) ny1 (nth 5 g1)
          p2a (nth 0 g2) p2b (nth 1 g2) nx2 (nth 4 g2) ny2 (nth 5 g2)
          d2a (so:dot (- (car p2a) (car p1a)) (- (cadr p2a) (cadr p1a)) nx1 ny1)
          d2b (so:dot (- (car p2b) (car p1a)) (- (cadr p2b) (cadr p1a)) nx1 ny1)
          d1a (so:dot (- (car p1a) (car p2a)) (- (cadr p1a) (cadr p2a)) nx2 ny2)
          d1b (so:dot (- (car p1b) (car p2a)) (- (cadr p1b) (cadr p2a)) nx2 ny2))
    (and (<= (min d2a d2b) margin) (>= (max d2a d2b) (- margin))
         (<= (min d1a d1b) margin) (>= (max d1a d1b) (- margin)))
  )

  ;; Smart intersection-validated grid filter:
  ;; - NEVER blindly drops Continuous/ByLayer gridlines inside GRID blocks!
  ;; - Keeps all dashed/center gridlines, AND keeps Continuous gridlines that genuinely
  ;;   intersect the orthogonal grid family, while rejecting isolated Continuous header strips
  ;;   above grid bubbles!
  (defun so:filter-intersecting-grids (hList vList uScale / dashedCnt g v h crossCnt minNeed hOut vOut margin)
    (if (or (null hList) (null vList))
      (list hList vList)
      (progn
        (setq margin    (* 250.0 uScale)
              dashedCnt 0)
        (foreach g (append hList vList)
          (if (/= (nth 8 g) "CONTINUOUS") (setq dashedCnt (1+ dashedCnt)))
        )
        (setq minNeed (if (>= (length vList) 2) 2 1)
              hOut    nil)
        (foreach g hList
          (if (and (>= dashedCnt 2) (/= (nth 8 g) "CONTINUOUS"))
            (setq hOut (cons g hOut))
            (progn
              (setq crossCnt 0)
              (foreach v vList
                (if (so:axes-intersect-p g v margin) (setq crossCnt (1+ crossCnt)))
              )
              (if (>= crossCnt (if (>= dashedCnt 2) minNeed 1))
                (setq hOut (cons g hOut))
              )
            )
          )
        )
        (setq minNeed (if (>= (length hList) 2) 2 1)
              vOut    nil)
        (foreach g vList
          (if (and (>= dashedCnt 2) (/= (nth 8 g) "CONTINUOUS"))
            (setq vOut (cons g vOut))
            (progn
              (setq crossCnt 0)
              (foreach h hList
                (if (so:axes-intersect-p g h margin) (setq crossCnt (1+ crossCnt)))
              )
              (if (>= crossCnt (if (>= dashedCnt 2) minNeed 1))
                (setq vOut (cons g vOut))
              )
            )
          )
        )
        (list (if hOut hOut hList)
              (if vOut vOut vList))
      )
    )
  )

  ;; Extracts, merges, and validates true structural gridlines from selection set ssGrids
  ;; Returns list of clean grid axes: (p1 p2 ux uy nx ny len angPi ltype)
  (defun so:collect-grid-axes (ssGrids uScale refPt / closeTol rawSegs i ent ed typ
                                                      p1 p2 elev flag pts bulges pair pSegs seg lt
                                                      heavyInfo xDir bname insWcs sx sy rot initMat
                                                      axes dx dy len ang ux uy nx ny t1 t2
                                                      merged newAxes ax uxA uyA a1 a2 s1 s2 tMin tMax mLt
                                                      maxLen minLen cleanAxes)
    (setq closeTol (* 5.0 uScale)
          rawSegs  nil
          i        0)
    (while (< i (sslength ssGrids))
      (setq ent (ssname ssGrids i)
            ed  (entget ent)
            typ (cdr (assoc 0 ed)))
      (cond
        ((= typ "LINE")
         (setq p1 (cdr (assoc 10 ed))
               p2 (cdr (assoc 11 ed))
               lt (so:eff-linetype ed nil nil)
               rawSegs (cons (list (list (float (car p1)) (float (cadr p1)))
                                   (list (float (car p2)) (float (cadr p2)))
                                   lt)
                             rawSegs)))

        ((= typ "LWPOLYLINE")
         (setq elev   (if (assoc 38 ed) (cdr (assoc 38 ed)) 0.0)
               flag   (if (assoc 70 ed) (cdr (assoc 70 ed)) 0)
               pts    nil
               bulges nil)
         (foreach pair ed
           (cond
             ((= (car pair) 10)
              (setq p1     (trans (list (cadr pair) (caddr pair) elev) ent 0)
                    pts    (cons (list (float (car p1)) (float (cadr p1))) pts)
                    bulges (cons 0.0 bulges)))
             ((and (= (car pair) 42) bulges)
              (setq bulges (cons (float (cdr pair)) (cdr bulges))))
           )
         )
         (setq pts    (reverse pts)
               bulges (reverse bulges)
               pSegs  (so:extract-poly-segs pts bulges (= (logand flag 1) 1) closeTol))
         (if pSegs
           (progn
             (setq lt (so:eff-linetype ed nil nil))
             (foreach seg pSegs
               (setq rawSegs (cons (list (car seg) (cadr seg) lt) rawSegs))
             )
           )
         ))

        ((= typ "POLYLINE")
         (setq heavyInfo (so:read-heavy-poly-pts ent T)
               pSegs     (so:extract-poly-segs (nth 0 heavyInfo) (nth 1 heavyInfo)
                                               (nth 2 heavyInfo) closeTol))
         (if pSegs
           (progn
             (setq lt (so:eff-linetype ed nil nil))
             (foreach seg pSegs
               (setq rawSegs (cons (list (car seg) (cadr seg) lt) rawSegs))
             )
           )
         ))

        ((or (= typ "XLINE") (= typ "RAY"))
         (setq p1   (cdr (assoc 10 ed))
               xDir (cdr (assoc 11 ed))
               len  (sqrt (+ (* (car xDir) (car xDir)) (* (cadr xDir) (cadr xDir)))))
         (if (> len 1e-9)
           (progn
             (setq ux  (/ (float (car xDir)) len)
                   uy  (/ (float (cadr xDir)) len)
                   lt  (so:eff-linetype ed nil nil)
                   t1  (so:dot (- (car refPt) (car p1)) (- (cadr refPt) (cadr p1)) ux uy)
                   p2  (list (+ (car p1) (* (+ t1 (* 200000.0 uScale)) ux))
                             (+ (cadr p1) (* (+ t1 (* 200000.0 uScale)) uy)))
                   p1  (if (= typ "RAY")
                         (list (float (car p1)) (float (cadr p1)))
                         (list (+ (car p1) (* (- t1 (* 200000.0 uScale)) ux))
                               (+ (cadr p1) (* (- t1 (* 200000.0 uScale)) uy))))
                   rawSegs (cons (list p1 p2 lt) rawSegs))
           )
         ))

        ((= typ "INSERT")
         (setq bname   (cdr (assoc 2 ed))
               insWcs  (trans (cdr (assoc 10 ed)) ent 0)
               sx      (if (assoc 41 ed) (float (cdr (assoc 41 ed))) 1.0)
               sy      (if (assoc 42 ed) (float (cdr (assoc 42 ed))) 1.0)
               rot     (if (assoc 50 ed) (float (cdr (assoc 50 ed))) 0.0)
               lt      (so:eff-linetype ed nil nil)
               initMat (so:compose-mat '((1.0 0.0 0.0) (0.0 1.0 0.0))
                                       0.0 0.0 sx sy rot (car insWcs) (cadr insWcs))
               rawSegs (append (so:collect-block-segs bname initMat lt (cdr (assoc 8 ed)) closeTol refPt 1)
                               rawSegs)))
      )
      (setq i (1+ i))
    )

    ;; Stage 1: Merge collinear grid segments FIRST (only skipping tiny < 250mm micro-ticks),
    ;; projecting strictly onto each axis's own (uxA, uyA) to prevent 0-vs-pi sign inversion!
    (setq axes nil)
    (foreach seg rawSegs
      (setq p1  (car seg)
            p2  (cadr seg)
            lt  (caddr seg)
            dx  (- (car p2) (car p1))
            dy  (- (cadr p2) (cadr p1))
            len (sqrt (+ (* dx dx) (* dy dy))))
      (if (>= len (* 250.0 uScale))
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
          (setq merged nil newAxes nil)
          (foreach ax axes
            (if (and (not merged)
                     (<= (so:ang-diff-pi ang (nth 7 ax)) 0.008)
                     (< (abs (so:dot (- (car p1) (caar ax))
                                     (- (cadr p1) (cadar ax))
                                     (nth 4 ax) (nth 5 ax)))
                        (* 3.0 uScale)))
              (progn
                ;; Project BOTH ax and seg onto ax's canonical unit vector (uxA, uyA)!
                (setq uxA (nth 2 ax)
                      uyA (nth 3 ax)
                      a1  (so:dot (caar ax)  (cadar ax)  uxA uyA)
                      a2  (so:dot (caadr ax) (cadadr ax) uxA uyA)
                      s1  (so:dot (car p1)   (cadr p1)   uxA uyA)
                      s2  (so:dot (car p2)   (cadr p2)   uxA uyA))
                (if (and (<= (min s1 s2) (+ (max a1 a2) (* 3000.0 uScale)))
                         (>= (max s1 s2) (- (min a1 a2) (* 3000.0 uScale))))
                  (progn
                    (setq tMin (min s1 s2 a1 a2)
                          tMax (max s1 s2 a1 a2)
                          mLt  (if (/= (nth 8 ax) "CONTINUOUS") (nth 8 ax) lt)
                          p1   (list (+ (caar ax) (* (- tMin a1) uxA))
                                     (+ (cadar ax) (* (- tMin a1) uyA)))
                          p2   (list (+ (caar ax) (* (- tMax a1) uxA))
                                     (+ (cadar ax) (* (- tMax a1) uyA)))
                          newAxes (cons (list p1 p2 uxA uyA
                                              (nth 4 ax) (nth 5 ax)
                                              (- tMax tMin) (nth 7 ax) mLt)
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
            (setq axes (cons (list p1 p2 ux uy nx ny (- t2 t1) ang lt) axes))
          )
        )
      )
    )

    ;; Stage 2: Post-merge length threshold - rejects short crosshairs & bubble tails
    ;; while capping minLen at 2500mm so 1-bay sub-grids on large sheets are NEVER dropped!
    (setq maxLen 0.0)
    (foreach ax axes
      (if (> (nth 6 ax) maxLen) (setq maxLen (nth 6 ax)))
    )
    (setq minLen    (max (* 1400.0 uScale) (min (* 2500.0 uScale) (* 0.06 maxLen)))
          cleanAxes nil)
    (foreach ax axes
      (if (>= (nth 6 ax) minLen)
        (setq cleanAxes (cons ax cleanAxes))
      )
    )
    cleanAxes
  )

  ;; =========================================================================
  ;; 1B. AUTO GRID-LAYER TEXT HEIGHT DETECTOR
  ;; =========================================================================

  ;; Computes statistical mode (most frequent height, median tie-breaker) from height list
  (defun so:mode-height (hList bucket / h buckets key entry bestCnt bestList sorted)
    (if (null hList)
      nil
      (progn
        (setq buckets nil)
        (foreach h hList
          (setq key (fix (+ 0.5 (/ (float h) bucket))))
          (if (setq entry (assoc key buckets))
            (setq buckets (subst (list key (1+ (cadr entry)) (+ (caddr entry) (float h))) entry buckets))
            (setq buckets (cons (list key 1 (float h)) buckets))
          )
        )
        (setq bestCnt 0)
        (foreach entry buckets
          (if (> (cadr entry) bestCnt) (setq bestCnt (cadr entry)))
        )
        (setq bestList nil)
        (foreach entry buckets
          (if (= (cadr entry) bestCnt)
            (setq bestList (cons (/ (caddr entry) (float (cadr entry))) bestList))
          )
        )
        (setq sorted (vl-sort bestList '<))
        (nth (/ (length sorted) 2) sorted)
      )
    )
  )

  ;; Reads effective rendered text height of a DIMENSION entity (accounting for XDATA overrides)
  (defun so:dim-ent-txtheight (dimEnt scale / ed dStyle baseScl baseTxt xd app rest code val ovrTxt ovrScl)
    (setq ed      (entget dimEnt '("ACAD"))
          dStyle  (if (and (assoc 3 ed) (/= (cdr (assoc 3 ed)) ""))
                    (cdr (assoc 3 ed))
                    (getvar "DIMSTYLE"))
          baseScl (so:eff-dimscale dStyle)
          baseTxt (/ (so:eff-dimstyle-txtheight dStyle) (max 1e-6 baseScl))
          ovrTxt  nil
          ovrScl  nil)
    (if (and (setq xd (cdr (assoc -3 ed)))
             (setq app (cdr (assoc "ACAD" xd))))
      (progn
        (setq rest app)
        (while rest
          (if (and (= (caar rest) 1070) (cdr rest))
            (progn
              (setq code (cdar rest)
                    val  (cdadr rest))
              (cond
                ((and (= code 140) (numberp val) (> val 0.0)) (setq ovrTxt (float val)))
                ((and (= code 40)  (numberp val) (> val 0.0)) (setq ovrScl (float val)))
              )
              (setq rest (cddr rest))
            )
            (setq rest (cdr rest))
          )
        )
      )
    )
    (* (if ovrTxt ovrTxt baseTxt)
       (if ovrScl ovrScl baseScl)
       scale)
  )

  ;; Recursively collects (list textHeights dimHeights) inside a BLOCK on the Grid layer
  (defun so:collect-block-txtheights (bname scale skipAttdef depth
                                      / blkHdr sub subEd typ h sx sy childScale hasAtt
                                        attSub attEd subRes txtHs dimHs)
    (setq txtHs nil dimHs nil)
    (if (and (<= depth 5) (setq blkHdr (tblobjname "BLOCK" bname)))
      (progn
        (setq sub (entnext blkHdr))
        (while (and sub (setq subEd (entget sub)) (/= (cdr (assoc 0 subEd)) "ENDBLK"))
          (setq typ (cdr (assoc 0 subEd)))
          (cond
            ((or (= typ "TEXT") (= typ "MTEXT"))
             (setq h (if (assoc 40 subEd) (float (cdr (assoc 40 subEd))) 0.0))
             (if (> h 1e-4) (setq txtHs (cons (* h scale) txtHs)))
             (setq sub (entnext sub)))

            ((= typ "ATTDEF")
             (if (or (not skipAttdef)
                     (= (logand 2 (if (assoc 70 subEd) (cdr (assoc 70 subEd)) 0)) 2))
               (progn
                 (setq h (if (assoc 40 subEd) (float (cdr (assoc 40 subEd))) 0.0))
                 (if (> h 1e-4) (setq txtHs (cons (* h scale) txtHs)))
               )
             )
             (setq sub (entnext sub)))

            ((= typ "DIMENSION")
             (setq h (so:dim-ent-txtheight sub scale))
             (if (> h 1e-4) (setq dimHs (cons h dimHs)))
             (setq sub (entnext sub)))

            ((= typ "POLYLINE")
             (setq sub (nth 3 (so:read-heavy-poly-pts sub nil))))

            ((= typ "INSERT")
             (setq sx         (abs (if (assoc 41 subEd) (float (cdr (assoc 41 subEd))) 1.0))
                   sy         (abs (if (assoc 42 subEd) (float (cdr (assoc 42 subEd))) 1.0))
                   childScale (* scale (if (> sx 1e-6) (if (> sy 1e-6) (* 0.5 (+ sx sy)) sx) 1.0))
                   hasAtt     (= (if (assoc 66 subEd) (cdr (assoc 66 subEd)) 0) 1))
             (if hasAtt
               (progn
                 (setq attSub (entnext sub))
                 (while (and attSub (setq attEd (entget attSub)) (/= (cdr (assoc 0 attEd)) "SEQEND"))
                   (if (= (cdr (assoc 0 attEd)) "ATTRIB")
                     (progn
                       (setq h (if (assoc 40 attEd) (float (cdr (assoc 40 attEd))) 0.0))
                       (if (> h 1e-4) (setq txtHs (cons (* h scale) txtHs)))
                     )
                   )
                   (setq attSub (entnext attSub))
                 )
                 (setq sub (if attSub (entnext attSub) nil))
               )
               (setq sub (entnext sub))
             )
             (setq subRes (so:collect-block-txtheights (cdr (assoc 2 subEd)) childScale hasAtt (1+ depth))
                   txtHs  (append (car subRes) txtHs)
                   dimHs  (append (cadr subRes) dimHs)))

            (t
             (setq sub (entnext sub)))
          )
        )
      )
    )
    (list txtHs dimHs)
  )

  ;; Scans all TEXT, MTEXT, ATTRIB, nested GRID blocks & fallback DIMENSIONs on gridLayer,
  ;; returning the dominant (statistical mode) text height in WCS drawing units.
  (defun so:detect-grid-text-height (escGridLay uScale / ss i ent ed typ h sx sy bScale hasAtt
                                                         attSub attEd subRes txtHs dimHs bucket minH maxH)
    (setq txtHs  nil
          dimHs  nil
          bucket (max 1e-5 (* 0.1 uScale))
          minH   (* 20.0 uScale)
          maxH   (* 5000.0 uScale))
    (if (setq ss (ssget "_X" (list '(0 . "TEXT,MTEXT,INSERT,DIMENSION")
                                   (cons 8 escGridLay)
                                   (cons 410 curTab))))
      (progn
        (setq i 0)
        (while (< i (sslength ss))
          (setq ent (ssname ss i)
                ed  (entget ent)
                typ (cdr (assoc 0 ed)))
          (cond
            ((or (= typ "TEXT") (= typ "MTEXT"))
             (setq h (if (assoc 40 ed) (float (cdr (assoc 40 ed))) 0.0))
             (if (and (>= h minH) (<= h maxH)) (setq txtHs (cons h txtHs))))

            ((= typ "DIMENSION")
             (setq h (so:dim-ent-txtheight ent 1.0))
             (if (and (>= h minH) (<= h maxH)) (setq dimHs (cons h dimHs))))

            ((= typ "INSERT")
             (setq sx     (abs (if (assoc 41 ed) (float (cdr (assoc 41 ed))) 1.0))
                   sy     (abs (if (assoc 42 ed) (float (cdr (assoc 42 ed))) 1.0))
                   bScale (if (> sx 1e-6) (if (> sy 1e-6) (* 0.5 (+ sx sy)) sx) 1.0)
                   hasAtt (= (if (assoc 66 ed) (cdr (assoc 66 ed)) 0) 1))
             (if hasAtt
               (progn
                 (setq attSub (entnext ent))
                 (while (and attSub (setq attEd (entget attSub)) (/= (cdr (assoc 0 attEd)) "SEQEND"))
                   (if (= (cdr (assoc 0 attEd)) "ATTRIB")
                     (progn
                       ;; Top-level ATTRIB DXF 40 is already in WCS scaled units!
                       (setq h (if (assoc 40 attEd) (float (cdr (assoc 40 attEd))) 0.0))
                       (if (and (>= h minH) (<= h maxH)) (setq txtHs (cons h txtHs)))
                     )
                   )
                   (setq attSub (entnext attSub))
                 )
               )
             )
             (setq subRes (so:collect-block-txtheights (cdr (assoc 2 ed)) bScale hasAtt 1))
             (foreach h (car subRes)
               (if (and (>= h minH) (<= h maxH)) (setq txtHs (cons h txtHs)))
             )
             (foreach h (cadr subRes)
               (if (and (>= h minH) (<= h maxH)) (setq dimHs (cons h dimHs)))
             ))
          )
          (setq i (1+ i))
        )
      )
    )
    (cond
      (txtHs (so:mode-height txtHs bucket))
      (dimHs (so:mode-height dimHs bucket))
      (t     nil)
    )
  )

  ;; Computes precision-safe Shoelace area centroid (shifted to local origin x0,y0
  ;; to eliminate floating-point cancellation on large surveyed RSO/Cassini coordinates!)
  (defun so:col-centroid-bboxes (wcsPts closedFlag handle ent / n xs ys minX maxX minY maxY
                                                                x0 y0 aSum cxSum cySum i p1 p2
                                                                dx1 dy1 dx2 dy2 cross cx cy)
    (setq n (length wcsPts))
    (if (>= n 3)
      (progn
        (setq xs   (mapcar 'car  wcsPts)
              ys   (mapcar 'cadr wcsPts)
              minX (apply 'min xs) maxX (apply 'max xs)
              minY (apply 'min ys) maxY (apply 'max ys))
        (if (and (> (- maxX minX) 1e-4)
                 (> (- maxY minY) 1e-4)
                 (or closedFlag
                     (and (>= n 4)
                          (<= (distance (list (car (car wcsPts)) (cadr (car wcsPts)))
                                        (list (car (last wcsPts)) (cadr (last wcsPts))))
                              (* 0.05 (min (- maxX minX) (- maxY minY)))))))
          (progn
            (setq x0    (float (car (car wcsPts)))
                  y0    (float (cadr (car wcsPts)))
                  aSum  0.0 cxSum 0.0 cySum 0.0 i 0)
            (while (< i n)
              (setq p1    (nth i wcsPts)
                    p2    (nth (rem (1+ i) n) wcsPts)
                    dx1   (- (float (car p1))  x0)
                    dy1   (- (float (cadr p1)) y0)
                    dx2   (- (float (car p2))  x0)
                    dy2   (- (float (cadr p2)) y0)
                    cross (- (* dx1 dy2) (* dx2 dy1))
                    aSum  (+ aSum cross)
                    cxSum (+ cxSum (* (+ dx1 dx2) cross))
                    cySum (+ cySum (* (+ dy1 dy2) cross))
                    i     (1+ i))
            )
            (if (> (abs aSum) 1e-6)
              (setq cx (+ x0 (/ cxSum (* 3.0 aSum)))
                    cy (+ y0 (/ cySum (* 3.0 aSum))))
              (setq cx (/ (+ minX maxX) 2.0)
                    cy (/ (+ minY maxY) 2.0))
            )
            (list (list cx cy) (list minX minY) (list maxX maxY) handle ent)
          )
        )
      )
    )
  )

  ;; Extracts Column exact geometric center ("center of the middle") + WCS bbox + handle
  ;; Returns (list (cx cy) (minX minY) (maxX maxY) handle ent) or nil
  (defun so:get-col-info (ent / ed typ handle flag pts pair elev heavyInfo minX minY maxX maxY
                                cen r cx cy vla pMin pMax)
    (setq ed     (entget ent)
          typ    (cdr (assoc 0 ed))
          handle (cdr (assoc 5 ed)))
    (cond
      ((= typ "LWPOLYLINE")
       (setq elev (if (assoc 38 ed) (cdr (assoc 38 ed)) 0.0)
             flag (if (assoc 70 ed) (cdr (assoc 70 ed)) 0)
             pts  nil)
       (foreach pair ed
         (if (= (car pair) 10)
           (setq pts (cons (trans (list (cadr pair) (caddr pair) elev) ent 0) pts))
         )
       )
       (so:col-centroid-bboxes (reverse pts) (= (logand flag 1) 1) handle ent))

      ((= typ "POLYLINE")
       (setq heavyInfo (so:read-heavy-poly-pts ent T))
       (so:col-centroid-bboxes (nth 0 heavyInfo) (nth 2 heavyInfo) handle ent))

      ((= typ "CIRCLE")
       (setq cen (trans (cdr (assoc 10 ed)) ent 0)
             r   (float (cdr (assoc 40 ed)))
             cx  (car cen)
             cy  (cadr cen))
       (if (> r 1e-4)
         (list (list cx cy) (list (- cx r) (- cy r)) (list (+ cx r) (+ cy r)) handle ent)
       ))

      ((= typ "INSERT")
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

  ;; Exact ray-to-gridline intersection along measurement direction (dirX, dirY) from (cx, cy)
  ;; Returns (list absDist footPt) if intersection falls within gridline span + overhang, else nil
  (defun so:ray-grid-hit (cx cy dirX dirY g overhang / p1 ux uy nx ny segLen denom tRay hitX hitY proj)
    (setq p1     (nth 0 g)
          ux     (nth 2 g)
          uy     (nth 3 g)
          nx     (nth 4 g)
          ny     (nth 5 g)
          segLen (nth 6 g)
          denom  (so:dot dirX dirY nx ny))
    (if (> (abs denom) 0.25)
      (progn
        (setq tRay (/ (so:dot (- (car p1) cx) (- (cadr p1) cy) nx ny) denom)
              hitX (+ cx (* tRay dirX))
              hitY (+ cy (* tRay dirY))
              proj (so:dot (- hitX (car p1)) (- hitY (cadr p1)) ux uy))
        (if (and (>= proj (- overhang))
                 (<= proj (+ segLen overhang)))
          (list (abs tRay) (list hitX hitY))
          nil
        )
      )
      nil
    )
  )

  ;; Creates an exact Rotated Dimension (AcDbRotatedDimension) on dimLayer with dimStyle,
  ;; enforcing targetDimTxt (Grid Layer text height) via both ACAD DSTYLE XDATA and ActiveX!
  (defun so:make-rot-dim (pt13 pt14 dimLinePt rotRad dimLayer dimStyle dTxtOverride txStyHandle colHandle kind
                          / dstyleXd dEnt vlaDim)
    (setq dstyleXd
      (append
        (list "ACAD"
              '(1000 . "DSTYLE")
              '(1002 . "{")
              '(1070 . 140)
              (cons 1040 (float dTxtOverride)))
        (if txStyHandle
          (list '(1070 . 340) (cons 1005 txStyHandle))
          nil
        )
        (list '(1002 . "}"))
      )
    )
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
            (list -3
              dstyleXd
              (list "JRK_SETOUT"
                (cons 1000 colHandle)
                (cons 1000 kind)
              )
            )
          )
        )
      (progn
        (setq dEnt (entlast))
        ;; Trigger immediate C++ dimension block rebuild at exact target text height when VLA is present
        (if (and (boundp 'vlax-ename->vla-object) (boundp 'vla-put-TextHeight))
          (progn
            (setq vlaDim (vl-catch-all-apply 'vlax-ename->vla-object (list dEnt)))
            (if (and vlaDim (not (vl-catch-all-error-p vlaDim)))
              (vl-catch-all-apply 'vla-put-TextHeight (list vlaDim (float dTxtOverride)))
            )
          )
        )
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
                 " | Text Height: " (if *setout:txtHeight* (rtos *setout:txtHeight* 2 1) "Auto (Grid Layer)")
                 " | Crosshair: " *setout:crosshair*))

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

       (setq rVal (getreal (strcat "\n  Dimension Text Height (0 = Auto follow Grid Layer) <"
                                   (if *setout:txtHeight* (rtos *setout:txtHeight* 2 1) "Auto (Grid Layer)") ">: ")))
       (if rVal (setq *setout:txtHeight* (if (<= rVal 0.0) nil rVal)))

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
                colRefPt     (nth 0 (car cols))
                effZeroTol   (if *setout:zeroTol*   *setout:zeroTol*   (* 1.0 unitScale))
                effMaxSearch (if *setout:maxSearch* *setout:maxSearch* (* 12000.0 unitScale))
                effDimStyle  (so:resolve-dimstyle)
                effDimScale  (so:eff-dimscale effDimStyle)
                effArr       (so:eff-arrow-size effDimStyle)
                gridTxtH     (so:detect-grid-text-height escGridLay unitScale))

          ;; Resolve Dimension Text Height: Manual override -> Auto Grid Layer -> DimStyle fallback
          (cond
            (*setout:txtHeight*
             (setq effTxtHeight (float *setout:txtHeight*)
                   txtHeightSrc "Manual Setting"))
            (gridTxtH
             (setq effTxtHeight gridTxtH
                   txtHeightSrc (strcat "Auto from Grid Layer \"" gridLayer "\"")))
            (t
             (setq effTxtHeight (so:eff-dimstyle-txtheight effDimStyle)
                   txtHeightSrc (strcat "DimStyle \"" effDimStyle "\" Default")))
          )
          (setq targetDimTxt (/ effTxtHeight (max 1e-6 effDimScale))
                zeroTxStyH   (so:ensure-unfixed-txstyle effDimStyle effTxtHeight)
                effDimGap    (if *setout:dimGap*
                               *setout:dimGap*
                               (max (* 260.0 unitScale) (* 2.0 effArr) (* 1.35 effTxtHeight))))

          ;; Collect ALL Grid entities on gridLayer across active tab (supports nested GRID blocks & XLINEs!)
          (setq ssAllGrids
            (ssget "_X" (list '(0 . "LINE,LWPOLYLINE,POLYLINE,XLINE,RAY,INSERT")
                              (cons 8 escGridLay)
                              (cons 410 curTab))))

          (if (or (null ssAllGrids) (= (sslength ssAllGrids) 0))
            (princ (strcat "\n[SETOUT] No grid lines or grid blocks found on layer \"" gridLayer "\"."))
            (progn
              (setq gridAxes (so:collect-grid-axes ssAllGrids unitScale colRefPt))
              (if (null gridAxes)
                (princ (strcat "\n[SETOUT] Could not extract straight gridlines from layer \"" gridLayer "\"."))
                (progn
                  ;; Separate gridlines into Horizontal-ish (Axis 1) & Vertical-ish (Axis 2) families.
                  ;; Fold primaryAng strictly into [-pi/4, +pi/4) so (uxH, uyH) ALWAYS points RIGHT (+X)
                  ;; and (uxV, uyV) ALWAYS points UP (+Y), with zero wrap-around discontinuity near 0/pi!
                  (setq gridAxes   (vl-sort gridAxes '(lambda (a b) (> (nth 6 a) (nth 6 b))))
                        primaryAng (so:norm-angle-pi (nth 7 (car gridAxes))))
                  (cond
                    ((>= primaryAng (* 0.75 pi)) (setq primaryAng (- primaryAng pi)))
                    ((>= primaryAng (* 0.25 pi)) (setq primaryAng (- primaryAng (* 0.5 pi))))
                  )
                  (setq perpAng (so:norm-angle-pi (+ primaryAng (* 0.5 pi))))

                  (setq hGrids nil vGrids nil)
                  (foreach g gridAxes
                    (cond
                      ((<= (so:ang-diff-pi (nth 7 g) primaryAng) 0.35)
                       (setq hGrids (cons g hGrids)))
                      ((<= (so:ang-diff-pi (nth 7 g) perpAng) 0.35)
                       (setq vGrids (cons g vGrids)))
                    )
                  )

                  ;; Validate intersecting structural gridlines (keeps Continuous/ByLayer grids
                  ;; that cross orthogonal grids while rejecting isolated header banner lines!)
                  (setq filteredPair (so:filter-intersecting-grids hGrids vGrids unitScale)
                        hGrids       (car filteredPair)
                        vGrids       (cadr filteredPair))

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

                  ;; Start single UNDO transaction, activate target DimStyle + Grid Text Height & clear old SETOUT dims
                  (vl-catch-all-apply '(lambda () (command "_.UNDO" "_Begin")))
                  (setq undoStarted T)
                  (setvar "OSMODE" 0)
                  (if (/= (strcase (getvar "DIMSTYLE")) (strcase effDimStyle))
                    (vl-catch-all-apply '(lambda () (command "_.-DIMSTYLE" "_Restore" effDimStyle)))
                  )
                  (vl-catch-all-apply '(lambda () (setvar "DIMTXT" targetDimTxt)))
                  (so:ensure-layer *setout:dimLayer* 7)
                  (so:clear-old-dims (mapcar '(lambda (c) (nth 3 c)) cols))

                  (setq cntCols   0
                        cntDimX   0
                        cntDimY   0
                        cntOnGrid 0
                        cntOrphan 0
                        cntCross  0)

                  ;; ===========================================================
                  ;; 3. AUTO-SEARCH NEAREST INTERSECTION GRID & PLACE DIMS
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

                    ;; --- A. Search Strictly Nearest Vertical Gridline -> Horizontal Setting-Out Dim ---
                    (setq bestV nil bestDistV 1e99 bestFootV nil)
                    (foreach g vGrids
                      (setq hit (so:ray-grid-hit cx cy uxH uyH g (* 2500.0 unitScale)))
                      (if (and hit (< (setq hitDist (car hit)) bestDistV))
                        (setq bestDistV hitDist
                              bestV     g
                              bestFootV (cadr hit))
                      )
                    )

                    ;; --- B. Search Strictly Nearest Horizontal Gridline -> Vertical Setting-Out Dim ---
                    (setq bestH nil bestDistH 1e99 bestFootH nil)
                    (foreach g hGrids
                      (setq hit (so:ray-grid-hit cx cy uxV uyV g (* 2500.0 unitScale)))
                      (if (and hit (< (setq hitDist (car hit)) bestDistH))
                        (setq bestDistH hitDist
                              bestH     g
                              bestFootH (cadr hit))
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
                              (so:make-rot-dim ptA ptB dimPt primaryAng *setout:dimLayer* effDimStyle targetDimTxt zeroTxStyH cHandle "DIM_X")
                              (so:make-rot-dim ptB ptA dimPt primaryAng *setout:dimLayer* effDimStyle targetDimTxt zeroTxStyH cHandle "DIM_X")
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
                              (so:make-rot-dim ptA ptB dimPt (+ primaryAng (* 0.5 pi)) *setout:dimLayer* effDimStyle targetDimTxt zeroTxStyH cHandle "DIM_Y")
                              (so:make-rot-dim ptB ptA dimPt (+ primaryAng (* 0.5 pi)) *setout:dimLayer* effDimStyle targetDimTxt zeroTxStyH cHandle "DIM_Y")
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
                  (if (and oldDimTxt (> oldDimTxt 0.0) (> (abs (- (getvar "DIMTXT") oldDimTxt)) 1e-6))
                    (vl-catch-all-apply '(lambda () (setvar "DIMTXT" oldDimTxt)))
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
                  (princ (strcat "\n  Dim Text Height      : "
                                 (rtos effTxtHeight 2 (if (< unitScale 0.1) 3 1))
                                 " (" txtHeightSrc ")"))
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
