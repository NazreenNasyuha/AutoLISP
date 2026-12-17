;;; ==========================================================================
;;; SYSTEM      : Civil & Infrastructure CAD Automation Suite
;;; MODULE      : tbox.lsp
;;; COMMAND     : TBOX (Aliases: HOUSECOUNT, BLKCOUNT, FTAREA)
;;; DESCRIPTION : Automated Block Counter, Size Detector & Circled Numbering (v4.0)
;;;               - Counts CAD Blocks (INSERT, incl. Dynamic Blocks) or Closed Polylines
;;;               - Detects TRUE unrotated block size (Width x Length) even if rotated
;;;               - Stamps sequential numbers (1, 2, 3...) INSIDE a Circle at each center
;;;               - Stamps the block size (e.g. 20' x 70' or 6.10m x 21.34m) below circle
;;;               - Prints a grouped Block Name + Size + Qty Audit Table to Command Line
;;;               - Optional 1-click CAD Summary Table placement + 4-Layer Clipboard Copy
;;; COMPATIBILITY: Universal (AutoCAD, AutoCAD LT 2024+, GstarCAD, ZWCAD, BricsCAD)
;;; ==========================================================================

(vl-load-com)

(defun c:tbox ( / *error* oldCmd oldOs oldDimzin oldDyn undoStarted
                  ;; --- settings ---
                  startNum curNum padLen numPrefix
                  dwgUnitsMode sizeDispMode showSizeOnEach
                  sortMode customRad customTxtHgt tagLayer
                  ;; --- helpers ---
                  tb:esc-filter tb:fmt-dec tb:fmt-clean tb:fmt-int-pad
                  tb:copy-clip tb:ensure-layer tb:draw-circle tb:draw-text
                  tb:get-eff-name tb:get-block-local-dims tb:get-insert-info
                  tb:get-poly-pts-wcs tb:get-poly-info tb:fmt-size
                  tb:sort-items tb:draw-summary-table
                  ;; --- state variables ---
                  selMode donePick sampleEnt sampleEd sampleType sampleName
                  ss i ent ed typ items item info
                  rawMinDims medDim unitsPerM unitsPerFt
                  cirRad txtHgt cen numStr sizeStr labelKey
                  summaryList existingEntry entry totCount tblPt clipStr
                  ans nVal rVal )

  ;; =========================================================================
  ;; 1. DEFAULT SETTINGS (Adjustable Live on Command Line)
  ;; =========================================================================
  (setq startNum       1            ;; Starting number inside circle (1, 2, 3...)
        padLen         1            ;; Zero-padding width (1 -> 1, 2...; 2 -> 01, 02...)
        numPrefix      ""           ;; Optional prefix inside circle (e.g. "" or "B")
        dwgUnitsMode   "AUTO"       ;; "AUTO" (detects mm vs m), "MM" (1m=1000), or "M" (1m=1)
        sizeDispMode   "FEET"       ;; "FEET" (20' x 70'), "METERS" (6.10m x 21.34m), "MM", "BOTH"
        showSizeOnEach "Yes"        ;; "Yes" = stamp block size below each circled number
        sortMode       "ROW"        ;; "ROW" (Top-to-Bottom, Left-to-Right), "COL", "SELECT"
        customRad      nil          ;; Auto-scaled from block size if nil
        customTxtHgt   nil          ;; Auto-scaled from circle radius if nil
        tagLayer       "TBOX-COUNT" ;; Output layer for circles, numbers & size labels
        undoStarted    nil)

  (setq oldCmd    (getvar "CMDECHO")
        oldOs     (getvar "OSMODE")
        oldDimzin (getvar "DIMZIN")
        oldDyn    (getvar "DYNMODE"))
  (setvar "CMDECHO" 0)
  (setvar "DIMZIN" 0)

  (defun *error* (msg)
    (if undoStarted
      (progn
        (if (boundp 'command-s)
          (vl-catch-all-apply '(lambda () (command-s "_.UNDO" "_End")))
          (vl-catch-all-apply '(lambda () (command "_.UNDO" "_End")))
        )
        (setq undoStarted nil)
      )
    )
    (if oldDyn    (setvar "DYNMODE" oldDyn))
    (if oldDimzin (setvar "DIMZIN" oldDimzin))
    (if oldOs     (setvar "OSMODE" oldOs))
    (if oldCmd    (setvar "CMDECHO" oldCmd))
    (if (and msg (not (member (strcase msg) '("CONSOLE BREAK" "FUNCTION CANCELLED" "QUIT / EXIT ABORT"))))
      (princ (strcat "\n[TBOX Error]: " msg))
    )
    (princ)
  )

  ;; =========================================================================
  ;; 2. SUITE-COMPLIANT UTILITY & 4-LAYER CLIPBOARD HELPERS
  ;; =========================================================================
  (defun tb:esc-filter (str / idx ch out)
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

  (defun tb:fmt-int-pad (n pad / s)
    (setq s (itoa n))
    (while (< (strlen s) pad)
      (setq s (strcat "0" s))
    )
    s
  )

  (defun tb:fmt-dec (val dec / s dotPos fracLen)
    (setvar "DIMZIN" 0)
    (setq s (rtos (if (numberp val) val 0.0) 2 dec))
    (if (= (substr s 1 1) ".") (setq s (strcat "0" s)))
    (if (= (substr s 1 2) "-.") (setq s (strcat "-0." (substr s 3))))
    (if (> dec 0)
      (progn
        (setq dotPos (vl-string-search "." s))
        (if (null dotPos)
          (progn
            (setq s (strcat s "."))
            (repeat dec (setq s (strcat s "0")))
          )
          (progn
            (setq fracLen (- (strlen s) dotPos 1))
            (while (< fracLen dec)
              (setq s (strcat s "0") fracLen (1+ fracLen))
            )
          )
        )
      )
    )
    s
  )

  ;; Clean dimension formatter: prints whole integer if within 0.05, else 1-2 decimals
  (defun tb:fmt-clean (val maxDec / rounded s)
    (setq rounded (fix (+ val 0.5)))
    (if (< (abs (- val rounded)) 0.05)
      (itoa rounded)
      (progn
        (setq s (tb:fmt-dec val maxDec))
        (while (and (> (strlen s) 1) (= (substr s (strlen s) 1) "0"))
          (setq s (substr s 1 (1- (strlen s))))
        )
        (if (= (substr s (strlen s) 1) ".")
          (setq s (substr s 1 (1- (strlen s))))
        )
        s
      )
    )
  )

  (defun tb:copy-clip (txt / html pw clip ok tmpDir tmp fh wsh cmd pid safeTxt k ch tmpEnt)
    (if (boundp 'jrk:copy-clip)
      (jrk:copy-clip txt)
      (progn
        (setq ok nil)
        ;; Layer 1: htmlfile COM
        (setq html (vl-catch-all-apply 'vlax-create-object (list "htmlfile")))
        (if (and html (not (vl-catch-all-error-p html)))
          (progn
            (setq pw (vl-catch-all-apply 'vlax-get (list html 'ParentWindow)))
            (if (and pw (not (vl-catch-all-error-p pw)))
              (progn
                (setq clip (vl-catch-all-apply 'vlax-get (list pw 'ClipboardData)))
                (if (and clip (not (vl-catch-all-error-p clip)))
                  (if (not (vl-catch-all-error-p (vl-catch-all-apply 'vlax-invoke (list clip 'setData "Text" txt))))
                    (setq ok T)
                  )
                )
              )
            )
            (vl-catch-all-apply 'vlax-release-object (list html))
          )
        )
        ;; Layer 2: WScript.Shell + clip.exe
        (if (not ok)
          (progn
            (setq tmpDir (cond ((getenv "TEMP")) ((getenv "TMP")) ((getvar "TEMPPREFIX")) (".")))
            (setq tmp (if (boundp 'vl-filename-mktemp)
                        (vl-filename-mktemp "jrk_clip_" tmpDir ".txt")
                        (strcat tmpDir "\\jrk_clip.txt")))
            (if (and tmp (setq fh (open tmp "w")))
              (progn
                (princ txt fh)
                (close fh)
                (setq cmd (strcat "cmd.exe /c clip < \"" tmp "\""))
                (setq wsh (vl-catch-all-apply 'vlax-create-object (list "WScript.Shell")))
                (if (and wsh (not (vl-catch-all-error-p wsh)))
                  (progn
                    (if (not (vl-catch-all-error-p (vl-catch-all-apply 'vlax-invoke (list wsh 'Run cmd 0 :vlax-true))))
                      (setq ok T)
                    )
                    (vl-catch-all-apply 'vlax-release-object (list wsh))
                  )
                )
                (if (boundp 'vl-file-delete) (vl-file-delete tmp))
              )
            )
          )
        )
        ;; Layer 3: startapp + clip.exe
        (if (and (not ok) (boundp 'startapp))
          (progn
            (setq safeTxt "" k 1)
            (while (<= k (strlen txt))
              (setq ch (substr txt k 1))
              (if (not (member ch '("\"" "&" "|" "<" ">" "^" "%" "\r" "\n")))
                (setq safeTxt (strcat safeTxt ch))
              )
              (setq k (1+ k))
            )
            (setq pid (vl-catch-all-apply 'startapp
                        (list "cmd.exe" (strcat "/c <nul set /p=\"" safeTxt "\" | clip"))))
            (if (and pid (not (vl-catch-all-error-p pid)) (numberp pid) (> pid 0))
              (setq ok T)
            )
          )
        )
        ;; Layer 4: Native CAD _.COPYCLIP
        (if (not ok)
          (if (entmake (list '(0 . "TEXT") '(10 0.0 0.0 0.0) '(40 . 1.0) (cons 1 txt)))
            (progn
              (setq tmpEnt (entlast))
              (vl-catch-all-apply '(lambda () (command "_.COPYCLIP" tmpEnt "")))
              (entdel tmpEnt)
              (setq ok T)
            )
          )
        )
        ok
      )
    )
  )

  (defun tb:ensure-layer (lay col)
    (if (not (tblsearch "LAYER" lay))
      (entmake (list '(0 . "LAYER")
                     '(100 . "AcDbSymbolTableRecord")
                     '(100 . "AcDbLayerTableRecord")
                     (cons 2 lay)
                     '(70 . 0)
                     (cons 62 col)
                     '(6 . "Continuous")))
    )
  )

  (defun tb:draw-circle (cen rad lay col)
    (entmake (list '(0 . "CIRCLE")
                   '(100 . "AcDbEntity")
                   (cons 8 lay)
                   (cons 62 col)
                   '(100 . "AcDbCircle")
                   (list 10 (car cen) (cadr cen) 0.0)
                   (cons 40 rad)))
  )

  (defun tb:draw-text (str pt hgt lay col)
    (entmake (list '(0 . "TEXT")
                   '(100 . "AcDbEntity")
                   (cons 8 lay)
                   (cons 62 col)
                   '(100 . "AcDbText")
                   (list 10 (car pt) (cadr pt) 0.0)
                   (cons 40 hgt)
                   (cons 1 str)
                   '(50 . 0.0)
                   '(41 . 0.85)
                   (cons 7 (getvar "TEXTSTYLE"))
                   '(72 . 1)
                   (list 11 (car pt) (cadr pt) 0.0)
                   '(100 . "AcDbText")
                   '(73 . 2)))
  )

  ;; =========================================================================
  ;; 3. TRUE UNROTATED BLOCK & POLYLINE SIZE + CENTER ENGINE
  ;; =========================================================================
  (defun tb:get-eff-name (ent / vla nm)
    (setq nm (cdr (assoc 2 (entget ent))))
    (setq vla (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
    (if (and vla (not (vl-catch-all-error-p vla)) (vlax-property-available-p vla 'EffectiveName))
      (progn
        (setq nm (vl-catch-all-apply 'vlax-get-property (list vla 'EffectiveName)))
        (if (or (vl-catch-all-error-p nm) (/= (type nm) 'STR) (= nm ""))
          (setq nm (cdr (assoc 2 (entget ent))))
        )
      )
    )
    nm
  )

  ;; Scans block definition geometry in local block space (rotation-independent!)
  (defun tb:get-block-local-dims (blkName / tblEnt sub subEd subTyp minX maxX minY maxY
                                            add-pt p p2 r vSub vEd)
    (defun add-pt (pt / x y)
      (if (and pt (listp pt) (numberp (car pt)) (numberp (cadr pt)))
        (progn
          (setq x (float (car pt)) y (float (cadr pt)))
          (if (or (null minX) (< x minX)) (setq minX x))
          (if (or (null maxX) (> x maxX)) (setq maxX x))
          (if (or (null minY) (< y minY)) (setq minY y))
          (if (or (null maxY) (> y maxY)) (setq maxY y))
        )
      )
    )
    (setq minX nil maxX nil minY nil maxY nil)
    (if (and blkName (setq tblEnt (tblobjname "BLOCK" blkName)))
      (progn
        (setq sub (entnext tblEnt))
        (while sub
          (setq subEd  (entget sub)
                subTyp (cdr (assoc 0 subEd)))
          (cond
            ((= subTyp "LINE")
             (add-pt (cdr (assoc 10 subEd)))
             (add-pt (cdr (assoc 11 subEd))))
            ((= subTyp "LWPOLYLINE")
             (foreach pair subEd
               (if (= (car pair) 10) (add-pt (cdr pair)))
             ))
            ((= subTyp "POLYLINE")
             (setq vSub (entnext sub))
             (while (and vSub (/= (cdr (assoc 0 (setq vEd (entget vSub)))) "SEQEND"))
               (if (= (cdr (assoc 0 vEd)) "VERTEX")
                 (add-pt (cdr (assoc 10 vEd)))
               )
               (setq vSub (entnext vSub))
             ))
            ((or (= subTyp "CIRCLE") (= subTyp "ARC"))
             (setq p (cdr (assoc 10 subEd))
                   r (cdr (assoc 40 subEd)))
             (if (and p r)
               (progn
                 (add-pt (list (- (car p) r) (- (cadr p) r)))
                 (add-pt (list (+ (car p) r) (+ (cadr p) r)))
               )
             ))
            ((or (= subTyp "SOLID") (= subTyp "3DFACE"))
             (foreach code '(10 11 12 13)
               (if (setq p2 (cdr (assoc code subEd))) (add-pt p2))
             ))
          )
          (setq sub (entnext sub))
        )
      )
    )
    (if (and minX maxX minY maxY)
      (list (- maxX minX) (- maxY minY) (/ (+ minX maxX) 2.0) (/ (+ minY maxY) 2.0))
      nil
    )
  )

  ;; Returns (list ent effName cen w h areaRaw) for an INSERT block
  (defun tb:get-insert-info (ent / ed rawName effName sx sy rot insPt loc
                                   w h lcx lcy cosR sinR cen
                                   vla pMin pMax bbW bbH)
    (setq ed      (entget ent)
          rawName (cdr (assoc 2 ed))
          effName (tb:get-eff-name ent)
          sx      (abs (cond ((cdr (assoc 41 ed))) (1.0)))
          sy      (abs (cond ((cdr (assoc 42 ed))) (1.0)))
          rot     (cond ((cdr (assoc 50 ed))) (0.0))
          insPt   (trans (cdr (assoc 10 ed)) ent 0)
          loc     (tb:get-block-local-dims rawName)
          w       0.0
          h       0.0
          cen     nil)

    ;; Compute true WCS center via BoundingBox first
    (setq *tb_min* nil *tb_max* nil)
    (setq vla (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
    (if (and vla (not (vl-catch-all-error-p vla))
             (not (vl-catch-all-error-p
                    (vl-catch-all-apply '(lambda () (vla-getboundingbox vla '*tb_min* '*tb_max*)))))
             *tb_min* *tb_max*)
      (progn
        (setq pMin (vl-catch-all-apply 'vlax-safearray->list (list *tb_min*))
              pMax (vl-catch-all-apply 'vlax-safearray->list (list *tb_max*)))
        (if (and (listp pMin) (listp pMax))
          (setq cen (list (/ (+ (car pMin) (car pMax)) 2.0)
                          (/ (+ (cadr pMin) (cadr pMax)) 2.0)
                          0.0)
                bbW (abs (- (car pMax) (car pMin)))
                bbH (abs (- (cadr pMax) (cadr pMin))))
        )
      )
    )
    (setq *tb_min* nil *tb_max* nil)

    ;; Prefer rotation-proof local block dimensions * scale
    (if (and loc (> (nth 0 loc) 1.0e-4) (> (nth 1 loc) 1.0e-4))
      (progn
        (setq w (* (nth 0 loc) sx)
              h (* (nth 1 loc) sy))
        (if (null cen)
          (progn
            (setq lcx  (* (nth 2 loc) (cond ((cdr (assoc 41 ed))) (1.0)))
                  lcy  (* (nth 3 loc) (cond ((cdr (assoc 42 ed))) (1.0)))
                  cosR (cos rot)
                  sinR (sin rot)
                  cen  (list (+ (car insPt) (- (* lcx cosR) (* lcy sinR)))
                             (+ (cadr insPt) (+ (* lcx sinR) (* lcy cosR)))
                             0.0))
          )
        )
      )
      ;; Fallback to bounding box dimensions (for nested/complex blocks)
      (progn
        (if (and bbW bbH)
          (setq w bbW h bbH)
        )
        (if (null cen) (setq cen (list (car insPt) (cadr insPt) 0.0)))
      )
    )

    ;; Normalize so Width <= Length consistently
    (list ent effName cen (min w h) (max w h) (* w h))
  )

  ;; Polyline vertex extractor in WCS
  (defun tb:get-poly-pts-wcs (ent / ed typ pts wcsPt sub subEd)
    (setq ed (entget ent) typ (cdr (assoc 0 ed)) pts nil)
    (cond
      ((= typ "LWPOLYLINE")
       (foreach item ed
         (if (= (car item) 10)
           (progn
             (setq wcsPt (trans (list (cadr item) (caddr item) 0.0) ent 0))
             (setq pts (append pts (list (list (car wcsPt) (cadr wcsPt) 0.0))))
           )
         )
       ))
      ((= typ "POLYLINE")
       (setq sub (entnext ent))
       (while (and sub (/= (cdr (assoc 0 (setq subEd (entget sub)))) "SEQEND"))
         (if (= (cdr (assoc 0 subEd)) "VERTEX")
           (progn
             (setq wcsPt (trans (cdr (assoc 10 subEd)) sub 0))
             (setq pts (append pts (list (list (car wcsPt) (cadr wcsPt) 0.0))))
           )
         )
         (setq sub (entnext sub))
       ))
    )
    (if (and (>= (length pts) 2) (< (distance (car pts) (last pts)) 1.0e-6))
      (setq pts (reverse (cdr (reverse pts))))
    )
    pts
  )

  ;; Returns (list ent "POLYLINE" cen w h areaRaw) using longest-edge OBB
  (defun tb:get-poly-info (ent / pts n k p1 p2 d maxD ang cosA sinA
                                 minU maxU minV maxV u v w h
                                 areaSum cxSum cySum cross cx cy cen lay)
    (setq pts (tb:get-poly-pts-wcs ent)
          n   (length pts)
          lay (cdr (assoc 8 (entget ent))))
    (if (< n 3)
      nil
      (progn
        ;; Find longest edge angle for rotation-proof Width x Length
        (setq maxD -1.0 ang 0.0 k 0)
        (while (< k n)
          (setq p1 (nth k pts)
                p2 (nth (rem (1+ k) n) pts)
                d  (distance p1 p2))
          (if (> d maxD)
            (setq maxD d ang (angle p1 p2))
          )
          (setq k (1+ k))
        )
        (setq cosA (cos ang) sinA (sin ang)
              minU nil maxU nil minV nil maxV nil)
        (foreach p1 pts
          (setq u (+ (* (car p1) cosA) (* (cadr p1) sinA))
                v (+ (* (- (car p1)) sinA) (* (cadr p1) cosA)))
          (if (or (null minU) (< u minU)) (setq minU u))
          (if (or (null maxU) (> u maxU)) (setq maxU u))
          (if (or (null minV) (< v minV)) (setq minV v))
          (if (or (null maxV) (> v maxV)) (setq maxV v))
        )
        (setq w (- maxU minU) h (- maxV minV))

        ;; Shoelace centroid & area
        (setq areaSum 0.0 cxSum 0.0 cySum 0.0 k 0)
        (while (< k n)
          (setq p1      (nth k pts)
                p2      (nth (rem (1+ k) n) pts)
                cross   (- (* (car p1) (cadr p2)) (* (car p2) (cadr p1)))
                areaSum (+ areaSum cross)
                cxSum   (+ cxSum (* (+ (car p1) (car p2)) cross))
                cySum   (+ cySum (* (+ (cadr p1) (cadr p2)) cross))
                k       (1+ k))
        )
        (if (> (abs areaSum) 1.0e-8)
          (setq cx (/ cxSum (* 3.0 areaSum))
                cy (/ cySum (* 3.0 areaSum)))
          (setq cx (/ (apply '+ (mapcar 'car pts)) (float n))
                cy (/ (apply '+ (mapcar 'cadr pts)) (float n)))
        )
        (setq cen (list cx cy 0.0))
        (list ent (strcat "POLY (" lay ")") cen (min w h) (max w h) (/ (abs areaSum) 2.0))
      )
    )
  )

  ;; Formats block size cleanly according to sizeDispMode
  (defun tb:fmt-size (wRaw hRaw uPerM uPerFt mode / wFt hFt wM hM)
    (setq wFt (/ wRaw uPerFt)
          hFt (/ hRaw uPerFt)
          wM  (/ wRaw uPerM)
          hM  (/ hRaw uPerM))
    (cond
      ((= mode "METERS")
       (strcat (tb:fmt-clean wM 2) "m x " (tb:fmt-clean hM 2) "m"))
      ((= mode "MM")
       (strcat (itoa (fix (+ (* wM 1000.0) 0.5))) " x " (itoa (fix (+ (* hM 1000.0) 0.5))) "mm"))
      ((= mode "BOTH")
       (strcat (tb:fmt-clean wFt 1) "' x " (tb:fmt-clean hFt 1) "' ("
               (tb:fmt-clean wM 2) "x" (tb:fmt-clean hM 2) "m)"))
      (T ;; "FEET"
       (strcat (tb:fmt-clean wFt 1) "' x " (tb:fmt-clean hFt 1) "'"))
    )
  )

  ;; Sorts collected block items spatially for clean numbering
  (defun tb:sort-items (lst mode tol / )
    (cond
      ((= mode "SELECT") (reverse lst))
      ((= mode "COL")
       (vl-sort lst
         '(lambda (a b / ca cb)
            (setq ca (nth 2 a) cb (nth 2 b))
            (if (< (abs (- (car ca) (car cb))) tol)
              (> (cadr ca) (cadr cb))
              (< (car ca) (car cb))
            ))))
      (T ;; "ROW": Top-to-Bottom, Left-to-Right
       (vl-sort lst
         '(lambda (a b / ca cb)
            (setq ca (nth 2 a) cb (nth 2 b))
            (if (< (abs (- (cadr ca) (cadr cb))) tol)
              (< (car ca) (car cb))
              (> (cadr ca) (cadr cb))
            ))))
    )
  )

  ;; Draws a crisp CAD Summary Table at user-picked point
  (defun tb:draw-summary-table (pt rows totCnt hgt lay / curY lineStep rowStr)
    (setq lineStep (* hgt 2.0)
          curY     (cadr pt))
    (tb:draw-text (strcat "BLOCK COUNT SUMMARY (TOTAL: " (itoa totCnt) ")")
                  (list (car pt) curY 0.0) (* hgt 1.15) lay 2)
    (setq curY (- curY (* lineStep 1.2)))
    (foreach r rows
      (setq rowStr (strcat (nth 0 r) "  |  " (nth 1 r) "  |  QTY: " (itoa (nth 2 r))))
      (tb:draw-text rowStr (list (car pt) curY 0.0) hgt lay 7)
      (setq curY (- curY lineStep))
    )
  )

  ;; =========================================================================
  ;; 4. MAIN INTERACTIVE WORKFLOW
  ;; =========================================================================
  (princ "\n==================================================================")
  (princ "\n  TBOX v4.0 : Block Counter, Size Detector & Circled Numbering")
  (princ "\n  - Counts CAD Blocks (INSERT) or Closed Polylines")
  (princ "\n  - Stamps Circled Number (1, 2, 3...) + True Block Size")
  (princ "\n==================================================================")

  (setq ss nil donePick nil)
  (while (not donePick)
    (princ (strcat "\n[Settings] Start:" (itoa startNum)
                   " | Size:" sizeDispMode
                   " | StampSize:" showSizeOnEach
                   " | Sort:" sortMode
                   " | Radius:" (if customRad (tb:fmt-clean customRad 2) "Auto")))
    (initget "Select Match Start Size Stamp Sort Radius Units Exit")
    (setq ans (getkword "\nMode [Select window / Match sample block / Start / Size / Stamp / Sort / Radius / Units / Exit] <Select>: "))
    (if (null ans) (setq ans "Select"))

    (cond
      ((= ans "Exit")
       (setq donePick T ss nil))

      ((= ans "Start")
       (initget 6)
       (setq nVal (getint (strcat "\nStarting block number <" (itoa startNum) ">: ")))
       (if nVal (setq startNum nVal)))

      ((= ans "Size")
       (initget "Feet Meters MM Both")
       (setq ans (getkword "\nBlock size display [Feet (20'x70') / Meters (6.1x21.3m) / MM / Both] <Feet>: "))
       (setq sizeDispMode
         (cond ((= ans "Meters") "METERS")
               ((= ans "MM")     "MM")
               ((= ans "Both")   "BOTH")
               (T                "FEET"))))

      ((= ans "Stamp")
       (setq showSizeOnEach (if (= showSizeOnEach "Yes") "No" "Yes"))
       (princ (strcat "\n>> Stamp size text below each circle: " showSizeOnEach)))

      ((= ans "Sort")
       (initget "Row Col Selection")
       (setq ans (getkword "\nNumbering order [Row (Top-Down) / Col (Left-Right) / Selection] <Row>: "))
       (setq sortMode
         (cond ((= ans "Col")       "COL")
               ((= ans "Selection") "SELECT")
               (T                   "ROW"))))

      ((= ans "Radius")
       (initget 2)
       (setq rVal (getreal "\nEnter fixed circle radius (or Enter for Auto-fit): "))
       (setq customRad (if (and rVal (> rVal 0.0)) rVal nil)))

      ((= ans "Units")
       (initget "Auto Millimeters Meters")
       (setq ans (getkword "\nDrawing units [Auto / Millimeters (1m=1000) / Meters (1m=1)] <Auto>: "))
       (setq dwgUnitsMode
         (cond ((= ans "Millimeters") "MM")
               ((= ans "Meters")      "M")
               (T                     "AUTO"))))

      ((= ans "Match")
       (setq sampleEnt (car (entsel "\nPick ONE sample Block to count all matching blocks: ")))
       (if sampleEnt
         (progn
           (setq sampleEd   (entget sampleEnt)
                 sampleType (cdr (assoc 0 sampleEd)))
           (if (= sampleType "INSERT")
             (progn
               (setq sampleName (tb:get-eff-name sampleEnt))
               (princ (strcat "\nScanning active space for all [" sampleName "] blocks..."))
               (setq ss (ssget "_X" (list '(0 . "INSERT")
                                          (cons 410 (tb:esc-filter (getvar "CTAB"))))))
               ;; Filter selection set to matching EffectiveName (Dynamic Block safe!)
               (if ss
                 (progn
                   (setq items nil i 0)
                   (while (< i (sslength ss))
                     (setq ent (ssname ss i))
                     (if (= (strcase (tb:get-eff-name ent)) (strcase sampleName))
                       (if (setq info (tb:get-insert-info ent))
                         (setq items (cons info items))
                       )
                     )
                     (setq i (1+ i))
                   )
                   (setq donePick T)
                 )
               )
             )
             (princ "\n>> Selected object is not a Block (INSERT). Please pick a Block.")
           )
         )
       ))

      ((= ans "Select")
       (princ "\nSelect Blocks (or Closed Polylines) to count & number: ")
       (setq ss (ssget '((0 . "INSERT,LWPOLYLINE,POLYLINE"))))
       (if ss
         (progn
           (setq items nil i 0)
           (while (< i (sslength ss))
             (setq ent (ssname ss i)
                   typ (cdr (assoc 0 (entget ent))))
             (setq info
               (cond
                 ((= typ "INSERT") (tb:get-insert-info ent))
                 (T                (tb:get-poly-info ent))
               )
             )
             (if info (setq items (cons info items)))
             (setq i (1+ i))
           )
           (setq donePick T)
         )
         (princ "\n>> Nothing selected.")
       ))
    )
  )

  ;; =========================================================================
  ;; 5. STAMP CIRCLED NUMBERS + BLOCK SIZES + SUMMARY REPORT
  ;; =========================================================================
  (if (and items (> (length items) 0))
    (progn
      ;; Auto-detect drawing scale (mm vs m) from median block minimum dimension
      (setq rawMinDims (vl-sort (mapcar '(lambda (x) (nth 3 x)) items) '<))
      (setq medDim (nth (/ (length rawMinDims) 2) rawMinDims))
      (if (<= medDim 0.0) (setq medDim 1000.0))

      (cond
        ((= dwgUnitsMode "MM") (setq unitsPerM 1000.0 unitsPerFt 304.8))
        ((= dwgUnitsMode "M")  (setq unitsPerM 1.0    unitsPerFt 0.3048))
        (T
         (if (> medDim 200.0)
           (setq unitsPerM 1000.0 unitsPerFt 304.8)
           (setq unitsPerM 1.0    unitsPerFt 0.3048)
         ))
      )

      ;; Sort spatially using half of median block size as row tolerance
      (setq items (tb:sort-items items sortMode (* medDim 0.5)))

      (command "_.UNDO" "_Begin")
      (setq undoStarted T)
      (tb:ensure-layer tagLayer 4) ;; Bright Cyan layer for visibility

      (setq curNum startNum summaryList nil totCount 0)

      (foreach item items
        (setq cen     (nth 2 item)
              sizeStr (tb:fmt-size (nth 3 item) (nth 4 item) unitsPerM unitsPerFt sizeDispMode)
              numStr  (strcat numPrefix (tb:fmt-int-pad curNum padLen)))

        ;; Auto-size circle radius & text height neatly inside the block
        (setq cirRad
          (if customRad
            customRad
            (max (* (nth 3 item) 0.22) (* 0.45 unitsPerM))
          )
        )
        (setq txtHgt
          (if customTxtHgt
            customTxtHgt
            (* cirRad 0.90)
          )
        )

        ;; 1. Draw Circle around the block number (Yellow = 2)
        (tb:draw-circle cen cirRad tagLayer 2)
        ;; 2. Stamp Block Number centered INSIDE the circle (Cyan = 4)
        (tb:draw-text numStr cen txtHgt tagLayer 4)
        ;; 3. Stamp Block Size cleanly below the circle (White = 7)
        (if (= showSizeOnEach "Yes")
          (tb:draw-text sizeStr
                        (list (car cen) (- (cadr cen) (* cirRad 1.65)) 0.0)
                        (* txtHgt 0.72)
                        tagLayer
                        7)
        )

        ;; Accumulate grouped summary by (BlockName . Size)
        (setq labelKey (strcat (strcase (nth 1 item)) "|" sizeStr))
        (if (setq existingEntry (assoc labelKey summaryList))
          (setq summaryList
            (subst
              (list labelKey (nth 1 existingEntry) (nth 2 existingEntry) (1+ (nth 3 existingEntry)))
              existingEntry
              summaryList))
          (setq summaryList (cons (list labelKey (nth 1 item) sizeStr 1) summaryList))
        )

        (setq curNum   (1+ curNum)
              totCount (1+ totCount))
      )

      (setq summaryList (reverse summaryList))

      ;; Build and print Command-Line Block Count & Size Report
      (setq clipStr (strcat "TBOX Summary (Total: " (itoa totCount) ")"))
      (princ "\n================================================================")
      (princ "\n           TBOX v4.0 — BLOCK COUNT & SIZE SUMMARY               ")
      (princ "\n================================================================")
      (princ (strcat "\n  Drawing Scale : " (if (= unitsPerM 1000.0) "Millimeters (1m=1000)" "Meters (1m=1)")
                     " | Output Layer: " tagLayer))
      (princ "\n----------------------------------------------------------------")
      (princ "\n  BLOCK NAME / TYPE              SIZE (W x L)           QTY")
      (princ "\n  ----------------------------   --------------------   -----")
      (foreach entry summaryList
        (princ (strcat "\n  " (nth 1 entry) "  |  " (nth 2 entry) "  |  QTY: " (itoa (nth 3 entry))))
        (setq clipStr (strcat clipStr "\r\n" (nth 1 entry) "\t" (nth 2 entry) "\t" (itoa (nth 3 entry))))
      )
      (princ "\n----------------------------------------------------------------")
      (princ (strcat "\n  TOTAL BLOCKS COUNTED : " (itoa totCount)
                     "  (Numbered #" (itoa startNum) " to #" (itoa (1- curNum)) " with Circles)"))
      (princ "\n================================================================\n")

      (tb:copy-clip clipStr)
      (princ "\n>> Summary copied to Windows Clipboard.")

      ;; Optional: Place Summary Table in drawing
      (setq tblPt (getpoint "\nClick point to place CAD Summary Table (or press Enter to finish): "))
      (if tblPt
        (tb:draw-summary-table
          (trans tblPt 1 0)
          (mapcar '(lambda (e) (list (nth 1 e) (nth 2 e) (nth 3 e))) summaryList)
          totCount
          (max (* medDim 0.18) (* 0.8 unitsPerM))
          tagLayer)
      )

      (if undoStarted (progn (command "_.UNDO" "_End") (setq undoStarted nil)))
      (princ (strcat "\n>> TBOX Complete! " (itoa totCount) " blocks numbered with circles & sizes."))
    )
    (princ "\n>> TBOX cancelled or no blocks found.")
  )

  (if oldDyn    (setvar "DYNMODE" oldDyn))
  (if oldDimzin (setvar "DIMZIN" oldDimzin))
  (if oldOs     (setvar "OSMODE" oldOs))
  (if oldCmd    (setvar "CMDECHO" oldCmd))
  (princ)
)

;; Quick Command Aliases
(defun c:housecount () (c:tbox))
(defun c:blkcount ()   (c:tbox))
(defun c:ftarea ()     (c:tbox))
(princ "\nTBOX v4.0 loaded. Type TBOX (or BLKCOUNT / HOUSECOUNT) to count blocks with circled numbers & sizes.")
(princ)
