;;; ==========================================================================
;;; SYSTEM      : Civil & Infrastructure CAD Automation Suite
;;; MODULE      : mitsplat.lsp
;;; COMMAND     : MITSPLAT (Aliases: MPLAT, PLATLVL, EWPLAT)
;;; DESCRIPTION : Automated MiTS Earthwork Platform Generator (v3.0)
;;;               3-Step Full-Site Batch Workflow:
;;;                 1. Select SITE BOUNDARY (outer site polyline/lines)
;;;                 2. Select SITE LAYOUT   (roads, buildings, lots, dividers)
;;;                 3. Select LEVEL TEXTS   (proposed levels inside site)
;;;                 4. Auto-generates platforms for EVERY enclosed pocket:
;;;                    - Pockets WITH level text -> Elevated at detected level
;;;                    - Pockets WITHOUT level text -> Created with Level 0.00
;;;               Key v3.0 Upgrades:
;;;                 - Rotation-proof text-box exclusion (fixes rotated boxes
;;;                   like RL18.60 and 18.90 blocking -BOUNDARY)
;;;                 - Automatic dangling slope-tick filter (strips short comb
;;;                   ticks along roads/lots without touching real lot edges)
;;;                 - Automatic edge-offset all-pocket discovery (finds every
;;;                   unlabelled road/yard/lot pocket and assigns 0.00)
;;;                 - Island-free -BOUNDARY (_I _N) + thin wall-sliver filter
;;;                 - Fast AABB-indexed point-in-polygon matching
;;; COMPATIBILITY: Universal (AutoCAD, AutoCAD LT 2024+, GstarCAD, ZWCAD)
;;; ==========================================================================

(vl-load-com)

(defun c:mitsplat ( / *error* oldCmd oldOs oldDimzin oldGap oldCtr oldSize
                      viewSaved undoOn
                      ;; --- settings ---
                      platLay txtLay zUnitsMode zScale gapTol lblPrefix
                      fillZeroMode filterTicks
                      ;; --- cleanup / grid symbols ---
                      hashPrefix hashKeys
                      ;; --- helper functions ---
                      mp:esc mp:trim mp:fmt2dec mp:ensure-layer mp:cleanup-hash mp:floor
                      mp:get-text-raw mp:strip-mtext mp:parse-level
                      mp:get-entity-bbox mp:ss-bbox mp:get-text-center-wcs
                      mp:db-last-ent mp:extract-verts mp:clean-verts
                      mp:sample-dense-pts mp:poly-metrics mp:pt-in-poly-p
                      mp:pt-in-rec-p mp:pt-in-any-rec-p mp:find-interior-pt
                      mp:is-rotated-textbox-p mp:extract-open-segs
                      mp:filter-dangling-ticks mp:build-candidate-ss
                      mp:run-boundary-batch mp:ingest-raw-polys
                      mp:generate-edge-probes mp:make-platform-poly
                      mp:make-platform-text mp:select-levels
                      ;; --- workflow variables ---
                      ssSite ssLayout ssLevels
                      siteBox pMinSite pMaxSite siteW siteH padX padY
                      siteOuterRec siteEnt0 v0 d0 m0
                      lvlItems lvlLayers avgTxtHgt i e raw val cen h
                      candRes ssBound layoutSegs hasInserts
                      polyRecords rawPolys rawPolys2
                      unmatchedLvls lv probePts offD offD2
                      edgeProbes batchPts p chunkIdx
                      platMatches recIdx polyRec bestIdx bestArea
                      rec lvList sumZ minZ maxZ useLvl zElev lblPt hAuto
                      pEnt tEnt createdLvlCount createdZeroCount multiLvlCount
                      skippedOutSite ans )

  ;; =========================================================================
  ;; 1. DEFAULT SETTINGS (Session-Persistent)
  ;; =========================================================================
  (if (null *mp-zunits*)   (setq *mp-zunits*   "AUTO")) ;; "AUTO" | "MM" | "M"
  (if (null *mp-gaptol*)   (setq *mp-gaptol*   0.0))    ;; Boundary gap tolerance (HPGAPTOL)
  (if (null *mp-prefix*)   (setq *mp-prefix*   ""))     ;; "" = bare "28.80" (best for MiTS import)
  (if (null *mp-fillzero*) (setq *mp-fillzero* "Yes"))  ;; "Yes" = create Level 0.00 for unlabelled pockets
  (if (null *mp-ticks*)    (setq *mp-ticks*    "Yes"))  ;; "Yes" = auto-ignore dangling short slope ticks

  (setq platLay      "MITS-PLATFORM"
        txtLay       "MITS-PLATFORM-TXT"
        zUnitsMode   *mp-zunits*
        zScale       1000.0
        gapTol       *mp-gaptol*
        lblPrefix    *mp-prefix*
        fillZeroMode *mp-fillzero*
        filterTicks  *mp-ticks*
        hashPrefix   nil
        hashKeys     nil
        viewSaved    nil
        undoOn       nil)

  (setq oldCmd    (getvar "CMDECHO")
        oldOs     (getvar "OSMODE")
        oldDimzin (getvar "DIMZIN")
        oldCtr    (getvar "VIEWCTR")
        oldSize   (getvar "VIEWSIZE")
        oldGap    (vl-catch-all-apply 'getvar (list "HPGAPTOL")))
  (if (vl-catch-all-error-p oldGap) (setq oldGap nil))
  (setvar "CMDECHO" 0)
  (setvar "DIMZIN" 0)

  ;; =========================================================================
  ;; 2. ERROR HANDLING & CLEANUP (AutoCAD 2024+ / LT / GstarCAD Safe)
  ;; =========================================================================
  (defun mp:cleanup-hash ( / k)
    (if hashKeys
      (foreach k hashKeys
        (set k nil)
      )
    )
    (setq hashKeys nil hashPrefix nil)
  )

  (defun *error* (msg)
    (mp:cleanup-hash)
    (if viewSaved
      (progn
        (if (boundp 'command-s)
          (vl-catch-all-apply '(lambda () (command-s "_.ZOOM" "_C" oldCtr oldSize)))
          (vl-catch-all-apply '(lambda () (command "_.ZOOM" "_C" oldCtr oldSize)))
        )
        (setq viewSaved nil)
      )
    )
    (if undoOn
      (progn
        (if (boundp 'command-s)
          (vl-catch-all-apply '(lambda () (command-s "_.UNDO" "_End")))
          (vl-catch-all-apply '(lambda () (command "_.UNDO" "_End")))
        )
        (setq undoOn nil)
      )
    )
    (if oldGap    (vl-catch-all-apply 'setvar (list "HPGAPTOL" oldGap)))
    (if oldDimzin (setvar "DIMZIN" oldDimzin))
    (if oldOs     (setvar "OSMODE" oldOs))
    (if oldCmd    (setvar "CMDECHO" oldCmd))
    (if (and msg (not (member (strcase msg) '("CONSOLE BREAK" "FUNCTION CANCELLED" "QUIT / EXIT ABORT"))))
      (princ (strcat "\n[MITSPLAT Error]: " msg))
    )
    (princ)
  )

  ;; =========================================================================
  ;; 3. PURE AUTOLISP STRING, LAYER & TEXT PARSING HELPERS
  ;; =========================================================================
  (defun mp:floor (x / n)
    (setq n (fix x))
    (if (and (< x 0.0) (/= x (float n))) (1- n) n)
  )

  (defun mp:esc (str / k ch out)
    (if (boundp 'jrk:esc-filter)
      (jrk:esc-filter str)
      (progn
        (setq k 1 out "")
        (if str
          (while (<= k (strlen str))
            (setq ch  (substr str k 1)
                  out (strcat out (if (member ch '("`" "*" "?" "#" "@" "." "~" "[" "]" ",")) "`" "") ch)
                  k   (1+ k))
          )
        )
        out
      )
    )
  )

  (defun mp:trim (s / len i1 i2)
    (if (or (null s) (/= (type s) 'STR))
      ""
      (progn
        (setq len (strlen s) i1 1 i2 len)
        (while (and (<= i1 len) (member (substr s i1 1) '(" " "\t" "\r" "\n")))
          (setq i1 (1+ i1))
        )
        (while (and (>= i2 i1) (member (substr s i2 1) '(" " "\t" "\r" "\n")))
          (setq i2 (1- i2))
        )
        (if (> i1 i2) "" (substr s i1 (1+ (- i2 i1))))
      )
    )
  )

  (defun mp:fmt2dec (val / s dotPos decLen)
    (setvar "DIMZIN" 0)
    (setq s (rtos (if (numberp val) val 0.0) 2 2))
    (if (= (substr s 1 1) ".")  (setq s (strcat "0" s)))
    (if (= (substr s 1 2) "-.") (setq s (strcat "-0." (substr s 3))))
    (setq dotPos (vl-string-search "." s))
    (if (null dotPos)
      (strcat s ".00")
      (progn
        (setq decLen (- (strlen s) dotPos 1))
        (while (< decLen 2)
          (setq s (strcat s "0") decLen (1+ decLen))
        )
        s
      )
    )
  )

  (defun mp:ensure-layer (nm col)
    (if (not (tblsearch "LAYER" nm))
      (entmake (list '(0 . "LAYER")
                     '(100 . "AcDbSymbolTableRecord")
                     '(100 . "AcDbLayerTableRecord")
                     (cons 2 nm)
                     '(70 . 0)
                     (cons 62 col)
                     '(6 . "Continuous")))
    )
  )

  (defun mp:get-text-raw (ent / elist typ res obj item)
    (if (boundp 'jrk:get-text)
      (jrk:get-text ent)
      (progn
        (setq elist (entget ent)
              typ   (cdr (assoc 0 elist))
              res   nil)
        (if (and (= typ "MULTILEADER") (boundp 'getpropertyvalue))
          (setq res (vl-catch-all-apply 'getpropertyvalue (list ent "MText/Contents")))
        )
        (if (or (null res) (vl-catch-all-error-p res) (/= (type res) 'STR) (= res ""))
          (progn
            (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
            (if (and obj (not (vl-catch-all-error-p obj)))
              (setq res (vl-catch-all-apply 'vlax-get-property (list obj 'TextString)))
            )
          )
        )
        (if (or (null res) (vl-catch-all-error-p res) (/= (type res) 'STR) (= res ""))
          (cond
            ((= typ "MTEXT")
             (setq res "")
             (foreach item elist
               (if (and (or (= (car item) 3) (= (car item) 1)) (= (type (cdr item)) 'STR))
                 (setq res (strcat res (cdr item)))
               )
             ))
            (T
             (setq res (if (assoc 1 elist) (cdr (assoc 1 elist)) "")))
          )
        )
        (if (and res (= (type res) 'STR)) res "")
      )
    )
  )

  (defun mp:strip-mtext (raw / len i ch sec semi out)
    (if (or (null raw) (/= (type raw) 'STR))
      ""
      (progn
        (setq len (strlen raw) i 1 out "")
        (while (<= i len)
          (setq ch  (substr raw i 1)
                sec (if (< i len) (substr raw (1+ i) 1) ""))
          (cond
            ((or (= ch "{") (= ch "}")) (setq i (1+ i)))
            ((and (= ch "\\") (or (= sec "P") (= sec "~")))
             (setq out (strcat out " ") i (+ i 2)))
            ((and (= ch "\\") (member sec '("F" "f" "W" "w" "H" "h" "C" "c" "T" "t" "Q" "q" "A" "a" "p" "S")))
             (setq semi (vl-string-search ";" raw (1- i)))
             (if semi (setq i (+ semi 2)) (setq i (+ i 2))))
            ((and (= ch "\\") (member sec '("L" "l" "O" "o" "K" "k" "\\" "{" "}")))
             (if (member sec '("\\" "{" "}")) (setq out (strcat out sec)))
             (setq i (+ i 2)))
            (T (setq out (strcat out ch) i (1+ i)))
          )
        )
        (mp:trim out)
      )
    )
  )

  ;; Parses level value from "FFL 27.80", "RL18.60", "28.80", "+12.50"
  (defun mp:parse-level (raw / vis uVis len i numStart ch sec numStr hasDot nextCh val)
    (setq vis  (mp:strip-mtext raw)
          uVis (strcase vis))
    (if (or (= vis "") (wcmatch uVis "*%%C*,*1:#*,*CH *"))
      nil
      (progn
        (setq len (strlen vis) i 1 numStart nil)
        (while (and (<= i len) (null numStart))
          (setq ch  (substr vis i 1)
                sec (if (< i len) (substr vis (1+ i) 1) ""))
          (if (or (and (>= (ascii ch) 48) (<= (ascii ch) 57))
                  (and (or (= ch "-") (= ch "+"))
                       (< i len)
                       (>= (ascii sec) 48) (<= (ascii sec) 57)))
            (setq numStart i)
            (setq i (1+ i))
          )
        )
        (if (null numStart)
          nil
          (progn
            (setq numStr (substr vis numStart 1)
                  hasDot nil
                  i      (1+ numStart))
            (while (<= i len)
              (setq nextCh (substr vis i 1))
              (cond
                ((and (>= (ascii nextCh) 48) (<= (ascii nextCh) 57))
                 (setq numStr (strcat numStr nextCh) i (1+ i)))
                ((and (= nextCh ".") (not hasDot) (< i len)
                      (>= (ascii (substr vis (1+ i) 1)) 48)
                      (<= (ascii (substr vis (1+ i) 1)) 57))
                 (setq hasDot T numStr (strcat numStr nextCh) i (1+ i)))
                (T (setq i (1+ len)))
              )
            )
            (setq val (distof numStr))
            (if (and val (or hasDot (wcmatch uVis "*FFL*,*RFL*,*PL*,*RL*,*GL*,*LVL*,*EL*")))
              val
              nil
            )
          )
        )
      )
    )
  )

  ;; =========================================================================
  ;; 4. GEOMETRY, BOUNDING BOX, AABB METRICS & FAST POINT-IN-POLYGON ENGINE
  ;; =========================================================================
  (defun mp:get-entity-bbox (ent / vla pMin pMax)
    (setq *mp_min* nil *mp_max* nil)
    (setq vla (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
    (if (and vla (not (vl-catch-all-error-p vla))
             (not (vl-catch-all-error-p
                    (vl-catch-all-apply '(lambda () (vla-getboundingbox vla '*mp_min* '*mp_max*)))))
             *mp_min* *mp_max*)
      (progn
        (setq pMin (vl-catch-all-apply 'vlax-safearray->list (list *mp_min*))
              pMax (vl-catch-all-apply 'vlax-safearray->list (list *mp_max*)))
        (if (and (listp pMin) (listp pMax))
          (list (list (car pMin) (cadr pMin) 0.0)
                (list (car pMax) (cadr pMax) 0.0))
          nil
        )
      )
      nil
    )
  )

  (defun mp:ss-bbox (ss / i box minX minY maxX maxY)
    (setq minX 1.0e99 minY 1.0e99 maxX -1.0e99 maxY -1.0e99 i 0)
    (while (< i (sslength ss))
      (setq box (mp:get-entity-bbox (ssname ss i)))
      (if box
        (setq minX (min minX (car (car box)))
              minY (min minY (cadr (car box)))
              maxX (max maxX (car (cadr box)))
              maxY (max maxY (cadr (cadr box))))
      )
      (setq i (1+ i))
    )
    (if (< minX maxX)
      (list (list minX minY 0.0) (list maxX maxY 0.0))
      nil
    )
  )

  (defun mp:get-text-center-wcs (ent / box ed p10 pt)
    (setq box (mp:get-entity-bbox ent))
    (if box
      (list (/ (+ (car (car box))  (car (cadr box)))  2.0)
            (/ (+ (cadr (car box)) (cadr (cadr box))) 2.0)
            0.0)
      (progn
        (setq ed  (entget ent)
              p10 (cond ((cdr (assoc 12 ed))) ((cdr (assoc 10 ed))) ('(0.0 0.0 0.0)))
              pt  (trans p10 ent 0))
        (list (car pt) (cadr pt) 0.0)
      )
    )
  )

  (defun mp:db-last-ent ( / enl nxt)
    (setq enl (entlast))
    (while (and enl (setq nxt (entnext enl)))
      (setq enl nxt)
    )
    enl
  )

  ;; Extracts ((pt2dWcs bulge) ...) from LWPOLYLINE or 2D/3D POLYLINE
  (defun mp:extract-verts (ent / ed typ verts curPt curBul item wcsPt sub subEd)
    (setq ed    (entget ent)
          typ   (cdr (assoc 0 ed))
          verts nil)
    (cond
      ((= typ "LWPOLYLINE")
       (setq curPt nil curBul 0.0)
       (foreach item ed
         (cond
           ((= (car item) 10)
            (if curPt (setq verts (cons (list curPt curBul) verts)))
            (setq wcsPt  (trans (list (cadr item) (caddr item) 0.0) ent 0)
                  curPt  (list (car wcsPt) (cadr wcsPt))
                  curBul 0.0))
           ((= (car item) 42)
            (setq curBul (cdr item)))
         )
       )
       (if curPt (setq verts (cons (list curPt curBul) verts)))
       (reverse verts))

      ((= typ "POLYLINE")
       (setq sub (entnext ent))
       (while (and sub (/= (cdr (assoc 0 (setq subEd (entget sub)))) "SEQEND"))
         (if (= (cdr (assoc 0 subEd)) "VERTEX")
           (progn
             (setq wcsPt  (trans (cdr (assoc 10 subEd)) sub 0)
                   curBul (if (assoc 42 subEd) (cdr (assoc 42 subEd)) 0.0)
                   verts  (cons (list (list (car wcsPt) (cadr wcsPt)) curBul) verts))
           )
         )
         (setq sub (entnext sub))
       )
       (reverse verts))

      (T nil)
    )
  )

  (defun mp:clean-verts (verts / out v prev)
    (setq out nil)
    (foreach v verts
      (if (null out)
        (setq out (list v))
        (progn
          (setq prev (car out))
          (if (< (distance (car v) (car prev)) 1.0e-3)
            (if (and (< (abs (cadr prev)) 1.0e-6) (> (abs (cadr v)) 1.0e-6))
              (setq out (cons (list (car prev) (cadr v)) (cdr out)))
            )
            (setq out (cons v out))
          )
        )
      )
    )
    (setq out (reverse out))
    (if (and (>= (length out) 3)
             (< (distance (car (car out)) (car (last out))) 1.0e-3))
      (setq out (reverse (cdr (reverse out))))
    )
    out
  )

  (defun mp:sample-dense-pts (verts / n i v1 v2 p1 p2 b dx dy chord theta rad midX midY h nx ny cx cy a1 k ang pts)
    (setq n (length verts) i 0 pts nil)
    (while (< i n)
      (setq v1 (nth i verts)
            v2 (nth (rem (1+ i) n) verts)
            p1 (car v1)
            p2 (car v2)
            b  (cadr v1))
      (if (< (abs b) 1.0e-6)
        (setq pts (cons p1 pts))
        (progn
          (setq dx    (- (car p2) (car p1))
                dy    (- (cadr p2) (cadr p1))
                chord (sqrt (+ (* dx dx) (* dy dy))))
          (if (< chord 1.0e-6)
            (setq pts (cons p1 pts))
            (progn
              (setq theta (* 4.0 (atan b))
                    rad   (/ chord (* 2.0 (sin (/ (abs theta) 2.0))))
                    midX  (/ (+ (car p1) (car p2)) 2.0)
                    midY  (/ (+ (cadr p1) (cadr p2)) 2.0)
                    h     (* (/ chord 2.0) (/ (- 1.0 (* b b)) (* 2.0 b)))
                    nx    (/ (- dy) chord)
                    ny    (/ dx chord)
                    cx    (+ midX (* h nx))
                    cy    (+ midY (* h ny))
                    a1    (atan (- (cadr p1) cy) (- (car p1) cx))
                    k     0)
              (while (< k 8)
                (setq ang (+ a1 (* theta (/ (float k) 8.0)))
                      pts (cons (list (+ cx (* rad (cos ang))) (+ cy (* rad (sin ang)))) pts)
                      k   (1+ k))
              )
            )
          )
        )
      )
      (setq i (1+ i))
    )
    (reverse pts)
  )

  ;; Computes (list area perimeter cen minX minY maxX maxY) in one single O(k) pass
  (defun mp:poly-metrics (pts / n k p1 p2 cross areaSum cxSum cySum perim
                                minX minY maxX maxY area cen)
    (setq n       (length pts)
          k       0
          areaSum 0.0
          cxSum   0.0
          cySum   0.0
          perim   0.0
          minX    1.0e99
          minY    1.0e99
          maxX    -1.0e99
          maxY    -1.0e99)
    (if (>= n 3)
      (progn
        (while (< k n)
          (setq p1      (nth k pts)
                p2      (nth (rem (1+ k) n) pts)
                cross   (- (* (car p1) (cadr p2)) (* (car p2) (cadr p1)))
                areaSum (+ areaSum cross)
                cxSum   (+ cxSum (* (+ (car p1) (car p2)) cross))
                cySum   (+ cySum (* (+ (cadr p1) (cadr p2)) cross))
                perim   (+ perim (distance p1 p2))
                minX    (min minX (car p1))
                minY    (min minY (cadr p1))
                maxX    (max maxX (car p1))
                maxY    (max maxY (cadr p1))
                k       (1+ k))
        )
        (setq area (/ (abs areaSum) 2.0)
              cen  (if (> (abs areaSum) 1.0e-8)
                     (list (/ cxSum (* 3.0 areaSum)) (/ cySum (* 3.0 areaSum)) 0.0)
                     (list (/ (+ minX maxX) 2.0) (/ (+ minY maxY) 2.0) 0.0)))
        (list area perim cen minX minY maxX maxY)
      )
      (list 0.0 0.0 '(0.0 0.0 0.0) 0.0 0.0 0.0 0.0)
    )
  )

  (defun mp:pt-in-poly-p (pt pts / n inside i j xi yi xj yj px py)
    (setq n (length pts) inside nil px (car pt) py (cadr pt) i 0 j (1- n))
    (while (< i n)
      (setq xi (car (nth i pts)) yi (cadr (nth i pts))
            xj (car (nth j pts)) yj (cadr (nth j pts)))
      (if (and (/= (> yi py) (> yj py))
               (< px (+ xi (/ (* (- xj xi) (- py yi)) (- yj yi)))))
        (setq inside (not inside))
      )
      (setq j i i (1+ i))
    )
    inside
  )

  ;; Fast AABB-guarded point-in-record check
  ;; polyRec = (list verts densePts area perim cen minX minY maxX maxY)
  (defun mp:pt-in-rec-p (pt rec / px py)
    (setq px (car pt) py (cadr pt))
    (and (>= px (nth 5 rec)) (<= px (nth 7 rec))
         (>= py (nth 6 rec)) (<= py (nth 8 rec))
         (mp:pt-in-poly-p pt (nth 1 rec)))
  )

  (defun mp:pt-in-any-rec-p (pt recs / found r)
    (setq found nil)
    (foreach r recs
      (if (and (not found) (mp:pt-in-rec-p pt r))
        (setq found T)
      )
    )
    found
  )

  ;; Guaranteed interior label point even for L-shaped or U-shaped concave roads
  (defun mp:find-interior-pt (rec fallbackPt / dPts cen minY maxY
                                               midY xs i j p1 p2 xInt bestPt bestSpan k)
    (setq dPts (nth 1 rec)
          cen  (nth 4 rec))
    (cond
      ((mp:pt-in-poly-p cen dPts) cen)
      ((and fallbackPt (mp:pt-in-poly-p fallbackPt dPts))
       (list (car fallbackPt) (cadr fallbackPt) 0.0))
      (T
       (setq minY (nth 6 rec)
             maxY (nth 8 rec)
             midY (/ (+ minY maxY) 2.0)
             xs   nil
             i    0
             j    (1- (length dPts)))
       (while (< i (length dPts))
         (setq p1 (nth i dPts)
               p2 (nth j dPts))
         (if (/= (> (cadr p1) midY) (> (cadr p2) midY))
           (setq xInt (+ (car p1) (/ (* (- (car p2) (car p1)) (- midY (cadr p1)))
                                     (- (cadr p2) (cadr p1))))
                 xs   (cons xInt xs))
         )
         (setq j i i (1+ i))
       )
       (setq xs       (vl-sort xs '<)
             bestSpan -1.0
             bestPt   cen
             k        0)
       (while (< (1+ k) (length xs))
         (if (> (- (nth (1+ k) xs) (nth k xs)) bestSpan)
           (setq bestSpan (- (nth (1+ k) xs) (nth k xs))
                 bestPt   (list (/ (+ (nth k xs) (nth (1+ k) xs)) 2.0) midY 0.0))
         )
         (setq k (+ k 2))
       )
       bestPt)
    )
  )

  ;; =========================================================================
  ;; 5. ROTATED TEXT-BOX FILTER & DANGLING SLOPE-TICK FILTER
  ;; =========================================================================
  ;; Rotation-proof check: uses actual rotated edge lengths (NOT axis-aligned bbox!)
  ;; so 45-degree boxes around "RL18.60" and "18.90" are always excluded cleanly.
  (defun mp:is-rotated-textbox-p (ent lvlList txtH / ed v pts e1 e2 longE shortE m found lv)
    (setq ed    (entget ent)
          found nil)
    (if (and (= (cdr (assoc 0 ed)) "LWPOLYLINE")
             (assoc 90 ed) (<= (cdr (assoc 90 ed)) 5)
             (assoc 70 ed) (= (logand (cdr (assoc 70 ed)) 1) 1)
             (> txtH 0.0))
      (progn
        (setq v (mp:clean-verts (mp:extract-verts ent)))
        (if (= (length v) 4)
          (progn
            (setq pts    (mapcar 'car v)
                  e1     (distance (nth 0 pts) (nth 1 pts))
                  e2     (distance (nth 1 pts) (nth 2 pts))
                  longE  (max e1 e2)
                  shortE (min e1 e2))
            (if (and (< longE  (* txtH 14.0))
                     (< shortE (* txtH 4.5)))
              (progn
                (setq m (mp:poly-metrics pts))
                (foreach lv lvlList
                  (if (and (not found)
                           (>= (car (nth 0 lv))  (- (nth 3 m) (* txtH 0.5)))
                           (<= (car (nth 0 lv))  (+ (nth 5 m) (* txtH 0.5)))
                           (>= (cadr (nth 0 lv)) (- (nth 4 m) (* txtH 0.5)))
                           (<= (cadr (nth 0 lv)) (+ (nth 6 m) (* txtH 0.5)))
                           (mp:pt-in-poly-p (nth 0 lv) pts))
                    (setq found T)
                  )
                )
              )
            )
          )
        )
      )
    )
    found
  )

  ;; Extracts 2D line segments ((p1 p2 ent) ...) from a LINE/LWPOLYLINE/POLYLINE
  (defun mp:extract-open-segs (ent / ed typ p1 p2 v isCl n i dPts segs)
    (setq ed   (entget ent)
          typ  (cdr (assoc 0 ed))
          segs nil)
    (cond
      ((= typ "LINE")
       (setq p1 (list (car (cdr (assoc 10 ed))) (cadr (cdr (assoc 10 ed))))
             p2 (list (car (cdr (assoc 11 ed))) (cadr (cdr (assoc 11 ed)))))
       (if (> (distance p1 p2) 1.0e-3)
         (setq segs (list (list p1 p2 ent)))
       ))

      ((member typ '("LWPOLYLINE" "POLYLINE"))
       (setq v    (mp:clean-verts (mp:extract-verts ent))
             isCl (and (assoc 70 ed) (= (logand (cdr (assoc 70 ed)) 1) 1)))
       (if (>= (length v) 2)
         (progn
           (setq dPts (if isCl
                        (mp:sample-dense-pts v)
                        (mapcar 'car v))
                 n    (length dPts)
                 i    0)
           (while (< i (if isCl n (1- n)))
             (setq p1 (nth i dPts)
                   p2 (nth (rem (1+ i) n) dPts))
             (if (> (distance p1 p2) 1.0e-3)
               (setq segs (cons (list p1 p2 ent) segs))
             )
             (setq i (1+ i))
           )
         )
       ))
    )
    segs
  )

  ;; Strips dangling short comb-tooth slope ticks (short 2-point open LINE/LWPOLYLINE
  ;; whose length < 3.5*txtH and at least one endpoint touches NO other segment).
  ;; Uses an O(n) spatial grid hash so 5,000+ segments filter in milliseconds.
  (defun mp:filter-dangling-ticks (entList siteEnts txtH /
                                   maxTickLen tol cellSz allSegs seg p1 p2
                                   gx1 gy1 gx2 gy2 gx gy sym curSegs
                                   shortEnts e len pt-touches-other-p
                                   tickEnts cleanEnts cleanSegs item pt )
    (setq maxTickLen (* txtH 3.5)
          tol        (max 1.0 (* txtH 0.12) gapTol)
          cellSz     (max 10.0 (* txtH 4.0))
          allSegs    nil
          shortEnts  nil)

    ;; 1. Collect all segments & flag short open 2-point candidates (never flag Site Boundary!)
    (foreach e entList
      (setq curSegs (mp:extract-open-segs e))
      (foreach seg curSegs
        (setq allSegs (cons seg allSegs))
      )
      (if (and (= (length curSegs) 1)
               (not (member e siteEnts)))
        (progn
          (setq p1  (car (car curSegs))
                p2  (cadr (car curSegs))
                len (distance p1 p2))
          (if (< len maxTickLen)
            (setq shortEnts (cons (list e p1 p2) shortEnts))
          )
        )
      )
    )

    ;; 2. Index every segment into O(1) spatial grid buckets
    (setq hashPrefix (strcat "_mpG" (itoa (setq *mp-run* (1+ (if *mp-run* *mp-run* 0)))) "_")
          hashKeys   nil)
    (foreach seg allSegs
      (setq p1  (nth 0 seg)
            p2  (nth 1 seg)
            gx1 (fix (mp:floor (/ (- (min (car p1) (car p2)) tol) cellSz)))
            gy1 (fix (mp:floor (/ (- (min (cadr p1) (cadr p2)) tol) cellSz)))
            gx2 (fix (mp:floor (/ (+ (max (car p1) (car p2)) tol) cellSz)))
            gy2 (fix (mp:floor (/ (+ (max (cadr p1) (cadr p2)) tol) cellSz))))
      (if (> (* (1+ (- gx2 gx1)) (1+ (- gy2 gy1))) 64)
        (foreach pt (list p1 p2 (list (/ (+ (car p1) (car p2)) 2.0) (/ (+ (cadr p1) (cadr p2)) 2.0)))
          (setq sym (read (strcat hashPrefix (itoa (fix (/ (car pt) cellSz))) "_" (itoa (fix (/ (cadr pt) cellSz))))))
          (if (not (boundp sym)) (setq hashKeys (cons sym hashKeys)))
          (set sym (cons seg (if (boundp sym) (eval sym) nil)))
        )
        (progn
          (setq gx gx1)
          (while (<= gx gx2)
            (setq gy gy1)
            (while (<= gy gy2)
              (setq sym (read (strcat hashPrefix (itoa gx) "_" (itoa gy))))
              (if (not (boundp sym)) (setq hashKeys (cons sym hashKeys)))
              (set sym (cons seg (if (boundp sym) (eval sym) nil)))
              (setq gy (1+ gy))
            )
            (setq gx (1+ gx))
          )
        )
      )
    )

    ;; Point-to-segment distance check against grid bucket
    (defun pt-touches-other-p (pt selfEnt / gx gy sym cand hit s a b dx dy lenSq tVal px py)
      (setq gx   (fix (mp:floor (/ (car pt) cellSz)))
            gy   (fix (mp:floor (/ (cadr pt) cellSz)))
            sym  (read (strcat hashPrefix (itoa gx) "_" (itoa gy)))
            cand (if (boundp sym) (eval sym) nil)
            hit  nil)
      (foreach s cand
        (if (and (not hit) (not (equal (nth 2 s) selfEnt)))
          (progn
            (setq a     (nth 0 s)
                  b     (nth 1 s)
                  dx    (- (car b) (car a))
                  dy    (- (cadr b) (cadr a))
                  lenSq (+ (* dx dx) (* dy dy)))
            (if (> lenSq 1.0e-8)
              (progn
                (setq tVal (max 0.0 (min 1.0 (/ (+ (* (- (car pt) (car a)) dx)
                                                   (* (- (cadr pt) (cadr a)) dy))
                                                lenSq)))
                      px   (+ (car a) (* tVal dx))
                      py   (+ (cadr a) (* tVal dy)))
                (if (<= (distance pt (list px py)) tol)
                  (setq hit T)
                )
              )
            )
          )
        )
      )
      hit
    )

    ;; 3. Flag any short segment where at least ONE endpoint is completely dangling
    (setq tickEnts nil)
    (foreach item shortEnts
      (setq e  (nth 0 item)
            p1 (nth 1 item)
            p2 (nth 2 item))
      (if (not (and (pt-touches-other-p p1 e) (pt-touches-other-p p2 e)))
        (setq tickEnts (cons e tickEnts))
      )
    )

    (mp:cleanup-hash)

    (if tickEnts
      (princ (strcat "\n>> Auto-excluded " (itoa (length tickEnts)) " dangling short slope/batter tick(s)."))
    )

    (setq cleanEnts nil cleanSegs nil)
    (foreach e entList
      (if (not (member e tickEnts))
        (setq cleanEnts (cons e cleanEnts))
      )
    )
    (foreach seg allSegs
      (if (not (member (nth 2 seg) tickEnts))
        (setq cleanSegs (cons seg cleanSegs))
      )
    )
    (list cleanEnts cleanSegs)
  )

  ;; Builds clean candidate boundary selection set + layout segments list
  (defun mp:build-candidate-ss (ssS ssL lvlList lvlLays txtH /
                                siteEnts siteLays rawEnts i e ed typ lay
                                skippedBoxes hasIns filtRes cleanEnts cleanSegs ssOut)
    (setq siteEnts nil siteLays nil rawEnts nil skippedBoxes 0 hasIns nil)

    (setq i 0)
    (while (< i (sslength ssS))
      (setq e        (ssname ssS i)
            lay      (strcase (cdr (assoc 8 (entget e))))
            siteEnts (cons e siteEnts)
            rawEnts  (cons e rawEnts))
      (if (not (member lay siteLays)) (setq siteLays (cons lay siteLays)))
      (setq i (1+ i))
    )

    (if ssL
      (progn
        (setq i 0)
        (while (< i (sslength ssL))
          (setq e   (ssname ssL i)
                ed  (entget e)
                typ (cdr (assoc 0 ed))
                lay (strcase (cdr (assoc 8 ed))))
          (cond
            ((member e siteEnts) nil)
            ((not (member typ '("LINE" "LWPOLYLINE" "POLYLINE" "ARC" "CIRCLE" "SPLINE" "INSERT")))
             nil)
            ((or (= lay (strcase platLay)) (= lay (strcase txtLay)))
             nil)
            ((and (member lay lvlLays) (not (member lay siteLays)))
             (setq skippedBoxes (1+ skippedBoxes)))
            ((mp:is-rotated-textbox-p e lvlList txtH)
             (setq skippedBoxes (1+ skippedBoxes)))
            (T
             (if (= typ "INSERT") (setq hasIns T))
             (setq rawEnts (cons e rawEnts)))
          )
          (setq i (1+ i))
        )
      )
    )

    (if (> skippedBoxes 0)
      (princ (strcat "\n>> Auto-excluded " (itoa skippedBoxes) " rotated text-box/label frame(s)."))
    )

    (if (= filterTicks "Yes")
      (progn
        (setq filtRes   (mp:filter-dangling-ticks rawEnts siteEnts txtH)
              cleanEnts (nth 0 filtRes)
              cleanSegs (nth 1 filtRes))
      )
      (progn
        (setq cleanEnts rawEnts
              cleanSegs nil)
        (foreach e cleanEnts
          (foreach seg (mp:extract-open-segs e)
            (setq cleanSegs (cons seg cleanSegs))
          )
        )
      )
    )

    (setq ssOut (ssadd))
    (foreach e cleanEnts (ssadd e ssOut))
    (list ssOut cleanSegs hasIns)
  )

  ;; =========================================================================
  ;; 6. BOUNDARY BATCH RUNNER, DEDUPLICATOR & ALL-POCKET EDGE PROBER
  ;; =========================================================================
  ;; Uses _I _N (Island Detection OFF) so each seed yields ONLY the tightest loop
  (defun mp:run-boundary-batch (ssCand ptList / prevEnd cur newPolys pt)
    (if (null ptList)
      nil
      (progn
        (if oldGap (vl-catch-all-apply 'setvar (list "HPGAPTOL" gapTol)))
        (setq prevEnd (mp:db-last-ent))

        (vl-catch-all-apply
          '(lambda ()
             (command "_.-BOUNDARY" "_A" "_B" "_N" ssCand "" "_I" "_N" "_O" "_P" "")
             (foreach pt ptList
               (if (> (getvar "CMDACTIVE") 0)
                 (command "_non" (trans pt 0 1))
               )
             )
             (while (> (getvar "CMDACTIVE") 0)
               (command "")
             )
           )
        )
        (while (> (getvar "CMDACTIVE") 0)
          (vl-catch-all-apply '(lambda () (command "")))
        )

        (setq newPolys nil)
        (if prevEnd
          (setq cur (entnext prevEnd))
          (setq cur (entnext))
        )
        (while cur
          (if (member (cdr (assoc 0 (entget cur))) '("LWPOLYLINE" "POLYLINE"))
            (setq newPolys (cons cur newPolys))
          )
          (setq cur (entnext cur))
        )
        newPolys
      )
    )
  )

  ;; Cleans, sliver-filters, and deduplicates newly traced polylines into `existingRecs`
  (defun mp:ingest-raw-polys (rawEnts existingRecs txtH / e v dPts m area perim cen effW
                                                          minArea minThick dup r out)
    (setq out      existingRecs
          minArea  (* txtH txtH 1.5)
          minThick (* txtH 0.22))
    (foreach e rawEnts
      (setq v (mp:clean-verts (mp:extract-verts e)))
      (if (and e (entget e)) (entdel e))
      (if (>= (length v) 3)
        (progn
          (setq dPts  (mp:sample-dense-pts v)
                m     (mp:poly-metrics dPts)
                area  (nth 0 m)
                perim (nth 1 m)
                cen   (nth 2 m)
                effW  (if (> perim 1.0e-4) (/ (* 2.0 area) perim) 0.0))
          ;; Reject ultra-thin double-line wall slivers & tiny noise fragments
          (if (and (> area minArea) (> effW minThick))
            (progn
              (setq dup nil)
              (foreach r out
                (if (and (not dup)
                         (< (abs (- (nth 2 r) area)) (max 1.0 (* area 0.015)))
                         (< (distance (nth 4 r) cen) (max 1.0 (* txtH 2.5))))
                  (setq dup T)
                )
              )
              (if (not dup)
                (setq out (cons (list v dPts area perim cen (nth 3 m) (nth 4 m) (nth 5 m) (nth 6 m)) out))
              )
            )
          )
        )
      )
    )
    out
  )

  ;; Generates spatially deduplicated left/right edge-midpoint probes for every layout edge
  ;; so even pockets with NO level text get discovered and assigned Level 0.00
  (defun mp:generate-edge-probes (segs siteRec existingRecs txtH /
                                  cellSz probes seg p1 p2 dSeg mx my nx ny off
                                  pL pR pt sym)
    (setq hashPrefix (strcat "_mpP" (itoa (setq *mp-run* (1+ (if *mp-run* *mp-run* 0)))) "_")
          hashKeys   nil
          cellSz     (max 10.0 (* txtH 0.85))
          probes     nil)

    (foreach seg segs
      (setq p1   (nth 0 seg)
            p2   (nth 1 seg)
            dSeg (distance p1 p2))
      (if (>= dSeg (* txtH 0.6))
        (progn
          (setq mx  (/ (+ (car p1) (car p2)) 2.0)
                my  (/ (+ (cadr p1) (cadr p2)) 2.0)
                nx  (/ (- (cadr p1) (cadr p2)) dSeg)
                ny  (/ (- (car p2)  (car p1))  dSeg)
                off (min (* dSeg 0.25) (* txtH 0.65))
                pL  (list (+ mx (* nx off)) (+ my (* ny off)) 0.0)
                pR  (list (- mx (* nx off)) (- my (* ny off)) 0.0))
          (foreach pt (list pL pR)
            (if (and (or (null siteRec) (mp:pt-in-rec-p pt siteRec))
                     (not (mp:pt-in-any-rec-p pt existingRecs)))
              (progn
                (setq sym (read (strcat hashPrefix
                                        (itoa (fix (mp:floor (/ (car pt) cellSz)))) "_"
                                        (itoa (fix (mp:floor (/ (cadr pt) cellSz)))))))
                (if (not (boundp sym))
                  (progn
                    (set sym T)
                    (setq hashKeys (cons sym hashKeys)
                          probes   (cons pt probes))
                  )
                )
              )
            )
          )
        )
      )
    )
    (mp:cleanup-hash)
    probes
  )

  ;; =========================================================================
  ;; 7. PLATFORM ENTITY BUILDERS & LEVEL SELECTOR
  ;; =========================================================================
  (defun mp:make-platform-poly (verts zElev lay / data v)
    (setq data (list '(0 . "LWPOLYLINE")
                     '(100 . "AcDbEntity")
                     (cons 8 lay)
                     '(100 . "AcDbPolyline")
                     (cons 90 (length verts))
                     '(70 . 1)
                     (cons 38 zElev)
                     '(43 . 0.0)))
    (foreach v verts
      (setq data (append data
                         (list (list 10 (car (car v)) (cadr (car v)))
                               (cons 42 (cadr v)))))
    )
    (if (entmake data) (entlast) nil)
  )

  (defun mp:make-platform-text (str pt hgt lay colOverride / data)
    (setq data
      (append
        (list '(0 . "TEXT")
              '(100 . "AcDbEntity")
              (cons 8 lay))
        (if colOverride (list (cons 62 colOverride)) nil)
        (list '(100 . "AcDbText")
              (list 10 (car pt) (cadr pt) 0.0)
              (cons 40 hgt)
              (cons 1 str)
              '(50 . 0.0)
              '(41 . 0.85)
              '(72 . 1)
              (list 11 (car pt) (cadr pt) 0.0)
              '(100 . "AcDbText")
              '(73 . 2))
      )
    )
    (if (entmake data) (entlast) nil)
  )

  (defun mp:select-levels ( / sel e lay ss)
    (princ "\n[STEP 3/3] Select LEVEL TEXTS (drag window, or press Enter to pick 1 sample text's layer): ")
    (setq ss (ssget '((0 . "TEXT,MTEXT,MULTILEADER"))))
    (if (null ss)
      (progn
        (setq sel (entsel "\n>> Click 1 sample Proposed Level text to grab ALL levels on that layer (or Enter for all 0.00): "))
        (if (and sel (member (cdr (assoc 0 (entget (car sel)))) '("TEXT" "MTEXT" "MULTILEADER")))
          (progn
            (setq e   (car sel)
                  lay (cdr (assoc 8 (entget e)))
                  ss  (ssget "_X" (list '(0 . "TEXT,MTEXT,MULTILEADER")
                                        (cons 8 (mp:esc lay))
                                        (cons 410 (getvar "CTAB")))))
            (princ (strcat "\n>> Selected all level texts on layer [" lay "]."))
          )
        )
      )
    )
    ss
  )

  ;; =========================================================================
  ;; 8. MAIN 3-STEP FULL-SITE WORKFLOW
  ;; =========================================================================
  (princ "\n==================================================================")
  (princ "\n  MITSPLAT v3.0 : Full-Site MiTS Earthwork Platform Generator")
  (princ "\n  1. Select SITE BOUNDARY -> 2. Select SITE LAYOUT -> 3. Select LEVELS")
  (princ "\n  (Pockets without level text automatically get Level 0.00)")
  (princ "\n==================================================================")

  ;; --- STEP 1: SELECT SITE BOUNDARY ----------------------------------------
  (setvar "OSMODE" oldOs)
  (princ "\n[STEP 1/3] Select SITE BOUNDARY (outer site polyline or lines): ")
  (setq ssSite (ssget '((0 . "LINE,LWPOLYLINE,POLYLINE,ARC,SPLINE"))))

  (if (or (null ssSite) (= (sslength ssSite) 0))
    (princ "\n>> No Site Boundary selected. MITSPLAT cancelled.")
    (progn
      (princ (strcat "\n>> Site Boundary selected: " (itoa (sslength ssSite)) " object(s)."))

      ;; --- STEP 2: SELECT SITE LAYOUT --------------------------------------
      (princ "\n[STEP 2/3] Select SITE LAYOUT (roads, buildings, lots, dividers): ")
      (setq ssLayout (ssget '((0 . "LINE,LWPOLYLINE,POLYLINE,ARC,CIRCLE,SPLINE,INSERT"))))
      (if ssLayout
        (princ (strcat "\n>> Site Layout selected: " (itoa (sslength ssLayout)) " object(s)."))
        (princ "\n>> No internal layout selected (using Site Boundary only).")
      )

      ;; --- STEP 3: SELECT LEVEL TEXTS --------------------------------------
      (setq ssLevels (mp:select-levels))

      ;; Build outer site polygon record if Step 1 is a single closed polyline
      (setq siteOuterRec nil)
      (if (= (sslength ssSite) 1)
        (progn
          (setq siteEnt0 (ssname ssSite 0))
          (if (and (member (cdr (assoc 0 (entget siteEnt0))) '("LWPOLYLINE" "POLYLINE"))
                   (= (logand (cdr (assoc 70 (entget siteEnt0))) 1) 1))
            (progn
              (setq v0 (mp:clean-verts (mp:extract-verts siteEnt0)))
              (if (>= (length v0) 3)
                (setq d0           (mp:sample-dense-pts v0)
                      m0           (mp:poly-metrics d0)
                      siteOuterRec (list v0 d0 (nth 0 m0) (nth 1 m0) (nth 2 m0)
                                         (nth 3 m0) (nth 4 m0) (nth 5 m0) (nth 6 m0)))
              )
            )
          )
        )
      )

      ;; Parse selected level texts
      (setq lvlItems nil lvlLayers nil avgTxtHgt 0.0 skippedOutSite 0)
      (if ssLevels
        (progn
          (setq i 0)
          (while (< i (sslength ssLevels))
            (setq e   (ssname ssLevels i)
                  raw (mp:get-text-raw e)
                  val (mp:parse-level raw))
            (if val
              (progn
                (setq cen (mp:get-text-center-wcs e))
                (if (or (null siteOuterRec) (mp:pt-in-rec-p cen siteOuterRec))
                  (progn
                    (setq h         (cond
                                      ((and (assoc 40 (entget e)) (> (cdr (assoc 40 (entget e))) 0.0))
                                       (cdr (assoc 40 (entget e))))
                                      (T 1500.0))
                          lvlItems  (cons (list cen val e h) lvlItems)
                          avgTxtHgt (+ avgTxtHgt h))
                    (if (not (member (strcase (cdr (assoc 8 (entget e)))) lvlLayers))
                      (setq lvlLayers (cons (strcase (cdr (assoc 8 (entget e)))) lvlLayers))
                    )
                  )
                  (setq skippedOutSite (1+ skippedOutSite))
                )
              )
            )
            (setq i (1+ i))
          )
        )
      )

      (if lvlItems
        (setq avgTxtHgt (/ avgTxtHgt (float (length lvlItems))))
        (progn
          (setq siteBox   (mp:ss-bbox ssSite)
                avgTxtHgt (if (and siteBox (> (- (car (cadr siteBox)) (car (car siteBox))) 5000.0))
                            1500.0
                            1.5))
        )
      )

      ;; Auto-detect mm vs m scale
      (if (= zUnitsMode "AUTO")
        (setq zScale (if (< avgTxtHgt 50.0) 1.0 1000.0))
        (setq zScale (if (= zUnitsMode "M") 1.0 1000.0))
      )

      (princ (strcat "\n>> Parsed " (itoa (length lvlItems))
                     " level text(s) inside site"
                     (if (> skippedOutSite 0) (strcat " (" (itoa skippedOutSite) " outside site ignored)") "")
                     " | Z Scale: " (if (= zScale 1000.0) "mm (1m=1000)" "m (1m=1)") "."))

      ;; Quick pre-flight confirmation & live toggles
      (initget "Create ZeroFill Ticks ZUnits Gap Cancel")
      (setq ans (getkword
        (strcat "\nReady to generate MiTS Platforms [Create/ZeroFill/Ticks/ZUnits/Gap/Cancel] <Create> "
                "(ZeroFill:" fillZeroMode
                ", FilterTicks:" filterTicks
                ", Z:" (if (= zScale 1000.0) "mm" "m")
                ", Gap:" (mp:fmt2dec gapTol) "): ")))

      (while (member ans '("ZeroFill" "Ticks" "ZUnits" "Gap"))
        (cond
          ((= ans "ZeroFill")
           (setq fillZeroMode (if (= fillZeroMode "Yes") "No" "Yes")
                 *mp-fillzero* fillZeroMode))
          ((= ans "Ticks")
           (setq filterTicks (if (= filterTicks "Yes") "No" "Yes")
                 *mp-ticks*  filterTicks))
          ((= ans "ZUnits")
           (initget "Auto Millimeters Meters")
           (setq ans (getkword "\nZ elevation scale [Auto/Millimeters/Meters] <Auto>: "))
           (cond
             ((= ans "Meters")      (setq zUnitsMode "M"    zScale 1.0    *mp-zunits* "M"))
             ((= ans "Millimeters") (setq zUnitsMode "MM"   zScale 1000.0 *mp-zunits* "MM"))
             (T                     (setq zUnitsMode "AUTO" zScale (if (< avgTxtHgt 50.0) 1.0 1000.0) *mp-zunits* "AUTO"))
           ))
          ((= ans "Gap")
           (initget 4)
           (setq h (getreal (strcat "\nBoundary gap tolerance (HPGAPTOL) <" (mp:fmt2dec gapTol) ">: ")))
           (if h (setq gapTol h *mp-gaptol* h)))
        )
        (initget "Create ZeroFill Ticks ZUnits Gap Cancel")
        (setq ans (getkword
          (strcat "\nReady to generate MiTS Platforms [Create/ZeroFill/Ticks/ZUnits/Gap/Cancel] <Create> "
                  "(ZeroFill:" fillZeroMode
                  ", FilterTicks:" filterTicks
                  ", Z:" (if (= zScale 1000.0) "mm" "m")
                  ", Gap:" (mp:fmt2dec gapTol) "): ")))
      )

      (if (= ans "Cancel")
        (princ "\n>> MITSPLAT cancelled.")
        (progn
          (mp:ensure-layer platLay 4) ;; Cyan closed MiTS platform polygons
          (mp:ensure-layer txtLay  2) ;; Yellow interior level text (Orange = 0.00)

          (setq candRes    (mp:build-candidate-ss ssSite ssLayout lvlItems lvlLayers avgTxtHgt)
                ssBound    (nth 0 candRes)
                layoutSegs (nth 1 candRes)
                hasInserts (nth 2 candRes))

          (command "_.UNDO" "_Begin")
          (setq undoOn T)
          (setvar "OSMODE" 0)

          ;; Zoom to full Site Boundary extents so -BOUNDARY sees every single edge
          (setq siteBox (mp:ss-bbox ssBound))
          (if siteBox
            (progn
              (setq pMinSite  (car siteBox)
                    pMaxSite  (cadr siteBox)
                    siteW     (max 10.0 (- (car pMaxSite) (car pMinSite)))
                    siteH     (max 10.0 (- (cadr pMaxSite) (cadr pMinSite)))
                    padX      (* siteW 0.06)
                    padY      (* siteH 0.06)
                    viewSaved T)
              (vl-catch-all-apply
                '(lambda ()
                   (command "_.ZOOM" "_W"
                            (trans (list (- (car pMinSite) padX) (- (cadr pMinSite) padY) 0.0) 0 1)
                            (trans (list (+ (car pMaxSite) padX) (+ (cadr pMaxSite) padY) 0.0) 0 1))
                 )
              )
            )
          )

          (setq polyRecords nil)

          ;; --- PASS 1: Trace pockets at all Level Text centers -------------
          (if lvlItems
            (progn
              (princ "\n>> Pass 1: Tracing labelled platform pockets...")
              (setq rawPolys    (mp:run-boundary-batch ssBound (mapcar 'car lvlItems))
                    polyRecords (mp:ingest-raw-polys rawPolys polyRecords avgTxtHgt))

              ;; --- PASS 2: 8-direction offset probe for missed level texts -
              (setq unmatchedLvls nil)
              (foreach lv lvlItems
                (if (not (mp:pt-in-any-rec-p (nth 0 lv) polyRecords))
                  (setq unmatchedLvls (cons lv unmatchedLvls))
                )
              )
              (if unmatchedLvls
                (progn
                  (princ (strcat "\n>> Pass 2: Probing " (itoa (length unmatchedLvls)) " missed level(s)..."))
                  (setq probePts nil offD (* avgTxtHgt 0.9) offD2 (* avgTxtHgt 1.25))
                  (foreach lv unmatchedLvls
                    (setq cen      (nth 0 lv)
                          probePts (cons (list (car cen) (+ (cadr cen) offD) 0.0) probePts)
                          probePts (cons (list (car cen) (- (cadr cen) offD) 0.0) probePts)
                          probePts (cons (list (+ (car cen) offD) (cadr cen) 0.0) probePts)
                          probePts (cons (list (- (car cen) offD) (cadr cen) 0.0) probePts)
                          probePts (cons (list (+ (car cen) offD2) (+ (cadr cen) offD2) 0.0) probePts)
                          probePts (cons (list (- (car cen) offD2) (+ (cadr cen) offD2) 0.0) probePts)
                          probePts (cons (list (+ (car cen) offD2) (- (cadr cen) offD2) 0.0) probePts)
                          probePts (cons (list (- (car cen) offD2) (- (cadr cen) offD2) 0.0) probePts))
                  )
                  (setq rawPolys2   (mp:run-boundary-batch ssBound probePts)
                        polyRecords (mp:ingest-raw-polys rawPolys2 polyRecords avgTxtHgt))
                )
              )
            )
          )

          ;; --- PASS 3: Discover ALL remaining unlabelled pockets (Level 0.00) ---
          (if (= fillZeroMode "Yes")
            (progn
              (princ "\n>> Pass 3: Scanning for all unlabelled pockets (will assign Level 0.00)...")
              (setq edgeProbes (mp:generate-edge-probes layoutSegs siteOuterRec polyRecords avgTxtHgt))
              ;; Process in chunks of 35 so newly found pockets eliminate redundant probes early
              (while edgeProbes
                (setq batchPts nil chunkIdx 0)
                (while (and edgeProbes (< chunkIdx 35))
                  (setq p          (car edgeProbes)
                        edgeProbes (cdr edgeProbes))
                  (if (not (mp:pt-in-any-rec-p p polyRecords))
                    (setq batchPts (cons p batchPts)
                          chunkIdx (1+ chunkIdx))
                  )
                )
                (if batchPts
                  (progn
                    (setq rawPolys2   (mp:run-boundary-batch ssBound batchPts)
                          polyRecords (mp:ingest-raw-polys rawPolys2 polyRecords avgTxtHgt))
                  )
                )
              )
            )
          )

          ;; Restore original view
          (if viewSaved
            (progn
              (vl-catch-all-apply '(lambda () (command "_.ZOOM" "_C" oldCtr oldSize)))
              (setq viewSaved nil)
            )
          )

          ;; Match every level text to its TIGHTEST (smallest-area) enclosing polygon
          (setq platMatches nil unmatchedLvls nil)
          (foreach lv lvlItems
            (setq bestIdx nil bestArea 1.0e99 recIdx 0)
            (foreach polyRec polyRecords
              (if (mp:pt-in-rec-p (nth 0 lv) polyRec)
                (if (< (nth 2 polyRec) bestArea)
                  (setq bestArea (nth 2 polyRec)
                        bestIdx  recIdx)
                )
              )
              (setq recIdx (1+ recIdx))
            )
            (if bestIdx
              (if (assoc bestIdx platMatches)
                (setq platMatches
                  (subst (cons bestIdx (cons lv (cdr (assoc bestIdx platMatches))))
                         (assoc bestIdx platMatches)
                         platMatches))
                (setq platMatches (cons (cons bestIdx (list lv)) platMatches))
              )
              (setq unmatchedLvls (cons lv unmatchedLvls))
            )
          )

          ;; Emit clean elevated MITS-PLATFORM polylines & MITS-PLATFORM-TXT labels
          (setq createdLvlCount 0 createdZeroCount 0 multiLvlCount 0 recIdx 0)
          (foreach polyRec polyRecords
            (setq rec (assoc recIdx platMatches))
            (cond
              ;; Case A: Pocket has detected Level Text(s)
              (rec
               (setq lvList (cdr rec)
                     sumZ   0.0
                     minZ   1.0e99
                     maxZ   -1.0e99)
               (foreach lv lvList
                 (setq val  (nth 1 lv)
                       sumZ (+ sumZ val)
                       minZ (min minZ val)
                       maxZ (max maxZ val))
               )
               (setq useLvl (/ sumZ (float (length lvList))))
               (if (> (- maxZ minZ) 0.015)
                 (setq multiLvlCount (1+ multiLvlCount))
               )
               (setq zElev (* useLvl zScale)
                     lblPt (mp:find-interior-pt polyRec (nth 0 (car lvList)))
                     hAuto (if (> avgTxtHgt 0.0) avgTxtHgt (* 1.5 zScale))
                     pEnt  (mp:make-platform-poly (nth 0 polyRec) zElev platLay)
                     tEnt  (mp:make-platform-text (strcat lblPrefix (mp:fmt2dec useLvl)) lblPt hAuto txtLay nil))
               (if pEnt (setq createdLvlCount (1+ createdLvlCount))))

              ;; Case B: Pocket has NO level text -> Create with Level 0.00 (Orange label for easy review)
              ((= fillZeroMode "Yes")
               (setq lblPt (mp:find-interior-pt polyRec nil)
                     hAuto (if (> avgTxtHgt 0.0) avgTxtHgt (* 1.5 zScale))
                     pEnt  (mp:make-platform-poly (nth 0 polyRec) 0.0 platLay)
                     tEnt  (mp:make-platform-text (strcat lblPrefix "0.00") lblPt hAuto txtLay 30))
               (if pEnt (setq createdZeroCount (1+ createdZeroCount))))
            )
            (setq recIdx (1+ recIdx))
          )

          (command "_.UNDO" "_End")
          (setq undoOn nil)

          ;; Summary Report
          (princ "\n==================================================================")
          (princ (strcat "\n  MITSPLAT v3.0 COMPLETE: Created "
                         (itoa (+ createdLvlCount createdZeroCount)) " MiTS Platform(s)"))
          (princ (strcat "\n  - With Detected Level : " (itoa createdLvlCount) " (Yellow text, Z in " (if (= zScale 1000.0) "mm" "m") ")"))
          (princ (strcat "\n  - Unlabelled (0.00)   : " (itoa createdZeroCount) " (Orange text, Z = 0.00)"))
          (princ (strcat "\n  - Output Layers       : [" platLay "] & [" txtLay "]"))
          (if (> multiLvlCount 0)
            (princ (strcat "\n  - Multi-Level Pockets : " (itoa multiLvlCount)
                           " (averaged; add divider line if stepped)."))
          )
          (if unmatchedLvls
            (princ (strcat "\n  - Unmatched Levels    : " (itoa (length unmatchedLvls))
                           " (try increasing [Gap] if boundaries aren't closed)."))
          )
          (princ "\n==================================================================")
        )
      )
    )
  )

  (mp:cleanup-hash)
  (if oldGap    (vl-catch-all-apply 'setvar (list "HPGAPTOL" oldGap)))
  (if oldDimzin (setvar "DIMZIN" oldDimzin))
  (if oldOs     (setvar "OSMODE" oldOs))
  (if oldCmd    (setvar "CMDECHO" oldCmd))
  (princ)
)

;; Quick Command Aliases
(defun c:mplat ()   (c:mitsplat))
(defun c:platlvl () (c:mitsplat))
(defun c:ewplat ()  (c:mitsplat))
(princ "\nMITSPLAT v3.0 loaded. Type MITSPLAT, MPLAT, PLATLVL, or EWPLAT to run.")
(princ)