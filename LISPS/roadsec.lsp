;;; ==========================================================================
;;; SYSTEM      : Civil & Infrastructure CAD Automation Suite
;;; MODULE      : roadsec.lsp
;;; COMMAND     : ROADSEC (Aliases: RSEC, ROADLONG, PLINESEC)
;;; DESCRIPTION : Automated Road Longitudinal Section Generator (v2.0)
;;;               - Popup DCL Settings Dialog (matching SEWSECTION workflow)
;;;               - Auto-detects FFL / RFL / RL / PL texts along Road Polyline
;;;               - New Standard Template:
;;;                   * Left Y-Axis Elevation Ruler with Red 5m tick labels
;;;                   * "Datum R.L 0.000m" header & 2-row enclosed data table:
;;;                     Row 1: "Road Level" (white vertical 0.00)
;;;                     Row 2: "Chainage/Station (road1)" (cyan vertical CH 0.00)
;;;                   * Blue LWPOLYLINE profile + Yellow circles at PVI nodes
;;;                   * Grey vertical lines at regular stations, Red at PVI nodes
;;;                   * Red "Gradient 1:XXX, XXm" callouts beneath each grade span
;;;                   * Bottom "LONG. SECTION X" + HOR/VER scale annotation
;;; COMPATIBILITY: Universal (AutoCAD 2018-2026, AutoCAD LT 2024+, GstarCAD)
;;; ==========================================================================

(vl-load-com)

;; Persistent session defaults across ROADSEC runs
(if (null *rsec:hScaleIdx*)   (setq *rsec:hScaleIdx*   "1"))              ; "1" = 1:500 (0=1:200, 1=1:500, 2=1:1000, 3=1:1500, 4=1:2000)
(if (null *rsec:vScaleMode*)  (setq *rsec:vScaleMode*  "500"))            ; "100" | "200" | "500" | "1000"
(if (null *rsec:autoDatum*)   (setq *rsec:autoDatum*   "0"))              ; "0" = Manual Datum (default 0.000m), "1" = Auto +10m step
(if (null *rsec:manualDatum*) (setq *rsec:manualDatum* "0.000"))          ; Manual Datum R.L (m)
(if (null *rsec:tickStep*)    (setq *rsec:tickStep*    "5"))              ; Y-Axis elevation tick step (m)
(if (null *rsec:stepInt*)     (setq *rsec:stepInt*     "50"))             ; Regular chainage interval (m)
(if (null *rsec:corridor*)    (setq *rsec:corridor*    "25"))             ; Level text search corridor (m)
(if (null *rsec:unitsMode*)   (setq *rsec:unitsMode*   "MM"))             ; "MM" (1m=1000) | "M" (1m=1)
(if (null *rsec:secTitle*)    (setq *rsec:secTitle*    "LONG. SECTION 1"))
(if (null *rsec:roadName*)    (setq *rsec:roadName*    "road1"))

(defun c:roadsec ( / *error* oldCmd oldOs oldDimzin undoStarted dclFile dclId dlgOK
                     ;; --- settings & state ---
                     unitsPerM hScale vScale searchCorridorM stepIntervalM
                     yTickStepM includeTextStns autoDatum manualDatum
                     secTitle roadName
                     ;; --- helper functions ---
                     rs:cleanup rs:tmpName rs:writeDCL rs:runDialog rs:askCLI
                     rs:esc rs:trim rs:fmtdec rs:fmt2dec rs:fmt3dec
                     ensure-layer ensure-textstyle mk-line mk-lwpoly mk-circle mk-text
                     get-text-raw parse-level-str get-text-center-wcs
                     get-poly-pts-wcs project-pt-to-poly sort-nodes-by-ch
                     interp-z-at-ch build-station-list compute-datum
                     draw-road-section
                     ;; --- working variables ---
                     polySel polyEnt pickPtWcs polyPts totalLenM
                     refSel refEnt refLay corridorUnits
                     ssTexts i e ptCen projRes offDistM chM parsed zVal lblTxt
                     rawNodes sortedNodes stnList datumVal ptIns )

  (setq oldCmd      (getvar "CMDECHO")
        oldOs       (getvar "OSMODE")
        oldDimzin   (getvar "DIMZIN")
        undoStarted nil
        dclFile     nil
        dclId       nil)
  (setvar "CMDECHO" 0)
  (setvar "DIMZIN" 0)

  ;; =========================================================================
  ;; 1. CLEANUP, ERROR HANDLING & FORMATTING HELPERS
  ;; =========================================================================
  (defun rs:cleanup ()
    (if (and dclId (> dclId 0))
      (progn (unload_dialog dclId) (setq dclId nil))
    )
    (if (and dclFile (findfile dclFile) (boundp 'vl-file-delete))
      (vl-file-delete dclFile)
    )
  )

  (defun *error* (msg)
    (rs:cleanup)
    (if undoStarted
      (progn
        (if (boundp 'command-s)
          (vl-catch-all-apply '(lambda () (command-s "_.UNDO" "_End")))
          (vl-catch-all-apply '(lambda () (command "_.UNDO" "_End")))
        )
        (setq undoStarted nil)
      )
    )
    (if oldDimzin (setvar "DIMZIN" oldDimzin))
    (if oldOs     (setvar "OSMODE" oldOs))
    (if oldCmd    (setvar "CMDECHO" oldCmd))
    (if (and msg (not (member (strcase msg) '("CONSOLE BREAK" "FUNCTION CANCELLED" "QUIT / EXIT ABORT"))))
      (princ (strcat "\n[ROADSEC Error]: " msg))
    )
    (princ)
  )

  (defun rs:tmpName ()
    (if (boundp 'vl-filename-mktemp)
      (vl-filename-mktemp "roadsec.dcl")
      (strcat (cond ((getenv "TEMP")) ((getenv "TMP")) (".")) "\\roadsec_" (itoa (getvar "MILLISECS")) ".dcl")
    )
  )

  (defun rs:esc (str / k ch out)
    (setq k 1 out "")
    (while (<= k (strlen str))
      (setq ch (substr str k 1))
      (setq out (strcat out (if (member ch '("`" "*" "?" "#" "@" "." "~" "[" "]" ",")) "`" "") ch))
      (setq k (1+ k))
    )
    out
  )

  (defun rs:trim (s / len i1 i2)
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

  (defun rs:fmtdec (val dp / s dotPos decLen)
    (setvar "DIMZIN" 0)
    (setq s (rtos (if (numberp val) (float val) 0.0) 2 dp))
    (if (= (substr s 1 1) ".")  (setq s (strcat "0" s)))
    (if (= (substr s 1 2) "-.") (setq s (strcat "-0." (substr s 3))))
    (setq dotPos (vl-string-search "." s))
    (if (null dotPos)
      (progn
        (if (> dp 0)
          (progn
            (setq s (strcat s "."))
            (repeat dp (setq s (strcat s "0")))
          )
        )
        s
      )
      (progn
        (setq decLen (- (strlen s) dotPos 1))
        (while (< decLen dp)
          (setq s      (strcat s "0")
                decLen (1+ decLen))
        )
        s
      )
    )
  )

  (defun rs:fmt2dec (val) (rs:fmtdec val 2))
  (defun rs:fmt3dec (val) (rs:fmtdec val 3))

  ;; =========================================================================
  ;; 2. POPUP DIALOG (DCL) GENERATOR & CONTROLLER (Matches SEWSECTION)
  ;; =========================================================================
  (defun rs:writeDCL (path / fh)
    (if (setq fh (open path "w"))
      (progn
        (write-line "roadsec : dialog {" fh)
        (write-line "  label = \"Road Longitudinal Section Generator (ROADSEC v2.0)\";" fh)
        (write-line "  : boxed_column {" fh)
        (write-line "    label = \"1. Drawing Scale Settings\";" fh)
        (write-line "    : popup_list { key = \"hscale\"; label = \"Horizontal Scale (HOR):\"; width = 22; }" fh)
        (write-line "    : row {" fh)
        (write-line "      : text { label = \"Vertical Scale (VER):\"; width = 22; }" fh)
        (write-line "      : radio_row {" fh)
        (write-line "        : radio_button { key = \"v100\";  label = \"1:100\"; }" fh)
        (write-line "        : radio_button { key = \"v200\";  label = \"1:200\"; }" fh)
        (write-line "        : radio_button { key = \"v500\";  label = \"1:500\"; }" fh)
        (write-line "        : radio_button { key = \"v1000\"; label = \"1:1000\"; }" fh)
        (write-line "      }" fh)
        (write-line "    }" fh)
        (write-line "  }" fh)
        (write-line "  : boxed_column {" fh)
        (write-line "    label = \"2. Datum, Elevation Ruler & Chainage Settings\";" fh)
        (write-line "    : toggle { key = \"autodatum\"; label = \"Automatic Datum (Adds 10m step when min level >= 10m)\"; }" fh)
        (write-line "    : row {" fh)
        (write-line "      : edit_box { key = \"mandatum\"; label = \"Datum R.L (m):\"; edit_width = 10; }" fh)
        (write-line "      : edit_box { key = \"tickstep\"; label = \"Y-Axis Step (m):\"; edit_width = 8; }" fh)
        (write-line "    }" fh)
        (write-line "    : row {" fh)
        (write-line "      : edit_box { key = \"stepint\";  label = \"Chainage Interval (m):\"; edit_width = 10; }" fh)
        (write-line "      : edit_box { key = \"corridor\"; label = \"Search Corridor (m):\"; edit_width = 8; }" fh)
        (write-line "    }" fh)
        (write-line "    : row {" fh)
        (write-line "      : text { label = \"Drawing Units:\"; width = 22; }" fh)
        (write-line "      : radio_row {" fh)
        (write-line "        : radio_button { key = \"u_mm\"; label = \"Millimeters (1m = 1000)\"; }" fh)
        (write-line "        : radio_button { key = \"u_m\";  label = \"Meters (1m = 1)\"; }" fh)
        (write-line "      }" fh)
        (write-line "    }" fh)
        (write-line "  }" fh)
        (write-line "  : boxed_column {" fh)
        (write-line "    label = \"3. Section Title & Road Label\";" fh)
        (write-line "    : edit_box { key = \"sectitle\"; label = \"Section Title:\"; edit_width = 30; }" fh)
        (write-line "    : edit_box { key = \"roadname\"; label = \"Chainage/Station Label:\"; edit_width = 30; }" fh)
        (write-line "  }" fh)
        (write-line "  spacer;" fh)
        (write-line "  ok_cancel;" fh)
        (write-line "  errtile;" fh)
        (write-line "}" fh)
        (close fh)
        T
      )
      nil
    )
  )

  (defun rs:runDialog ( / res )
    (setq res nil dclFile (rs:tmpName))
    (if (rs:writeDCL dclFile)
      (progn
        (setq dclId (load_dialog dclFile))
        (if (and dclId (>= dclId 1) (new_dialog "roadsec" dclId))
          (progn
            (start_list "hscale")
            (mapcar 'add_list '("1:200" "1:500 (Default)" "1:1000" "1:1500" "1:2000"))
            (end_list)
            (set_tile "hscale" *rsec:hScaleIdx*)

            (set_tile "v100"  (if (= *rsec:vScaleMode* "100")  "1" "0"))
            (set_tile "v200"  (if (= *rsec:vScaleMode* "200")  "1" "0"))
            (set_tile "v500"  (if (= *rsec:vScaleMode* "500")  "1" "0"))
            (set_tile "v1000" (if (= *rsec:vScaleMode* "1000") "1" "0"))

            (set_tile "autodatum" *rsec:autoDatum*)
            (set_tile "mandatum"  *rsec:manualDatum*)
            (set_tile "tickstep"  *rsec:tickStep*)
            (set_tile "stepint"   *rsec:stepInt*)
            (set_tile "corridor"  *rsec:corridor*)
            (mode_tile "mandatum" (if (= *rsec:autoDatum* "1") 1 0))

            (set_tile "u_mm" (if (= *rsec:unitsMode* "MM") "1" "0"))
            (set_tile "u_m"  (if (= *rsec:unitsMode* "M")  "1" "0"))

            (set_tile "sectitle" *rsec:secTitle*)
            (set_tile "roadname" *rsec:roadName*)

            (action_tile "autodatum"
              "(setq *rsec:autoDatum* $value) (mode_tile \"mandatum\" (if (= *rsec:autoDatum* \"1\") 1 0))")

            (action_tile "accept"
              (strcat
                "(setq *rsec:hScaleIdx* (get_tile \"hscale\") "
                "*rsec:vScaleMode* (cond ((= (get_tile \"v100\") \"1\") \"100\") "
                "                        ((= (get_tile \"v200\") \"1\") \"200\") "
                "                        ((= (get_tile \"v1000\") \"1\") \"1000\") "
                "                        (T \"500\")) "
                "*rsec:autoDatum*   (get_tile \"autodatum\") "
                "*rsec:manualDatum* (get_tile \"mandatum\") "
                "*rsec:tickStep*    (get_tile \"tickstep\") "
                "*rsec:stepInt*     (get_tile \"stepint\") "
                "*rsec:corridor*    (get_tile \"corridor\") "
                "*rsec:unitsMode*   (if (= (get_tile \"u_m\") \"1\") \"M\" \"MM\") "
                "*rsec:secTitle*    (get_tile \"sectitle\") "
                "*rsec:roadName*    (get_tile \"roadname\")) "
                "(cond "
                "((or (null (distof *rsec:tickStep*)) (<= (distof *rsec:tickStep*) 0.0)) "
                " (set_tile \"error\" \"Enter a valid positive Y-Axis Step (e.g. 5).\")) "
                "((or (null (distof *rsec:stepInt*)) (< (distof *rsec:stepInt*) 0.0)) "
                " (set_tile \"error\" \"Enter a valid Chainage Interval >= 0 (e.g. 50).\")) "
                "((or (null (distof *rsec:corridor*)) (<= (distof *rsec:corridor*) 0.0)) "
                " (set_tile \"error\" \"Enter a valid Search Corridor > 0 (e.g. 25).\")) "
                "(T (done_dialog 1)))"))

            (action_tile "cancel" "(done_dialog 0)")
            (setq res (start_dialog))
          )
        )
      )
    )
    (rs:cleanup)
    res
  )

  (defun rs:askCLI ( / ans )
    (initget 6)
    (setq ans (getreal (strcat "\nHorizontal Scale 1:X <"
                               (nth (atoi *rsec:hScaleIdx*) '("200" "500" "1000" "1500" "2000")) ">: ")))
    (if ans
      (setq *rsec:hScaleIdx*
        (cond ((<= ans 250.0) "0") ((<= ans 750.0) "1") ((<= ans 1250.0) "2") ((<= ans 1750.0) "3") (T "4")))
    )
    (initget 6)
    (setq ans (getreal (strcat "\nVertical Scale 1:Y <" *rsec:vScaleMode* ">: ")))
    (if ans (setq *rsec:vScaleMode* (rtos ans 2 0)))
    (initget 4)
    (setq ans (getreal (strcat "\nChainage Interval (m) <" *rsec:stepInt* ">: ")))
    (if ans (setq *rsec:stepInt* (rtos ans 2 1)))
    1
  )

  ;; =========================================================================
  ;; 3. CAD LAYER, STYLE & ENTITY CREATION HELPERS
  ;; =========================================================================
  (defun ensure-layer (nm col ltype)
    (if (not (tblsearch "LAYER" nm))
      (progn
        (entmake (list '(0 . "LAYER")
                       '(100 . "AcDbSymbolTableRecord")
                       '(100 . "AcDbLayerTableRecord")
                       (cons 2 nm)
                       '(70 . 0)
                       (cons 62 col)
                       (cons 6 ltype)))
        (if (not (tblsearch "LAYER" nm))
          (command "_.-LAYER" "_N" nm "_C" col nm "")
        )
      )
    )
  )

  (defun ensure-textstyle (nm wid)
    (if (not (tblsearch "STYLE" nm))
      (entmake (list '(0 . "STYLE")
                     '(100 . "AcDbSymbolTableRecord")
                     '(100 . "AcDbTextStyleTableRecord")
                     (cons 2 nm)
                     '(70 . 0)
                     '(40 . 0.0)
                     (cons 41 wid)
                     '(50 . 0.0)
                     '(71 . 0)
                     '(3 . "romans.shx")
                     '(4 . "")))
    )
  )

  (defun mk-line (lay col p1 p2 / data)
    (setq data (list '(0 . "LINE")
                     '(100 . "AcDbEntity")
                     (cons 8 lay)))
    (if col (setq data (append data (list (cons 62 col)))))
    (setq data (append data (list '(100 . "AcDbLine")
                                  (list 10 (car p1) (cadr p1) 0.0)
                                  (list 11 (car p2) (cadr p2) 0.0))))
    (entmake data)
  )

  (defun mk-lwpoly (lay col pts isClosed / data p)
    (setq data (list '(0 . "LWPOLYLINE")
                     '(100 . "AcDbEntity")
                     (cons 8 lay)))
    (if col (setq data (append data (list (cons 62 col)))))
    (setq data (append data (list '(100 . "AcDbPolyline")
                                  (cons 90 (length pts))
                                  (cons 70 (if isClosed 1 0)))))
    (foreach p pts
      (setq data (append data (list (list 10 (car p) (cadr p)))))
    )
    (entmake data)
  )

  (defun mk-circle (lay col cen rad / data)
    (setq data (list '(0 . "CIRCLE")
                     '(100 . "AcDbEntity")
                     (cons 8 lay)))
    (if col (setq data (append data (list (cons 62 col)))))
    (setq data (append data (list '(100 . "AcDbCircle")
                                  (list 10 (car cen) (cadr cen) 0.0)
                                  (cons 40 rad))))
    (entmake data)
  )

  (defun mk-text (lay col sty str pt hgt rot wid hJust vJust / data)
    (setq data (list '(0 . "TEXT")
                     '(100 . "AcDbEntity")
                     (cons 8 lay)))
    (if col (setq data (append data (list (cons 62 col)))))
    (setq data (append data (list '(100 . "AcDbText")
                                  (list 10 (car pt) (cadr pt) 0.0)
                                  (cons 40 hgt)
                                  (cons 1 str)
                                  (cons 50 rot)
                                  (cons 41 wid)
                                  (cons 7 sty)
                                  (cons 72 hJust))))
    (if (or (/= hJust 0) (/= vJust 0))
      (setq data (append data (list (list 11 (car pt) (cadr pt) 0.0))))
    )
    (setq data (append data (list '(100 . "AcDbText") (cons 73 vJust))))
    (entmake data)
  )

  ;; =========================================================================
  ;; 4. TEXT LEVEL PARSER & TRUE VISUAL CENTER
  ;; =========================================================================
  (defun get-text-raw (ent / elist typ res obj item)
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
        ((= typ "MULTILEADER")
         (setq res "")
         (foreach item elist
           (if (and (= (car item) 304)
                    (= (type (cdr item)) 'STR)
                    (/= (strcase (cdr item)) "LEADER_LINE{")
                    (= res ""))
             (setq res (cdr item))
           )
         ))
        ((= typ "MTEXT")
         (setq res "")
         (foreach item elist
           (if (and (or (= (car item) 3) (= (car item) 1))
                    (= (type (cdr item)) 'STR))
             (setq res (strcat res (cdr item)))
           )
         ))
        (T
         (setq res (if (assoc 1 elist) (cdr (assoc 1 elist)) "")))
      )
    )
    (if (and res (= (type res) 'STR)) res "")
  )

  (defun parse-level-str (raw / len i loopP ch sec semi vis pBrace uVis
                                numStart numStr hasDot nextCh val)
    (setq len (strlen raw) i 1 loopP T)
    (while (and loopP (<= i len))
      (setq ch  (substr raw i 1)
            sec (if (< i len) (substr raw (1+ i) 1) ""))
      (cond
        ((= ch "{") (setq i (1+ i)))
        ((and (= ch "\\") (member sec '("F" "f" "W" "w" "H" "h" "C" "c" "T" "t" "Q" "q" "A" "a" "p")))
         (setq semi (vl-string-search ";" raw (1- i)))
         (if semi (setq i (+ semi 2)) (setq loopP nil)))
        ((and (= ch "\\") (member sec '("L" "l" "O" "o" "K" "k" "~")))
         (setq i (+ i 2)))
        (T (setq loopP nil))
      )
    )
    (setq vis (substr raw i))
    (if (setq pBrace (vl-string-search "}" vis))
      (setq vis (substr vis 1 pBrace))
    )
    (setq vis  (rs:trim vis)
          uVis (strcase vis))

    (if (or (= vis "")
            (wcmatch uVis "*%%C*,*1:#*,*CH *,*CH.*,*{*")
            (and (wcmatch uVis "*M") (not (wcmatch uVis "*FFL*,*RFL*,*RL*,*PL*,*GL*,*IL*,*LVL*"))))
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
                (T
                 (setq len (- len)))
              )
            )
            (setq val (distof numStr))
            (if (and val (or hasDot (wcmatch uVis "*FFL*,*RFL*,*RL*,*PL*,*GL*,*IL*,*LVL*")))
              (list val vis)
              nil
            )
          )
        )
      )
    )
  )

  (defun get-text-center-wcs (ent / ed typ p10 ang tb bMin bMax locCx locCy ocsPt wcsPt
                                    w h att dx dy ux uy vx vy cx cy)
    (setq ed  (entget ent)
          typ (cdr (assoc 0 ed)))
    (cond
      ((= typ "TEXT")
       (setq p10 (cdr (assoc 10 ed))
             ang (if (assoc 50 ed) (cdr (assoc 50 ed)) 0.0)
             tb  (textbox ed))
       (if tb
         (progn
           (setq bMin  (car tb)
                 bMax  (cadr tb)
                 locCx (/ (+ (car bMin) (car bMax)) 2.0)
                 locCy (/ (+ (cadr bMin) (cadr bMax)) 2.0)
                 ocsPt (list (+ (car p10) (- (* locCx (cos ang)) (* locCy (sin ang))))
                             (+ (cadr p10) (+ (* locCx (sin ang)) (* locCy (cos ang))))
                             0.0)
                 wcsPt (trans ocsPt ent 0))
           (list (car wcsPt) (cadr wcsPt) 0.0)
         )
         (progn
           (setq wcsPt (trans p10 ent 0))
           (list (car wcsPt) (cadr wcsPt) 0.0)
         )
       ))
      ((= typ "MTEXT")
       (setq p10 (cdr (assoc 10 ed))
             w   (if (assoc 42 ed) (cdr (assoc 42 ed)) 0.0)
             h   (if (assoc 43 ed) (cdr (assoc 43 ed)) (if (assoc 40 ed) (cdr (assoc 40 ed)) 0.0))
             att (if (assoc 71 ed) (cdr (assoc 71 ed)) 1)
             ang (if (assoc 11 ed)
                   (angle '(0.0 0.0 0.0) (cdr (assoc 11 ed)))
                   (if (assoc 50 ed) (cdr (assoc 50 ed)) 0.0)))
       (setq dx (cond ((member att '(1 4 7)) (/ w 2.0))
                      ((member att '(2 5 8)) 0.0)
                      (T (/ w -2.0)))
             dy (cond ((member att '(1 2 3)) (/ h -2.0))
                      ((member att '(4 5 6)) 0.0)
                      (T (/ h 2.0))))
       (setq ux (cos ang) uy (sin ang)
             vx (- (sin ang)) vy (cos ang)
             cx (+ (car p10) (* dx ux) (* dy vx))
             cy (+ (cadr p10) (* dx uy) (* dy vy)))
       (list cx cy 0.0))
      (T
       (setq p10 (cdr (assoc 10 ed)))
       (list (car p10) (cadr p10) 0.0))
    )
  )

  ;; =========================================================================
  ;; 5. PURE DXF POLYLINE EXTRACTOR & PERPENDICULAR CHAINAGE PROJECTOR
  ;; =========================================================================
  (defun get-poly-pts-wcs (ent pickPtWcs / ed typ pts d wcsPt sub subEd)
    (setq ed  (entget ent)
          typ (cdr (assoc 0 ed))
          pts nil)
    (cond
      ((= typ "LINE")
       (setq pts (list (list (car (cdr (assoc 10 ed))) (cadr (cdr (assoc 10 ed))) 0.0)
                       (list (car (cdr (assoc 11 ed))) (cadr (cdr (assoc 11 ed))) 0.0))))
      ((= typ "LWPOLYLINE")
       (foreach d ed
         (if (= (car d) 10)
           (progn
             (setq wcsPt (trans (list (cadr d) (caddr d) 0.0) ent 0))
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
    (if (and (>= (length pts) 2) pickPtWcs)
      (if (< (distance pickPtWcs (last pts)) (distance pickPtWcs (car pts)))
        (progn
          (princ "\n>> Clicked nearer to end of polyline: Chainage 0.00m set to clicked end.")
          (setq pts (reverse pts))
        )
      )
    )
    pts
  )

  (defun project-pt-to-poly (pt polyPts / idx cumDist minDist bestCh pA pB dx dy segLenSq tVal projPt dPerp)
    (setq idx 0 cumDist 0.0 minDist 1.0e99 bestCh 0.0)
    (while (< idx (1- (length polyPts)))
      (setq pA       (nth idx polyPts)
            pB       (nth (1+ idx) polyPts)
            dx       (- (car pB) (car pA))
            dy       (- (cadr pB) (cadr pA))
            segLenSq (+ (* dx dx) (* dy dy)))
      (if (> segLenSq 1.0e-8)
        (progn
          (setq tVal (/ (+ (* (- (car pt) (car pA)) dx)
                           (* (- (cadr pt) (cadr pA)) dy))
                        segLenSq))
          (setq tVal   (max 0.0 (min 1.0 tVal))
                projPt (list (+ (car pA) (* tVal dx))
                             (+ (cadr pA) (* tVal dy))
                             0.0)
                dPerp  (distance (list (car pt) (cadr pt) 0.0) projPt))
          (if (< dPerp minDist)
            (setq minDist dPerp
                  bestCh  (+ cumDist (* tVal (sqrt segLenSq))))
          )
          (setq cumDist (+ cumDist (sqrt segLenSq)))
        )
      )
      (setq idx (1+ idx))
    )
    (list minDist bestCh)
  )

  (defun sort-nodes-by-ch (nodes / sorted item out lastItem)
    (setq sorted (vl-sort nodes '(lambda (a b) (< (car a) (car b))))
          out    nil)
    (foreach item sorted
      (if (null out)
        (setq out (list item))
        (progn
          (setq lastItem (last out))
          (if (< (abs (- (car item) (car lastItem))) 0.25)
            (if (< (nth 3 item) (nth 3 lastItem))
              (setq out (append (reverse (cdr (reverse out))) (list item)))
            )
            (setq out (append out (list item)))
          )
        )
      )
    )
    out
  )

  (defun interp-z-at-ch (chM sortedNodes / n0 nLast idx found nA nB chA chB zA zB)
    (setq n0 (car sortedNodes) nLast (last sortedNodes))
    (cond
      ((<= chM (car n0))    (cadr n0))
      ((>= chM (car nLast)) (cadr nLast))
      (T
       (setq idx 0 found nil)
       (while (and (< idx (1- (length sortedNodes))) (not found))
         (setq nA  (nth idx sortedNodes)
               nB  (nth (1+ idx) sortedNodes)
               chA (car nA) chB (car nB)
               zA  (cadr nA) zB  (cadr nB))
         (if (and (>= chM (- chA 1.0e-6)) (<= chM (+ chB 1.0e-6)))
           (if (> (abs (- chB chA)) 1.0e-6)
             (setq found (+ zA (* (- zB zA) (/ (- chM chA) (- chB chA)))))
             (setq found zA)
           )
         )
         (setq idx (1+ idx))
       )
       (if found found (cadr nLast)))
    )
  )

  ;; Builds station list ((chM zVal stnTag isPVI) ...) from 0.00m to totalLenM
  ;; Marks Start, End, and grade-change (PVI) nodes with isPVI = T!
  (defun build-station-list (totalLenM sortedNodes stepM incText
                             / chList d n uniqueChs rawStns idx ch zVal
                               nStns prevS curS nextS slp1 slp2 isPvi out)
    (setq chList (list 0.0 totalLenM))
    (if (> stepM 0.0)
      (progn
        (setq d stepM)
        (while (< d (- totalLenM 0.25))
          (setq chList (cons d chList)
                d      (+ d stepM))
        )
      )
    )
    (if (= incText "Yes")
      (foreach n sortedNodes
        (setq chList (cons (car n) chList))
      )
    )
    (setq chList    (vl-sort chList '<)
          uniqueChs nil)
    (foreach ch chList
      (if (or (null uniqueChs) (> (- ch (last uniqueChs)) 0.25))
        (setq uniqueChs (append uniqueChs (list ch)))
      )
    )
    (if (> (abs (- (last uniqueChs) totalLenM)) 0.01)
      (setq uniqueChs (append (reverse (cdr (reverse uniqueChs))) (list totalLenM)))
    )

    (setq rawStns nil)
    (foreach ch uniqueChs
      (setq zVal    (interp-z-at-ch ch sortedNodes)
            rawStns (append rawStns (list (list ch zVal (strcat "CH " (rs:fmt2dec ch))))))
    )

    ;; Tag PVI / grade-change stations (Start, End, or slope change > 1e-4)
    (setq nStns (length rawStns)
          idx   0
          out   nil)
    (while (< idx nStns)
      (setq curS (nth idx rawStns))
      (if (or (= idx 0) (= idx (1- nStns)))
        (setq isPvi T)
        (progn
          (setq prevS (nth (1- idx) rawStns)
                nextS (nth (1+ idx) rawStns)
                slp1  (/ (- (cadr curS) (cadr prevS)) (max 1.0e-6 (- (car curS) (car prevS))))
                slp2  (/ (- (cadr nextS) (cadr curS)) (max 1.0e-6 (- (car nextS) (car curS))))
                isPvi (> (abs (- slp2 slp1)) 1.0e-4))
        )
      )
      (setq out (append out (list (list (nth 0 curS) (nth 1 curS) (nth 2 curS) isPvi)))
            idx (1+ idx))
    )
    out
  )

  (defun compute-datum (stnList isAuto manVal / minZ stn tenStep dVal)
    (if (= isAuto "0")
      manVal
      (progn
        (setq minZ 1.0e99)
        (foreach stn stnList
          (if (< (cadr stn) minZ) (setq minZ (cadr stn)))
        )
        (if (>= minZ 10.0)
          (progn
            (setq tenStep (* 10.0 (fix (/ minZ 10.0)))
                  dVal    tenStep)
            (if (> dVal (- minZ 1.0))
              (setq dVal (max 0.0 (float (fix (- minZ 2.0)))))
            )
            dVal
          )
          (if (< minZ 0.0)
            (float (fix (- minZ 2.0)))
            0.0
          )
        )
      )
    )
  )

  ;; =========================================================================
  ;; 6. NEW ROAD LONGITUDINAL SECTION TEMPLATE ENGINE
  ;;    Matches user reference template:
  ;;    - Red Y-Axis elevation ticks (0, 5, 10 ... topElev) along CH 0.00
  ;;    - "Datum R.L 0.000m" above top border
  ;;    - Enclosed 2-row table: "Road Level" (white) & "Chainage/Station (road1)" (cyan)
  ;;    - Full-height vertical station lines (Grey regular, Red at PVI nodes)
  ;;    - Blue profile LWPOLYLINE + Yellow circles at PVI nodes
  ;;    - Red "Gradient 1:XXX, XXm" callouts below each constant-grade span
  ;;    - Bottom "LONG. SECTION X" + "SCALE HOR = 1:XXX / VER = 1:XXX"
  ;; =========================================================================
  (defun draw-road-section (ptBase stnList hSc vSc datumVal tickStepM titleStr roadLbl
                            / x0 y0 hdrW row1H row2H hMult vMult totalDist
                              xStart xEnd yRow1Bot yRow2Bot
                              maxZ topElev yTop elev yTick tickTxtH tickLen
                              idx lastIdx stn chM zVal stnTag isPvi xStn yZ
                              profilePts pviList pIdx pA pB xA yA xB yB
                              segLenM dZ gradStr lenStr xMid yMid )

    (setq x0        (car ptBase)
          y0        (cadr ptBase)
          hdrW      65000.0
          row1H     22000.0
          row2H     34000.0
          hMult     (/ 1000000.0 hSc)
          vMult     (/ 1000000.0 vSc)
          totalDist (car (last stnList))
          xStart    (+ x0 hdrW)
          xEnd      (+ xStart (* totalDist hMult))
          yRow1Bot  (- y0 row1H)
          yRow2Bot  (- yRow1Bot row2H)
          lastIdx   (1- (length stnList)))

    ;; Compute top of Y-axis elevation ruler (rounded up to clean tickStepM multiple with headroom)
    (setq maxZ -1.0e99)
    (foreach stn stnList
      (if (> (cadr stn) maxZ) (setq maxZ (cadr stn)))
    )
    (setq topElev (* tickStepM (float (1+ (fix (/ (+ (max maxZ (+ datumVal 40.0)) tickStepM) tickStepM))))))
    (if (< topElev (+ datumVal (* 6.0 tickStepM)))
      (setq topElev (+ datumVal (* 6.0 tickStepM)))
    )
    (setq yTop (+ y0 (* (- topElev datumVal) vMult)))

    ;; 1. Enclosed 2-Row Data Band Frame (White, Layer RSEC_FRAME)
    (mk-line "RSEC_FRAME" 7 (list x0 y0)       (list xEnd y0))
    (mk-line "RSEC_FRAME" 7 (list x0 yRow1Bot) (list xEnd yRow1Bot))
    (mk-line "RSEC_FRAME" 7 (list x0 yRow2Bot) (list xEnd yRow2Bot))
    (mk-line "RSEC_FRAME" 7 (list x0 y0)       (list x0   yRow2Bot))

    ;; 2. Left Header Labels ("Datum R.L 0.000m", "Road Level", "Chainage/Station (road1)")
    (mk-text "RSEC_FRAME" 7 "T3"
             (strcat "Datum R.L " (rs:fmt3dec datumVal) "m")
             (list (+ x0 5000.0) (+ y0 2200.0))
             3400.0 0.0 0.85 0 0)

    (mk-text "RSEC_FRAME" 7 "T3"
             "Road Level"
             (list (+ x0 5000.0) (- y0 8000.0))
             3400.0 0.0 0.85 0 0)

    (mk-text "RSEC_FRAME" 7 "T3"
             (if (and roadLbl (/= (rs:trim roadLbl) ""))
               (strcat "Chainage/Station (" (rs:trim roadLbl) ")")
               "Chainage/Station")
             (list (+ x0 5000.0) (- yRow1Bot 8000.0))
             3400.0 0.0 0.85 0 0)

    ;; 3. Left Elevation Axis Ruler at CH 0.00 (White vertical line + Red 5m tick labels)
    (mk-line "RSEC_FRAME" 7 (list xStart yRow2Bot) (list xStart (+ yTop (* 0.5 tickStepM vMult))))
    (setq tickTxtH (min 3000.0 (* 0.55 tickStepM vMult))
          tickLen  2800.0
          elev     datumVal)
    (while (<= elev (+ topElev 1.0e-4))
      (setq yTick (+ y0 (* (- elev datumVal) vMult)))
      (mk-line "RSEC_FRAME" 7 (list (- xStart tickLen) yTick) (list xStart yTick))
      (mk-text "RSEC_AXIS" 1 "T3"
               (if (equal elev (fix (+ elev (if (>= elev 0.0) 0.5 -0.5))) 1.0e-3)
                 (itoa (fix (+ elev (if (>= elev 0.0) 0.5 -0.5))))
                 (rs:fmt2dec elev))
               (list (- xStart 800.0) (+ yTick (* 0.18 tickTxtH)))
               tickTxtH 0.0 0.85 2 0)
      (setq elev (+ elev tickStepM))
    )

    ;; 4. Vertical Station Lines, Table Values (White Road Level + Cyan CH), Profile Points & PVI Circles
    (setq idx        0
          profilePts nil
          pviList    nil)
    (while (<= idx lastIdx)
      (setq stn    (nth idx stnList)
            chM    (nth 0 stn)
            zVal   (nth 1 stn)
            stnTag (nth 2 stn)
            isPvi  (nth 3 stn)
            xStn   (+ xStart (* chM hMult))
            yZ     (+ y0 (* (- zVal datumVal) vMult)))

      (setq profilePts (append profilePts (list (list xStn yZ))))
      (if isPvi
        (setq pviList (append pviList (list (list chM zVal xStn yZ))))
      )

      ;; Vertical gridline (skip idx=0 since Y-axis already drawn in white at xStart)
      (if (> idx 0)
        (if isPvi
          (mk-line "RSEC_PVI"  1 (list xStn yRow2Bot) (list xStn (+ yTop (* 0.5 tickStepM vMult))))
          (mk-line "RSEC_GRID" 8 (list xStn yRow2Bot) (list xStn (+ yTop (* 0.5 tickStepM vMult))))
        )
      )

      ;; Row 1: Road Level (White vertical text, right of station line)
      (mk-text "RSEC_TEXT" 7 "T3"
               (rs:fmt2dec zVal)
               (list (+ xStn 3600.0) (+ yRow1Bot 2200.0))
               3000.0 (/ pi 2.0) 0.85 0 0)

      ;; Row 2: Chainage/Station (Cyan vertical text, right of station line)
      (mk-text "RSEC_CH" 4 "T3"
               stnTag
               (list (+ xStn 3600.0) (+ yRow2Bot 2200.0))
               3000.0 (/ pi 2.0) 0.85 0 0)

      (setq idx (1+ idx))
    )

    ;; 5. Continuous Blue Proposed Road Profile Polyline (Color 5)
    (if (>= (length profilePts) 2)
      (mk-lwpoly "RSEC_PROF" 5 profilePts nil)
    )

    ;; 6. Yellow Circles at PVI Nodes + Red "Gradient 1:XXX, XXm" Labels Under Each Grade Span
    (setq pIdx 0)
    (while (< pIdx (length pviList))
      (setq pA (nth pIdx pviList)
            xA (nth 2 pA)
            yA (nth 3 pA))
      (mk-circle "RSEC_NODE" 2 (list xA yA) 2200.0)

      (if (< pIdx (1- (length pviList)))
        (progn
          (setq pB      (nth (1+ pIdx) pviList)
                xB      (nth 2 pB)
                yB      (nth 3 pB)
                segLenM (- (nth 0 pB) (nth 0 pA))
                dZ      (- (nth 1 pB) (nth 1 pA))
                xMid    (/ (+ xA xB) 2.0)
                yMid    (/ (+ yA yB) 2.0)
                lenStr  (if (equal segLenM (fix (+ segLenM 0.5)) 0.01)
                          (strcat (itoa (fix (+ segLenM 0.5))) "m")
                          (strcat (rs:fmt2dec segLenM) "m"))
                gradStr (if (> (abs dZ) 1.0e-4)
                          (strcat "Gradient 1:" (rtos (abs (/ segLenM dZ)) 2 0) ", " lenStr)
                          (strcat "Gradient FLAT, " lenStr)))
          (mk-text "RSEC_GRAD" 1 "T3"
                   gradStr
                   (list xMid (- yMid 4800.0))
                   2700.0 0.0 0.85 1 2)
        )
      )
      (setq pIdx (1+ pIdx))
    )

    ;; 7. Bottom Section Title & Scale Block (Matches Screenshot)
    (mk-text "RSEC_FRAME" 7 "T3"
             (if (and titleStr (/= (rs:trim titleStr) "")) (rs:trim titleStr) "LONG. SECTION 1")
             (list x0 (- yRow2Bot 12500.0))
             5500.0 0.0 0.85 0 0)

    (mk-text "RSEC_FRAME" 7 "T3"
             (strcat "SCALE   HOR = 1:" (itoa (fix hSc)))
             (list x0 (- yRow2Bot 17800.0))
             3000.0 0.0 0.85 0 0)

    (mk-text "RSEC_FRAME" 7 "T3"
             (strcat "        VER = 1:" (itoa (fix vSc)))
             (list x0 (- yRow2Bot 22200.0))
             3000.0 0.0 0.85 0 0)
  )

  ;; =========================================================================
  ;; 7. MAIN WORKFLOW (POPUP DIALOG -> PICK POLYLINE -> PICK LEVEL LAYER -> PLACE)
  ;; =========================================================================
  (princ "\n==================================================================")
  (princ "\n  ROADSEC v2.0 : Road Longitudinal Section Generator")
  (princ "\n==================================================================")

  ;; Step 1: Open Popup Settings Dialog (same pattern as SEWSECTION)
  (if (boundp 'load_dialog)
    (setq dlgOK (rs:runDialog))
    (setq dlgOK (rs:askCLI))
  )

  (if (/= dlgOK 1)
    (princ "\n>> ROADSEC cancelled.")
    (progn
      ;; Resolve numeric settings from dialog selections
      (setq hScale          (nth (atoi *rsec:hScaleIdx*) '(200.0 500.0 1000.0 1500.0 2000.0))
            vScale          (if (distof *rsec:vScaleMode*) (distof *rsec:vScaleMode*) 500.0)
            unitsPerM       (if (= *rsec:unitsMode* "M") 1.0 1000.0)
            yTickStepM      (if (and (distof *rsec:tickStep*) (> (distof *rsec:tickStep*) 0.0))
                              (distof *rsec:tickStep*) 5.0)
            stepIntervalM   (if (and (distof *rsec:stepInt*) (>= (distof *rsec:stepInt*) 0.0))
                              (distof *rsec:stepInt*) 50.0)
            searchCorridorM (if (and (distof *rsec:corridor*) (> (distof *rsec:corridor*) 0.0))
                              (distof *rsec:corridor*) 25.0)
            autoDatum       *rsec:autoDatum*
            manualDatum     (if (distof *rsec:manualDatum*) (distof *rsec:manualDatum*) 0.0)
            secTitle        *rsec:secTitle*
            roadName        *rsec:roadName*
            includeTextStns "Yes")

      ;; Step 2: Select Road Alignment Polyline / Line
      (setq polySel (entsel "\n[1/3] Select Road Alignment Polyline or Line: "))
      (if (not (listp polySel))
        (princ "\n>> No polyline selected. ROADSEC cancelled.")
        (progn
          (setq polyEnt   (car polySel)
                pickPtWcs (trans (cadr polySel) 1 0)
                polyPts   (get-poly-pts-wcs polyEnt (list (car pickPtWcs) (cadr pickPtWcs) 0.0)))

          (if (< (length polyPts) 2)
            (princ "\n>> Selected object is not a valid LINE or POLYLINE.")
            (progn
              (setq totalLenM (/ (cadr (project-pt-to-poly (last polyPts) polyPts)) unitsPerM))
              (princ (strcat "\n>> Alignment Polyline Length: " (rs:fmt2dec totalLenM) "m."))

              ;; Step 3: Pick 1 Sample Proposed Level Text (or Window / All)
              (initget "Window All")
              (setq refSel (entsel "\n[2/3] Click 1 sample Proposed Level text to lock layer, or [Window/All] <All>: "))
              (cond
                ((= refSel "Window")
                 (princ "\n>> Select Proposed Level texts along the road alignment: ")
                 (setq ssTexts (ssget '((0 . "TEXT,MTEXT,MULTILEADER")))))
                ((listp refSel)
                 (setq refEnt  (car refSel)
                       refLay  (cdr (assoc 8 (entget refEnt)))
                       ssTexts (ssget "_X" (list '(0 . "TEXT,MTEXT,MULTILEADER")
                                                 (cons 8 (rs:esc refLay))
                                                 (cons 410 (getvar "CTAB"))))))
                (T
                 (setq ssTexts (ssget "_X" (list '(0 . "TEXT,MTEXT,MULTILEADER")
                                                 (cons 410 (getvar "CTAB"))))))
              )

              (if (not ssTexts)
                (princ "\n>> No text objects found.")
                (progn
                  (setq corridorUnits (* searchCorridorM unitsPerM)
                        rawNodes      nil
                        i             0)
                  (while (< i (sslength ssTexts))
                    (setq e      (ssname ssTexts i)
                          parsed (parse-level-str (get-text-raw e)))
                    (if parsed
                      (progn
                        (setq ptCen   (get-text-center-wcs e)
                              projRes (project-pt-to-poly ptCen polyPts))
                        (if (<= (car projRes) corridorUnits)
                          (setq offDistM (/ (car projRes) unitsPerM)
                                chM      (/ (cadr projRes) unitsPerM)
                                zVal     (car parsed)
                                lblTxt   (cadr parsed)
                                rawNodes (cons (list chM zVal lblTxt offDistM) rawNodes))
                        )
                      )
                    )
                    (setq i (1+ i))
                  )

                  (if (< (length rawNodes) 2)
                    (princ (strcat "\n>> Found fewer than 2 Proposed Level texts within "
                                   (rtos searchCorridorM 2 0) "m of the polyline. Check Corridor or Units in popup!"))
                    (progn
                      (setq sortedNodes (sort-nodes-by-ch rawNodes)
                            stnList     (build-station-list totalLenM sortedNodes stepIntervalM includeTextStns)
                            datumVal    (compute-datum stnList autoDatum manualDatum))

                      (princ (strcat "\n>> Detected " (itoa (length sortedNodes))
                                     " Proposed Level text(s) -> Built "
                                     (itoa (length stnList)) " profile station(s)."))

                      ;; Ensure clean template layers & text style
                      (ensure-layer "RSEC_FRAME" 7 "Continuous")
                      (ensure-layer "RSEC_AXIS"  1 "Continuous")
                      (ensure-layer "RSEC_GRID"  8 "Continuous")
                      (ensure-layer "RSEC_PVI"   1 "Continuous")
                      (ensure-layer "RSEC_PROF"  5 "Continuous")
                      (ensure-layer "RSEC_NODE"  2 "Continuous")
                      (ensure-layer "RSEC_GRAD"  1 "Continuous")
                      (ensure-layer "RSEC_TEXT"  7 "Continuous")
                      (ensure-layer "RSEC_CH"    4 "Continuous")
                      (ensure-textstyle "T3" 0.85)

                      ;; Step 4: Pick Insertion Point
                      (setvar "OSMODE" oldOs)
                      (setq ptIns (getpoint "\n[3/3] Click Insertion Point for Road Longitudinal Section: "))
                      (if ptIns
                        (progn
                          (command "_.UNDO" "_Begin")
                          (setq undoStarted T)
                          (setvar "OSMODE" 0)
                          (draw-road-section (trans ptIns 1 0) stnList hScale vScale datumVal yTickStepM secTitle roadName)
                          (command "_.UNDO" "_End")
                          (setq undoStarted nil)
                          (princ (strcat "\n>> ROADSEC Complete! (" (rs:fmt2dec totalLenM)
                                         "m, Datum R.L " (rs:fmt3dec datumVal) "m, HOR 1:"
                                         (itoa (fix hScale)) " / VER 1:" (itoa (fix vScale)) ")."))
                        )
                        (princ "\n>> Insertion cancelled.")
                      )
                    )
                  )
                )
              )
            )
          )
        )
      )
    )
  )

  (if oldDimzin (setvar "DIMZIN" oldDimzin))
  (if oldOs     (setvar "OSMODE" oldOs))
  (if oldCmd    (setvar "CMDECHO" oldCmd))
  (princ)
)

;; Quick Command Aliases
(defun c:rsec ()     (c:roadsec))
(defun c:roadlong () (c:roadsec))
(defun c:plinesec () (c:roadsec))
(princ "\nROADSEC v2.0 loaded. Type ROADSEC, RSEC, ROADLONG, or PLINESEC to run.")
(princ)
