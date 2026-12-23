;;; ==========================================================================
;;; SYSTEM      : Civil & Infrastructure CAD Automation Suite (ATJ 2A/2B v3.0)
;;; MODULE      : LISPS/atjsign.lsp
;;; COMMANDS    : ATJSIGN - Interactive DCL JKR ATJ 2A/2B TrueType Sign Builder
;;;               ATJCALC - Exact ATJ 2A Mosaic & ATJ 2B Appendix C Auditor
;;; REQUIRED TTF: LLMNARRO_0.ttf (LLMNARRO) & LLMNORMAL_C.ttf (LLMNORMA)
;;; DESCRIPTION : Generates complete rounded JKR traffic signboards using
;;;               required LLMNARRO_0.ttf & LLMNORMAL_C.ttf TrueType fonts,
;;;               automatic JKR mosaic spacing, exact speed-based heights,
;;;               16 ATJ 2A/2B presets, automatic casing & AWAS red-rule QA,
;;;               directional arrows, and BQ area/dimension callouts.
;;; COMPATIBILITY: AutoCAD 2018-2026, AutoCAD LT 2024+, GstarCAD, ZWCAD, BricsCAD
;;; ==========================================================================

(vl-load-com)

(if (not (boundp 'atj:build-signboard))
  (if (findfile "atj-core.lsp") (load "atj-core.lsp"))
)

;; Remember last dialog settings across invocations
;; Note: "FONT" = "AUTO" routes each word per ATJ 2A pp.97-100 (CAPS=Narrow, Title/km/123=Normal)
;; and "CASE" = nil preserves exact user-typed casing (so "TAMPIN" is never mutated into "Tampin"!)
(if (null *atjsign:last*)
  (setq *atjsign:last*
    (list
      (cons "PRESET" "GUIDE_BLUE")
      (cons "FONT"   "AUTO")
      (cons "SPEED"  "80")
      (cons "CWAY"   "SINGLE")
      (cons "HEIGHT" 200.0)
      (cons "ARROW"  "NONE")
      (cons "CASE"   nil)
      (cons "SPEC"   T)
      (cons "REF"    "")
      (cons "LINES"  '("Kuala Lumpur" "Seremban" "" "" ""))
    )
  )
)

;; ============================================================================
;; SHARED REUSABLE DCL DIALOG (Used by both ATJSIGN and ATJFILL)
;; ============================================================================
(defun atj:show-sign-dialog (dlgTitle initAlist
                             / tmpDir dclPath f dclId res
                               presetIds presetLabels fontCodes fontLabels
                               speedCodes speedLabels cwayCodes cwayLabels arrowCodes arrowLabels
                               pIdx fIdx sIdx cIdx aIdx curH curCase curSpec curRef curLines
                               l1 l2 l3 l4 l5 onPresetChangeFn updateHeightFn checkAwasFn _idx)

  (setq presetIds    (mapcar 'car *atj:presets*)
        presetLabels (mapcar 'cadr *atj:presets*)
        fontCodes    '("AUTO" "NORMAL" "NARROW")
        fontLabels   '("Auto per Word (ATJ PDF: CAPS=Narrow, Title/km/123=Normal)"
                       "Normal All Words (LLMNORMAL_C.ttf - Guide / Info)"
                       "Narrow All Words (LLMNARRO_0.ttf - Ccrige Narrow)")
        speedCodes   '("60" "80" "90" "110")
        speedLabels  '("<= 60 km/h" "60 - 80 km/h" "80 - 90 km/h" "> 90 km/h (Expressway)")
        cwayCodes    '("SINGLE" "MULTI")
        cwayLabels   '("Single Carriageway (1 lane/dir)" "Multi-Lane / Overhead Gantry")
        arrowCodes   '("NONE" "LEFT" "RIGHT" "UP")
        arrowLabels  '("None" "Left Arrow (<-)" "Right Arrow (->)" "Ahead / Up Arrow (^)")
  )

  ;; Helper to locate index in list
  (defun _idx (val lst / pos)
    (setq pos (vl-position (strcase (if val val "")) (mapcar 'strcase lst)))
    (if pos pos 0)
  )

  (setq pIdx     (_idx (cdr (assoc "PRESET" initAlist)) presetIds)
        fIdx     (_idx (if (cdr (assoc "FONT" initAlist))
                         (cdr (assoc "FONT" initAlist))
                         (nth 2 (atj:get-preset (nth pIdx presetIds))))
                       fontCodes)
        sIdx     (_idx (cdr (assoc "SPEED"  initAlist)) speedCodes)
        cIdx     (_idx (cdr (assoc "CWAY"   initAlist)) cwayCodes)
        aIdx     (_idx (cdr (assoc "ARROW"  initAlist)) arrowCodes)
        curH     (cdr (assoc "HEIGHT" initAlist))
        curCase  (cdr (assoc "CASE"   initAlist))
        curSpec  (cdr (assoc "SPEC"   initAlist))
        curRef   (if (cdr (assoc "REF" initAlist)) (cdr (assoc "REF" initAlist)) "")
        curLines (cdr (assoc "LINES"  initAlist))
        l1       (if (nth 0 curLines) (nth 0 curLines) "")
        l2       (if (nth 1 curLines) (nth 1 curLines) "")
        l3       (if (nth 2 curLines) (nth 2 curLines) "")
        l4       (if (nth 3 curLines) (nth 3 curLines) "")
        l5       (if (nth 4 curLines) (nth 4 curLines) ""))

  (if (or (null curH) (<= curH 0.0))
    (setq curH (atj:get-speed-height (nth sIdx speedCodes) (nth cIdx cwayCodes) (nth pIdx presetIds)))
  )

  ;; Write temporary DCL file
  (setq tmpDir (cond ((getenv "TEMP")) ((getenv "TMP")) ((getvar "TEMPPREFIX")) (".")))
  (setq dclPath (if (boundp 'vl-filename-mktemp)
                  (vl-filename-mktemp "jrk_atjsign_" tmpDir ".dcl")
                  (strcat tmpDir "\\jrk_atjsign.dcl")))

  (if (not (setq f (open dclPath "w")))
    (progn (princ "\n[ATJSIGN] Error: Cannot create temp DCL dialog file.") nil)
    (progn
      (write-line (strcat "atjsign_dlg : dialog { label = \"" dlgTitle "\";") f)
      (write-line "  : boxed_column { label = \"1. JKR ATJ 2A/2B Sign Standard, Table & Speed\";" f)
      (write-line "    : popup_list { key = \"preset\"; label = \"Sign Preset:\"; edit_width = 50; }" f)
      (write-line "    : popup_list { key = \"fontmode\"; label = \"Letter Table:\"; edit_width = 50; }" f)
      (write-line "    : row {" f)
      (write-line "      : popup_list { key = \"speed\"; label = \"Speed Limit:\"; edit_width = 22; }" f)
      (write-line "      : popup_list { key = \"cway\"; label = \"Carriageway:\"; edit_width = 26; }" f)
      (write-line "    }" f)
      (write-line "    : row {" f)
      (write-line "      : edit_box { key = \"height\"; label = \"Letter Height H (mm):\"; edit_width = 8; }" f)
      (write-line "      : popup_list { key = \"arrow\"; label = \"Arrow:\"; edit_width = 18; }" f)
      (write-line "      : edit_box { key = \"ref\"; label = \"Sign Ref:\"; edit_width = 10; }" f)
      (write-line "    }" f)
      (write-line "  }" f)
      (write-line "  : boxed_column { label = \"2. Sign Legend Lines (LLM TrueType Fonts + Auto ATJ Spacing, Max 5 Lines)\";" f)
      (write-line "    : edit_box { key = \"l1\"; label = \"Line 1:\"; edit_width = 50; }" f)
      (write-line "    : edit_box { key = \"l2\"; label = \"Line 2:\"; edit_width = 50; }" f)
      (write-line "    : edit_box { key = \"l3\"; label = \"Line 3:\"; edit_width = 50; }" f)
      (write-line "    : edit_box { key = \"l4\"; label = \"Line 4:\"; edit_width = 50; }" f)
      (write-line "    : edit_box { key = \"l5\"; label = \"Line 5:\"; edit_width = 50; }" f)
      (write-line "    : text { key = \"qa_note\"; label = \"\"; }" f)
      (write-line "  }" f)
      (write-line "  : boxed_column { label = \"3. Drafting & QA/QC Options\";" f)
      (write-line "    : toggle { key = \"autocase\"; label = \"Force preset casing (leave unchecked to preserve exact typed CAPS / Title Case)\"; }" f)
      (write-line "    : toggle { key = \"addspec\";  label = \"Stamp panel dimensions (mm), BQ area (m2) & JKR spec below board\"; }" f)
      (write-line "  }" f)
      (write-line "  ok_cancel;" f)
      (write-line "}" f)
      (close f)

      (setq dclId (load_dialog dclPath))
      (if (and dclId (>= dclId 0) (new_dialog "atjsign_dlg" dclId))
        (progn
          ;; Populate dropdown lists
          (start_list "preset")   (mapcar 'add_list presetLabels) (end_list)
          (start_list "fontmode") (mapcar 'add_list fontLabels)   (end_list)
          (start_list "speed")    (mapcar 'add_list speedLabels)  (end_list)
          (start_list "cway")     (mapcar 'add_list cwayLabels)   (end_list)
          (start_list "arrow")    (mapcar 'add_list arrowLabels)  (end_list)

          (set_tile "preset"   (itoa pIdx))
          (set_tile "fontmode" (itoa fIdx))
          (set_tile "speed"    (itoa sIdx))
          (set_tile "cway"     (itoa cIdx))
          (set_tile "arrow"    (itoa aIdx))
          (set_tile "height"   (rtos curH 2 0))
          (set_tile "ref"      curRef)
          (set_tile "l1"       l1)
          (set_tile "l2"       l2)
          (set_tile "l3"       l3)
          (set_tile "l4"       l4)
          (set_tile "l5"       l5)
          (set_tile "autocase" (if curCase "1" "0"))
          (set_tile "addspec"  (if curSpec "1" "0"))

          ;; Dynamic tile callbacks
          (defun onPresetChangeFn ( / pr defF )
            (setq pr   (atj:get-preset (nth (atoi (get_tile "preset")) presetIds))
                  defF (_idx (nth 2 pr) fontCodes))
            (set_tile "fontmode" (itoa defF))
            (updateHeightFn)
          )

          (defun updateHeightFn ( / sp cw pr hNew )
            (setq pr   (nth (atoi (get_tile "preset")) presetIds)
                  sp   (nth (atoi (get_tile "speed"))  speedCodes)
                  cw   (nth (atoi (get_tile "cway"))   cwayCodes)
                  hNew (atj:get-speed-height sp cw pr))
            (set_tile "height" (rtos hNew 2 0))
            (checkAwasFn)
          )

          (defun checkAwasFn ( / pr bg fm allTxt )
            (setq pr     (atj:get-preset (nth (atoi (get_tile "preset")) presetIds))
                  bg     (nth 3 pr)
                  fm     (nth (atoi (get_tile "fontmode")) fontCodes)
                  allTxt (strcase (strcat (get_tile "l1") " " (get_tile "l2") " "
                                          (get_tile "l3") " " (get_tile "l4") " " (get_tile "l5"))))
            (cond
              ((and (vl-string-search "AWAS" allTxt) (/= bg "RED"))
               (set_tile "qa_note" "QA WARNING: ATJ 2A requires 'AWAS' signs to use White on RED (WD 46 / Info 9)!"))
              ((and (member (car pr) '("GUIDE_BLUE" "LLM_GREEN"))
                    (/= (atj:clean-str (get_tile "l4")) "")
                    (/= (atj:clean-str (get_tile "l5")) ""))
               (set_tile "qa_note" "QA NOTE: ATJ 2B 1C.8.3 limits Guide signs to max 3 names/direction, 5 total."))
              (t
               (set_tile "qa_note"
                 (strcat "Table: "
                         (cond
                           ((= fm "NORMAL") "NORMAL (LLMNORMAL_C.ttf)")
                           ((= fm "NARROW") "NARROW (LLMNARRO_0.ttf)")
                           (t               "AUTO per Word (CAPS=Narrow, Title/km/123=Normal)"))
                         " | " (nth 9 pr))))
            )
          )

          (checkAwasFn)

          (action_tile "preset"   "(onPresetChangeFn)")
          (action_tile "fontmode" "(checkAwasFn)")
          (action_tile "speed"    "(updateHeightFn)")
          (action_tile "cway"     "(updateHeightFn)")
          (action_tile "l1"       "(checkAwasFn)")
          (action_tile "l2"       "(checkAwasFn)")
          (action_tile "l3"       "(checkAwasFn)")
          (action_tile "l4"       "(checkAwasFn)")
          (action_tile "l5"       "(checkAwasFn)")

          (action_tile "accept"
            (strcat
              "(setq pIdx (atoi (get_tile \"preset\"))"
              "      fIdx (atoi (get_tile \"fontmode\"))"
              "      sIdx (atoi (get_tile \"speed\"))"
              "      cIdx (atoi (get_tile \"cway\"))"
              "      aIdx (atoi (get_tile \"arrow\"))"
              "      curH (atof (get_tile \"height\"))"
              "      curRef (get_tile \"ref\")"
              "      l1 (get_tile \"l1\")"
              "      l2 (get_tile \"l2\")"
              "      l3 (get_tile \"l3\")"
              "      l4 (get_tile \"l4\")"
              "      l5 (get_tile \"l5\")"
              "      curCase (= (get_tile \"autocase\") \"1\")"
              "      curSpec (= (get_tile \"addspec\")  \"1\"))"
              "(if (<= curH 0.0) (set_tile \"qa_note\" \"ERROR: Letter height H must be > 0 mm!\") (done_dialog 1))"
            )
          )
          (action_tile "cancel" "(done_dialog 0)")

          (if (= (start_dialog) 1)
            (setq res
              (list
                (cons "PRESET" (nth pIdx presetIds))
                (cons "FONT"   (nth fIdx fontCodes))
                (cons "SPEED"  (nth sIdx speedCodes))
                (cons "CWAY"   (nth cIdx cwayCodes))
                (cons "HEIGHT" curH)
                (cons "ARROW"  (nth aIdx arrowCodes))
                (cons "CASE"   curCase)
                (cons "SPEC"   curSpec)
                (cons "REF"    (atj:clean-str curRef))
                (cons "LINES"  (list l1 l2 l3 l4 l5))
              )
            )
          )
          (unload_dialog dclId)
        )
      )
      (if (boundp 'vl-file-delete)
        (vl-catch-all-apply 'vl-file-delete (list dclPath))
      )
      res
    )
  )
)

;; ============================================================================
;; COMMAND 1: ATJSIGN - Interactive JKR ATJ 2A/2B Vector Signboard Generator
;; ============================================================================
(defun c:atjsign ( / *error* oldCmd oldOs dlgRes pt out )
  (setq oldCmd (getvar "CMDECHO")
        oldOs  (getvar "OSMODE"))

  (defun *error* (msg)
    (if oldOs  (setvar "OSMODE" oldOs))
    (if oldCmd (setvar "CMDECHO" oldCmd))
    (if (boundp 'command-s)
      (vl-catch-all-apply '(lambda () (command-s "_.UNDO" "_End")))
      (vl-catch-all-apply '(lambda () (command "_.UNDO" "_End")))
    )
    (if (and msg (not (member (strcase msg) '("CONSOLE BREAK" "FUNCTION CANCELLED" "QUIT / EXIT ABORT"))))
      (princ (strcat "\n[ATJSIGN] Error: " msg)))
    (princ)
  )

  (if (not (boundp 'atj:require-llm-fonts))
    (progn (princ "\n[ATJSIGN] Error: atj-core.lsp not loaded. Run LOADALL first.") (exit))
  )
  (if (not (atj:require-llm-fonts "ATJSIGN"))
    (exit)
  )

  (setq dlgRes (atj:show-sign-dialog "ATJSIGN - JKR ATJ 2A/2B Automatic TrueType Signboard Generator" *atjsign:last*))
  (if dlgRes
    (progn
      (setq *atjsign:last* dlgRes)
      (setq pt (getpoint "\nPick bottom-left insertion point for Signboard: "))
      (if pt
        (progn
          (setvar "CMDECHO" 0)
          (vl-catch-all-apply '(lambda () (command "_.UNDO" "_Begin")))

          (setq out
            (atj:build-signboard
              pt
              (cdr (assoc "PRESET" dlgRes))
              (cdr (assoc "LINES"  dlgRes))
              (cdr (assoc "HEIGHT" dlgRes))
              (cdr (assoc "SPEED"  dlgRes))
              (cdr (assoc "CWAY"   dlgRes))
              (cdr (assoc "CASE"   dlgRes))
              (cdr (assoc "ARROW"  dlgRes))
              (cdr (assoc "SPEC"   dlgRes))
              (cdr (assoc "REF"    dlgRes))
              (cdr (assoc "FONT"   dlgRes))
            )
          )

          (vl-catch-all-apply '(lambda () (command "_.UNDO" "_End")))
          (setvar "OSMODE" oldOs)
          (setvar "CMDECHO" oldCmd)

          (princ "\n================================================================")
          (princ (strcat "\n  [ATJSIGN] Signboard Generated Successfully"))
          (princ (strcat "\n  Preset   : " (cadr (atj:get-preset (cdr (assoc "PRESET" dlgRes))))))
          (princ (strcat "\n  Board    : " (itoa (fix (+ (cdr (assoc "WIDTH" out)) 0.5)))
                         " mm (W) x " (itoa (fix (+ (cdr (assoc "HEIGHT" out)) 0.5))) " mm (H)"))
          (princ (strcat "\n  BQ Area  : " (rtos (cdr (assoc "AREA" out)) 2 3) " m2"))
          (princ "\n  Tip      : Run ATJFILL and click this sign anytime to edit & auto-resize!")
          (princ "\n================================================================")
        )
      )
    )
    (princ "\n[ATJSIGN] Cancelled.")
  )
  (princ)
)

;; ============================================================================
;; COMMAND 2: ATJCALC - Official JKR ATJ 2A Pages 97-100 Mosaic & App C Auditor
;;   - Sign Mode : Click any ATJSIGN board -> prints full JKR step-by-step
;;                 formula breakdown for each line + Appendix C check
;;   - Word Mode : Enter any word/number (e.g. TAMPIN, Sepang, km, 23) ->
;;                 prints exact JKR ATJ 2A pp. 97-100 calculation AND optionally
;;                 drafts the complete Dimensioned Blue-Mosaic Calculation Sheet!
;; ============================================================================
(defun c:atjcalc ( / *error* oldCmd oldOs oldDyn mode sel ent xd outerEnt oxd presetId fontMode
                     speedBand cway H lines l calc cLine panW panH areaM2
                     spNum hAppC hRec txt fIn hIn drawAns ptSheet )
  (setq oldCmd (getvar "CMDECHO")
        oldOs  (getvar "OSMODE")
        oldDyn (getvar "DYNMODE"))

  (defun *error* (msg)
    (if oldDyn (vl-catch-all-apply 'setvar (list "DYNMODE" oldDyn)))
    (if oldOs  (setvar "OSMODE" oldOs))
    (if oldCmd (setvar "CMDECHO" oldCmd))
    (if (boundp 'command-s)
      (vl-catch-all-apply '(lambda () (command-s "_.UNDO" "_End")))
      (vl-catch-all-apply '(lambda () (command "_.UNDO" "_End")))
    )
    (if (and msg (not (member (strcase msg) '("CONSOLE BREAK" "FUNCTION CANCELLED" "QUIT / EXIT ABORT"))))
      (princ (strcat "\n[ATJCALC] Error: " msg)))
    (princ)
  )

  (if (not (boundp 'atj:require-llm-fonts))
    (progn (princ "\n[ATJCALC] Error: atj-core.lsp not loaded. Run LOADALL first.") (exit))
  )
  (if (not (atj:require-llm-fonts "ATJCALC"))
    (exit)
  )

  (initget "Sign Word")
  (setq mode (getkword "\nCalculation mode [Sign (audit ATJSIGN board) / Word (JKR pp.97-100 sample & detail sheet)] <Word>: "))
  (if (null mode) (setq mode "Word"))

  (if (= (strcase mode) "SIGN")
    (progn
      (setq sel (entsel "\nSelect any part of an ATJSIGN / ATJFILL signboard: "))
      (if (and sel (setq ent (car sel)) (setq xd (atj:read-xdata ent)))
        (progn
          (setq outerEnt (if (= (cadr xd) "OUTER") ent (atj:find-sign-outer (car xd))))
          (if (and outerEnt (setq oxd (atj:read-xdata outerEnt)))
            (progn
              (setq presetId  (nth 2 oxd)
                    fontMode  (nth 3 oxd)
                    speedBand (nth 4 oxd)
                    cway      (nth 5 oxd)
                    H         (atof (nth 6 oxd))
                    lines     (vl-remove "" (atj:split-str (nth 11 oxd) "|"))
                    spNum     (cond ((= speedBand "60") 60.0) ((= speedBand "80") 80.0)
                                    ((= speedBand "90") 90.0) (t 110.0))
                    hAppC     (atj:calc-appendix-c spNum 1.5 6.6 15.0)
                    hRec      (atj:get-speed-height speedBand cway presetId))
              (princ "\n================================================================")
              (princ "\n  ATJCALC - JKR ATJ 2A/2B SIGNBOARD & MOSAIC CALCULATION AUDIT  ")
              (princ "\n================================================================")
              (princ (strcat "\n  Preset         : " (cadr (atj:get-preset presetId))))
              (princ (strcat "\n  Speed / Cway   : " speedBand " km/h (" cway ")"))
              (princ (strcat "\n  Appendix C Min : " (rtos hAppC 2 1) " mm | JKR Table Min: "
                             (rtos hRec 2 0) " mm -> "
                             (if (>= H hRec) "PASS" "WARNING: BELOW JKR MINIMUM!")))
              (foreach l lines
                (princ "\n----------------------------------------------------------------")
                (princ (strcat "\n  LINE: \"" l "\""))
                (setq calc (atj:format-jkr-calc l H fontMode))
                (foreach cLine (cdr (assoc "LINES" calc))
                  (princ (strcat "\n    " cLine))
                )
              )
              (if (setq panW (atj:poly-bbox outerEnt))
                (progn
                  (setq panH   (- (cadadr panW) (cadar panW))
                        panW   (- (caadr panW) (caar panW))
                        areaM2 (/ (* panW panH) 1000000.0))
                  (princ "\n----------------------------------------------------------------")
                  (princ (strcat "\n  Overall Panel  : " (rtos panW 2 0) " mm x "
                                 (rtos panH 2 0) " mm (" (rtos areaM2 2 3) " m2)"))
                )
              )
              (princ "\n================================================================")
            )
            (princ "\n[ATJCALC] Could not locate sign metadata.")
          )
        )
        (princ "\n[ATJCALC] Selected entity is not an ATJSIGN board. Use Word mode for standalone calculation.")
      )
    )
    ;; Word / Sample Calculation Mode (Reproduces JKR ATJ 2A Pages 97-100 automatically!)
    (progn
      (initget "Auto Narrow Normal")
      (setq fIn (getkword "\nLetter table [Auto (CAPS=Narrow, Title/km/123=Normal) / Narrow / Normal] <Auto>: "))
      (setq fontMode (if fIn (strcase fIn) "AUTO"))
      (setq hIn (getreal "\nHeight of letter H in mm <250>: "))
      (setq H (if (and hIn (> hIn 0.0)) (float hIn) 250.0))

      (if oldDyn (vl-catch-all-apply 'setvar (list "DYNMODE" 0)))
      (setq txt (getstring T "\nEnter word or number (e.g. TAMPIN, Sepang, km, 23): "))
      (if oldDyn (vl-catch-all-apply 'setvar (list "DYNMODE" oldDyn)))

      (setq txt (atj:clean-str txt))
      (if (/= txt "")
        (progn
          (setq calc (atj:format-jkr-calc txt H fontMode))
          (princ "\n================================================================")
          (princ "\n  JKR ATJ 2A APPENDIX 2 - WORD FORMATION & MOSAIC CALCULATION   ")
          (princ "\n================================================================")
          (foreach cLine (cdr (assoc "LINES" calc))
            (princ (strcat "\n  " cLine))
          )
          (princ "\n================================================================")

          (initget "Yes No")
          (setq drawAns (getkword "\nPlace JKR Dimensioned Mosaic Tile & Calculation Detail in CAD? [Yes/No] <Yes>: "))
          (if (or (null drawAns) (= (strcase drawAns) "YES"))
            (progn
              (setq ptSheet (getpoint "\nPick insertion point for JKR Mosaic Calculation Sheet: "))
              (if ptSheet
                (progn
                  (setvar "CMDECHO" 0)
                  (vl-catch-all-apply '(lambda () (command "_.UNDO" "_Begin")))
                  (setvar "OSMODE" 0)
                  (atj:draw-jkr-calc-sheet ptSheet txt H fontMode)
                  (vl-catch-all-apply '(lambda () (command "_.UNDO" "_End")))
                  (setvar "OSMODE" oldOs)
                  (setvar "CMDECHO" oldCmd)
                  (princ "\n[ATJCALC] Drafted complete JKR Dimensioned Mosaic Tile & Calculation Detail Sheet.")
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

(princ)
