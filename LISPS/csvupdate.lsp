;;; ==========================================================================
;;; SYSTEM      : Civil & Infrastructure CAD Automation Suite
;;; MODULE      : csvupdate.lsp
;;; COMMAND     : CSVUPDATE
;;; DESCRIPTION : Hardened Plan-View CSV Data Injector & QA/QC Auditor (v3.6)
;;;               - Built-in Discipline Filters (Zero False Red Boxes / Collisions):
;;;                   * DRAINAGE filter skips: SIL / S.I.L / IL, RL / FFL / RFL /
;;;                     GL / PL / OGL / EGL, bare spot elevations, pure gradients
;;;                     (1:200), un-ID'd pipe specs, areas (m2/ha/ac), & road text
;;;                   * SEWERAGE filter skips: Pipe details (225mmØ VCP, 300mm RCP,
;;;                     1:200 55m, %%c/Ø/VCP/RCP/HDPE/uPVC), Backdrop callouts
;;;                     (B.DIL, B/D IL, BACKDROP), SIL/RL/FFL spot levels, & notes
;;;               - Universal ID Parser (Space, ";", ":", ",", "\P", & "(260 PE)")
;;;               - Two-Tier ID Matching (Exact first, then leading-zero normalized
;;;                 fallback so "A01" <-> "A1" & "EXTG MH-08" <-> "EXTG MH 8")
;;;               - Preserves Box/U-Drain sizes ("600x600"), extra MH lines
;;;                 (e.g. B/D IL), inline MTEXT formatting & "=" vs ":" style
;;;               - Formula-Error Guard (#DIV/0!, #REF!, blank/dash protection)
;;;               - Dedicated [CSVUPDATE-QA-ERR] layer with auto-clear per run
;;;               - Zero-Match Abort Guard (prevents Red-box flood on wrong file)
;;; COMPATIBILITY: Universal (AutoCAD, AutoCAD LT 2024+, GstarCAD, ZWCAD)
;;; ==========================================================================

(vl-load-com)

(defun c:csvupdate ( / *error* oldCmd oldDimZin undoStarted
                       qaLay errBoxSize errBoxWidth errBoxColor dupBoxColor zoomHeight
                       ;; --- utility helpers ---
                       esc-filter ensure-layer clear-qa-boxes strip-bom
                       fmt-2dec safe-num is-pure-number-p starts-with-3digits-p
                       split-csv is-csv-header-p
                       normalize-id-exact normalize-id-canon lookup-csv
                       strip-all-mtext split-mtext extract-extra-mh-lines
                       detect-mh-sep format-drain-size
                       has-level-tag-p should-skip-drainage-p should-skip-sewerage-p should-skip-ent-p
                       get-text put-text pick-target-text get-box-center draw-qa-box
                       join-str-list
                       ;; --- workflow variables ---
                       filename file line lineIdx cols id val1 val2 val3 category csvMode
                       keyEx keyCn dictExact dictCanon csvDupKeys totalCsvRows csvIdList
                       matchedCsvKeys unmatchedCsvIds csvEntry
                       refEnt refLayer layerFlags ss count i ent elist entType entLayer
                       oldTxt parsed stylePrefix displayId delimChar closeBraces tagSuffix
                       match matchKey cadIdCounts existingCnt preMatchCnt
                       sampleCadIds sampleCsvIds
                       isCadDup isCsvDup dupCount dupIdNames cadDupIdNames
                       updated missing skipped badDataCnt dataList
                       glNum ilNum dNum glStr ilStr dStr mhSep extraLines
                       szStr lenNum lenStr gradNum gradStr newTxt
                       pt hgt boxRad errorPt dupPt zoomTarget proceed )

  ;; =========================================================================
  ;; USER SETTINGS (QA/QC RED & BLUE BOX APPEARANCE)
  ;; =========================================================================
  (setq qaLay       "CSVUPDATE-QA-ERR" ;; Dedicated QA/QC error box layer (auto-cleared each run)
        errBoxSize  10000.0            ;; Half-width of QA/QC box (10000 = 20m x 20m box)
        errBoxWidth 400.0              ;; Polyline thickness of QA/QC boxes
        errBoxColor 1                  ;; 1 = Red (Missing ID from CSV)
        dupBoxColor 5                  ;; 5 = Blue (Duplicate ID in CAD or CSV)
        zoomHeight  35000.0)           ;; Camera zoom view height when jumping to an error
  ;; =========================================================================

  (setq oldCmd      (getvar "CMDECHO")
        oldDimZin   (getvar "DIMZIN")
        undoStarted nil)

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
    (if oldCmd    (setvar "CMDECHO" oldCmd))
    (if oldDimZin (setvar "DIMZIN" oldDimZin))
    (if file      (progn (close file) (setq file nil)))
    (if (and msg (not (wcmatch (strcase msg) "*CANCEL*,*QUIT*,*EXIT*")))
      (princ (strcat "\n[CSVUPDATE Error]: " msg))
    )
    (princ)
  )

  ;; -------------------------------------------------------------------------
  ;; 0. SELF-CONTAINED STRING, LAYER, NUMBER & CSV HELPERS
  ;; -------------------------------------------------------------------------
  (defun esc-filter (str / idx ch out)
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

  (defun ensure-layer (nm col)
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

  (defun clear-qa-boxes ( / ssOld k e cnt)
    (setq cnt   0
          ssOld (ssget "_X" (list '(0 . "LWPOLYLINE")
                                  (cons 8 (esc-filter qaLay))
                                  (cons 410 (getvar "CTAB")))))
    (if ssOld
      (progn
        (setq k 0)
        (while (< k (sslength ssOld))
          (setq e (ssname ssOld k))
          (if (and e (entget e))
            (progn (entdel e) (setq cnt (1+ cnt)))
          )
          (setq k (1+ k))
        )
      )
    )
    cnt
  )

  (defun strip-bom (s)
    (if (and s (>= (strlen s) 3)
             (= (ascii (substr s 1 1)) 239)
             (= (ascii (substr s 2 1)) 187)
             (= (ascii (substr s 3 1)) 191))
      (substr s 4)
      s
    )
  )

  (defun fmt-2dec (val / s dotPos fracLen)
    (setvar "DIMZIN" 0)
    (setq s (rtos val 2 2))
    (if (= (substr s 1 1) ".")  (setq s (strcat "0" s)))
    (if (= (substr s 1 2) "-.") (setq s (strcat "-0." (substr s 3))))
    (setq dotPos (vl-string-search "." s))
    (if (null dotPos)
      (strcat s ".00")
      (progn
        (setq fracLen (- (strlen s) dotPos 1))
        (while (< fracLen 2)
          (setq s       (strcat s "0")
                fracLen (1+ fracLen))
        )
        s
      )
    )
  )

  ;; Strict numeric parser: traps Excel errors (#DIV/0!, #REF!, #VALUE!, #N/A),
  ;; blank cells, and dashes ("-"), while cleanly parsing "6.40m" -> 6.40
  (defun safe-num (s / u i len ch out hasDot)
    (setq s (if (and s (= (type s) 'STR)) (vl-string-trim " \t\r\n\"" s) "")
          u (strcase s))
    (if (or (= s "") (= s "-") (wcmatch u "*#DIV*,*#REF*,*#VALUE*,*#N/A*,*#NAME*,*#NUM*,*ERR*"))
      nil
      (progn
        (setq i 1 len (strlen s) out "" hasDot nil)
        (while (<= i len)
          (setq ch (substr s i 1))
          (cond
            ((and (or (= ch "-") (= ch "+")) (= out ""))
             (setq out ch))
            ((and (= ch ".") (not hasDot))
             (setq out (strcat out ".") hasDot T))
            ((and (>= (ascii ch) 48) (<= (ascii ch) 57))
             (setq out (strcat out ch)))
            ((/= out "")
             (setq i (1+ len)))
          )
          (setq i (1+ i))
        )
        (if (or (= out "") (= out "-") (= out "+") (= out ".") (= out "-.") (= out "+."))
          nil
          (distof out)
        )
      )
    )
  )

  ;; True if string is strictly a signed/unsigned integer or decimal number
  (defun is-pure-number-p (s / len i ch a hasDot hasDig ok)
    (setq s      (vl-string-trim " \t" s)
          len    (strlen s)
          i      1
          hasDot nil
          hasDig nil
          ok     (> len 0))
    (if (and ok (member (substr s 1 1) '("+" "-")))
      (setq i 2)
    )
    (while (and ok (<= i len))
      (setq ch (substr s i 1) a (ascii ch))
      (cond
        ((and (>= a 48) (<= a 57)) (setq hasDig T))
        ((and (= ch ".") (not hasDot)) (setq hasDot T))
        (T (setq ok nil))
      )
      (setq i (1+ i))
    )
    (and ok hasDig)
  )

  (defun starts-with-3digits-p (s / trimmed len i cnt a)
    (setq trimmed (vl-string-trim " \t" s)
          len     (strlen trimmed)
          i       1
          cnt     0)
    (while (and (<= i len)
                (setq a (ascii (substr trimmed i 1)))
                (>= a 48) (<= a 57))
      (setq cnt (1+ cnt) i (1+ i))
    )
    (and (>= cnt 3) (<= cnt 4))
  )

  ;; Quote-aware CSV splitter (handles commas inside quoted fields & semicolon fallback)
  (defun split-csv (line / sep res cur inQ i len ch)
    (setq sep (if (and (null (vl-string-search "," line)) (vl-string-search ";" line)) ";" ",")
          res nil cur "" inQ nil i 1 len (strlen line))
    (while (<= i len)
      (setq ch (substr line i 1))
      (cond
        ((= ch "\"")
         (setq inQ (not inQ)))
        ((and (= ch sep) (not inQ))
         (setq res (cons (vl-string-trim " \t\r\n\"" cur) res)
               cur ""))
        (T
         (setq cur (strcat cur ch)))
      )
      (setq i (1+ i))
    )
    (setq res (cons (vl-string-trim " \t\r\n\"" cur) res))
    (reverse res)
  )

  ;; Detects header rows (e.g. "ID, Size, Length..." or "MANHOLE NO, GL, IL...")
  (defun is-csv-header-p (idStr val1Str / uId)
    (setq uId (strcase (vl-string-trim " \t" idStr)))
    (and (null (safe-num val1Str))
         (or (member uId '("ID" "PIPE ID" "DRAIN ID" "MH" "MH ID" "MH NO" "NODE" "NODE ID" "LABEL"))
             (wcmatch uId "*MANHOLE*,*PIPE*ID*,*DRAIN*ID*,*SECTION*")))
  )

  ;; -------------------------------------------------------------------------
  ;; 1. TWO-TIER ID NORMALIZER
  ;;    - Exact : "MH 08" -> "08", "A01i" -> "A01I", "EXTG MH-08" -> "EXTGMH08"
  ;;    - Canon : Strips leading zeros in EVERY numeric run ("A01I" -> "A1I",
  ;;              "EXTGMH08" -> "EXTGMH8", "08" -> "8") while keeping "A10I" intact
  ;; -------------------------------------------------------------------------
  (defun normalize-id-exact (s / k ch asciiVal out)
    (setq k 1 out "")
    (while (<= k (strlen s))
      (setq ch (substr s k 1) asciiVal (ascii ch))
      (if (or (and (>= asciiVal 48) (<= asciiVal 57))
              (and (>= asciiVal 65) (<= asciiVal 90))
              (and (>= asciiVal 97) (<= asciiVal 122)))
        (setq out (strcat out (strcase ch)))
      )
      (setq k (1+ k))
    )
    (if (and (>= (strlen out) 3)
             (= (substr out 1 2) "MH")
             (>= (ascii (substr out 3 1)) 48)
             (<= (ascii (substr out 3 1)) 57))
      (setq out (substr out 3))
    )
    out
  )

  (defun normalize-id-canon (s / raw len i ch a run out)
    (setq raw (normalize-id-exact s)
          len (strlen raw)
          i   1
          out "")
    (while (<= i len)
      (setq ch (substr raw i 1) a (ascii ch))
      (if (and (>= a 48) (<= a 57))
        (progn
          (setq run "")
          (while (and (<= i len)
                      (setq ch (substr raw i 1) a (ascii ch))
                      (>= a 48) (<= a 57))
            (setq run (strcat run ch) i (1+ i))
          )
          (while (and (> (strlen run) 1) (= (substr run 1 1) "0"))
            (setq run (substr run 2))
          )
          (setq out (strcat out run))
        )
        (setq out (strcat out ch) i (1+ i))
      )
    )
    out
  )

  ;; Two-tier lookup: exact match first, then canonical zero-stripped match
  (defun lookup-csv (dispId / kEx kCn m)
    (setq kEx (normalize-id-exact dispId)
          kCn (normalize-id-canon dispId)
          m   (if (/= kEx "") (assoc kEx dictExact) nil))
    (if m
      (list (car m) (cdr m))
      (if (and (/= kCn "") (setq m (assoc kCn dictCanon)))
        (list (car m) (cdr m))
        nil
      )
    )
  )

  ;; -------------------------------------------------------------------------
  ;; 2. FULL MTEXT CLEANER & DISCIPLINE-SPECIFIC SKIP FILTERS
  ;; -------------------------------------------------------------------------
  (defun strip-all-mtext (raw / len i ch sec semi out)
    (if (or (null raw) (/= (type raw) 'STR))
      ""
      (progn
        (setq len (strlen raw) i 1 out "")
        (while (<= i len)
          (setq ch  (substr raw i 1)
                sec (if (< i len) (substr raw (1+ i) 1) ""))
          (cond
            ((or (= ch "{") (= ch "}")) (setq i (1+ i)))
            ((and (= ch "\\") (or (= sec "P") (= sec "p") (= sec "~")))
             (setq out (strcat out " ") i (+ i 2)))
            ((and (= ch "\\") (member sec '("F" "f" "W" "w" "H" "h" "C" "c" "T" "t" "Q" "q" "A" "a" "S")))
             (setq semi (vl-string-search ";" raw (1- i)))
             (if semi (setq i (+ semi 2)) (setq i (+ i 2))))
            ((and (= ch "\\") (member sec '("L" "l" "O" "o" "K" "k" "\\" "{" "}")))
             (if (member sec '("\\" "{" "}")) (setq out (strcat out sec)))
             (setq i (+ i 2)))
            (T (setq out (strcat out ch) i (1+ i)))
          )
        )
        (vl-string-trim " \t\r\n" out)
      )
    )
  )

  ;; Checks if string `u` starts with a level prefix followed by a number
  ;; (e.g. "SIL57.51", "SIL 57.51", "SIL=57.51", "S.I.L 57.51", "RL58.50", "B.DIL4.51")
  (defun has-level-tag-p (u / pfxList pfx pLen rest c1 hit)
    (setq pfxList '("S.I.L" "SIL" "B.D.I.L" "B.DIL" "B/DIL" "B/D" "BDIL" "BD IL"
                    "T.O.S" "TOS" "B.O.P" "BOP" "I.L" "IL"
                    "F.F.L" "FFL" "R.F.L" "RFL" "O.G.L" "OGL" "E.G.L" "EGL"
                    "R.L" "RL" "G.L" "GL" "P.L" "PL" "F.L" "FL" "TWL" "BWL")
          hit     nil)
    (foreach pfx pfxList
      (if (not hit)
        (progn
          (setq pLen (strlen pfx))
          (if (and (> (strlen u) pLen) (= (substr u 1 pLen) pfx))
            (progn
              (setq rest (vl-string-trim " :=.-" (substr u (1+ pLen)))
                    c1   (if (> (strlen rest) 0) (substr rest 1 1) ""))
              (if (or (and (>= (ascii c1) 48) (<= (ascii c1) 57))
                      (and (member c1 '("+" "-"))
                           (> (strlen rest) 1)
                           (>= (ascii (substr rest 2 1)) 48)
                           (<= (ascii (substr rest 2 1)) 57)))
                (setq hit T)
              )
            )
          )
        )
      )
    )
    hit
  )

  ;; DRAINAGE FILTER: Skips SIL / Spot Levels / Sewer MHs / Bare numbers / Areas / Notes
  (defun should-skip-drainage-p (rawTxt / vis u)
    (setq vis (strip-all-mtext rawTxt)
          u   (strcase vis))
    (cond
      ((= u "") T)
      ;; 1. Sump Invert Levels (SIL57.51, SIL 57.11, S.I.L 56.48), IL, RL, FFL, RFL, GL, PL, B.DIL
      ((has-level-tag-p u) T)
      ;; 2. Multi-line Sewerage Manhole callout accidentally on the drainage layer
      ((or (wcmatch u "*GL=*,*IL=*,*GL:*,*IL:*,*DEPTH*")
           (wcmatch u "MH #*,MH-#*,EXTG MH*"))
       T)
      ;; 3. Bare spot elevation number (e.g. "58.50", "28.80")
      ((is-pure-number-p u) T)
      ;; 4. Pure gradient (e.g. "1:200", "1:100 28m")
      ((wcmatch u "1:#*,1 :#*") T)
      ;; 5. Bare un-ID'd pipe detail starting directly with 3-4 digit size ("600%%c 28m", "600mm")
      ((and (starts-with-3digits-p u)
            (or (wcmatch u "*%%C*,*Ø*,*∅*,*⌀*,*\\U+*,*MM*,*DIA*,*VCP*,*RCP*,*HDPE*,*UPVC*")
                (wcmatch u "###X###*,####X####*")))
       T)
      ;; 6. Area, dimension, road reserve, or general drafting labels
      ((or (wcmatch u "* M2,* SQ.M,* SQ.FT,* FT2,* HA,* AC,* ACRES,#'*,##'")
           (wcmatch u "JALAN*,RIZAB*,LOT *,PHASE *,BLOK *,BLOCK *,NOTE*,PROPOSED *,EXISTING *,TNB*,SAJ*,IWK*,SYABAS*"))
       T)
      (T nil)
    )
  )

  ;; SEWERAGE FILTER: Skips Sewer Pipe Details (225mmØ VCP, 1:200 55m),
  ;; Backdrop callouts (B.DIL4.51, B/D IL), SIL/RL/FFL spot levels, & non-MH notes
  (defun should-skip-sewerage-p (rawTxt / vis u hasMhData)
    (setq vis       (strip-all-mtext rawTxt)
          u         (strcase vis)
          hasMhData (and (or (wcmatch u "*GL=*,*IL=*,*GL:*,*IL:*,*DEPTH*")
                             (wcmatch u "*MH*"))
                         (not (wcmatch u "B.DIL*,B.D.I.L*,B/D*,BD IL*,BDIL*,BACKDROP*,BACK DROP*"))
                         (or (wcmatch u "*GL*,*MH*,*MANHOLE*,*FMH*,*SMH*,*IC*,*STP*,*SPS*"))))
    (cond
      ((= u "") T)
      ;; 1. Backdrop callouts ALWAYS skipped (even if they contain "IL=" or "IL:")
      ((wcmatch u "B.DIL*,B.D.I.L*,B/D*,BD IL*,BDIL*,BACKDROP*,BACK DROP*") T)
      ;; 2. If it is clearly a Manhole callout (has MH/GL+IL data), NEVER skip
      ((and hasMhData
            (or (wcmatch u "*GL=*,*GL:*,*DEPTH*")
                (and (wcmatch u "*MH*") (not (wcmatch u "*%%C*,*VCP*,*RCP*,*HDPE*,*UPVC*")))))
       nil)
      ;; 3. Sewer Pipe Details (diameter, material, or gradient labels like "225mmØ VCP", "1:200 55m")
      ((or (wcmatch u "1:#*,1 :#*")
           (wcmatch u "*%%C*,*Ø*,*∅*,*⌀*,*\\U+00F8*,*\\U+00D8*,*\\U+2205*,*\\U+2300*")
           (wcmatch u "*VCP*,*RCP*,*HDPE*,*UPVC*,*PVC*,*MSCL*,*U-DRAIN*,*BOX CULVERT*,*1:#*")
           (and (starts-with-3digits-p u) (wcmatch u "*MM*,*DIA*,*M")))
       T)
      ;; 4. Spot / Sump / Road Levels (SIL57.51, RL6.40, FFL27.80, RFL27.30)
      ((has-level-tag-p u) T)
      ;; 5. Bare numbers, areas, dimensions, road names
      ((or (is-pure-number-p u)
           (wcmatch u "* M2,* SQ.M,* SQ.FT,* FT2,* HA,* AC,*'*,*\"*")
           (wcmatch u "JALAN*,RIZAB*,LOT *,PHASE *,NOTE*,PROPOSED *,EXISTING ROAD*"))
       T)
      ;; 6. Keep standalone Manhole / Chamber / STP placeholder IDs (MH 8, EXTG MH-1, FMH1, SMH2, IC-1, STP)
      ((or (wcmatch u "MH*,EXTG MH*,EXISTING MH*,PROP*MH*,FMH*,SMH*,IC*,SPS*,STP*,SUMP*,OUTFALL*,MANHOLE*"))
       nil)
      ;; 7. Anything else on sewerage layer that doesn't resemble a manhole -> skip
      (T T)
    )
  )

  (defun should-skip-ent-p (rawTxt)
    (if (= csvMode "SEWERAGE")
      (should-skip-sewerage-p rawTxt)
      (should-skip-drainage-p rawTxt)
    )
  )

  ;; -------------------------------------------------------------------------
  ;; 3. UNIVERSAL MTEXT / TEXT PARSER (v3.6)
  ;;    Handles Space ("A1i 600%%C 28m 1:70"), ";", ":", ",", "\P", "(260 PE)",
  ;;    and Box/U-Drain ("D2; U-DRAIN 600x600 15m 1:200")
  ;;    Returns: (list stylePrefix displayId delimChar closeBraces tagSuffix)
  ;; -------------------------------------------------------------------------
  (defun split-mtext (txt / len i braceCnt loopP ch sec semi stylePrefix remTxt uRem
                            pSemi pComma pColon pSlashP pCR pLF pBrace pSpace pSpPar pPar
                            diaMarkers m pos pDia isMh lineBrk p
                            line1End parenPos validColon validComma punct
                            endPos displayId delimChar closeBraces tagSuffix)
    (setq len (strlen txt) i 1 braceCnt 0 loopP T)

    (while (and loopP (<= i len))
      (setq ch  (substr txt i 1)
            sec (if (< i len) (substr txt (1+ i) 1) ""))
      (cond
        ((= ch "{")
         (setq braceCnt (1+ braceCnt) i (1+ i)))
        ((= ch " ")
         (setq i (1+ i)))
        ((and (= ch "\\") (member sec '("F" "f" "W" "w" "H" "h" "C" "c" "T" "t" "Q" "q" "A" "a" "p")))
         (setq semi (vl-string-search ";" txt (1- i)))
         (if semi (setq i (+ semi 2)) (setq loopP nil)))
        ((and (= ch "\\") (member sec '("L" "l" "O" "o" "K" "k" "~")))
         (setq i (+ i 2)))
        (T (setq loopP nil))
      )
    )

    (setq stylePrefix (if (> i 1) (substr txt 1 (1- i)) "")
          remTxt      (substr txt i)
          uRem        (strcase remTxt))

    (setq pSemi   (vl-string-search ";" remTxt)
          pComma  (vl-string-search "," remTxt)
          pColon  (vl-string-search ":" remTxt)
          pSlashP (vl-string-search "\\P" uRem)
          pCR     (vl-string-search "\r" remTxt)
          pLF     (vl-string-search "\n" remTxt)
          pBrace  (vl-string-search "}" remTxt)
          pSpace  (vl-string-search " " remTxt)
          pSpPar  (vl-string-search " (" remTxt)
          pPar    (vl-string-search "(" remTxt))

    (setq diaMarkers '("%%C" "MM" "\\U+00F8" "\\U+00D8" "\\U+2205" "\\U+2300" "Ø" "∅" "⌀"
                       "DIA" "VCP" "RCP" "HDPE" "UPVC" "U-DRAIN" "UDRAIN" "BOX" "CULVERT" "CASCADE")
          pDia       nil)
    (foreach m diaMarkers
      (setq pos (vl-string-search m uRem))
      (if (and pos (or (null pDia) (< pos pDia)))
        (setq pDia pos)
      )
    )

    (setq lineBrk (strlen remTxt))
    (foreach p (list pSlashP pCR pLF pBrace)
      (if (and p (< p lineBrk)) (setq lineBrk p))
    )

    (setq isMh (or (= csvMode "SEWERAGE")
                   (wcmatch uRem "*GL=*,*IL=*,*GL:*,*IL:*,*DEPTH*,*\\PD=*")
                   (and (or (wcmatch uRem "MH*") (wcmatch uRem "*MANHOLE*"))
                        (or pSlashP pCR pLF))))

    (setq delimChar "" tagSuffix "" endPos lineBrk)

    (if isMh
      (progn
        (setq line1End lineBrk)
        (foreach p (list pSemi pComma)
          (if (and p (< p line1End)) (setq line1End p))
        )
        (setq parenPos
          (cond
            ((and pSpPar (> pSpPar 0) (< pSpPar line1End)) pSpPar)
            ((and pPar   (> pPar   0) (< pPar   line1End)) pPar)
            (T nil)
          )
        )
        (if parenPos
          (setq endPos    parenPos
                tagSuffix (substr remTxt (1+ parenPos) (- line1End parenPos)))
          (setq endPos line1End)
        )
        (if (and pSemi (= pSemi line1End)) (setq delimChar ";"))
      )
      (progn
        (setq validColon
          (if (and pColon
                   (not (wcmatch uRem "1:#*"))
                   (or (and pDia (< pColon pDia))
                       (and (null pDia) (< pColon 8))))
            pColon
            nil))
        (setq validComma
          (if (and pComma
                   (or (null pDia) (< pComma pDia) (<= pComma 12)))
            pComma
            nil))

        (setq punct lineBrk)
        (foreach p (list pSemi validComma validColon)
          (if (and p (< p punct)) (setq punct p))
        )

        (cond
          ((< punct lineBrk)
           (setq endPos    punct
                 delimChar (substr remTxt (1+ punct) 1)))

          ((and pSpace
                (< pSpace lineBrk)
                (<= pSpace 15)
                (or (and pDia (< pSpace pDia))
                    (starts-with-3digits-p (substr remTxt (+ pSpace 2)))))
           (setq endPos    pSpace
                 delimChar ""))

          (T
           (setq endPos    lineBrk
                 delimChar ""))
        )
      )
    )

    (setq displayId   (if (> endPos 0) (vl-string-trim " \t" (substr remTxt 1 endPos)) "")
          closeBraces "")
    (repeat braceCnt (setq closeBraces (strcat closeBraces "}")))
    (list stylePrefix displayId delimChar closeBraces tagSuffix)
  )

  ;; Preserves extra lines after D=/DEPTH on Sewerage Manholes (e.g. "\PB.DIL=4.51", "\PBACKDROP")
  (defun extract-extra-mh-lines (rawTxt / pos lines cur p out ln uLn)
    (setq pos (vl-string-search "\\P" (strcase rawTxt)))
    (if (null pos)
      ""
      (progn
        (setq cur   (substr rawTxt (+ pos 3))
              lines nil)
        (if (and (> (strlen cur) 0) (= (substr cur (strlen cur) 1) "}"))
          (setq cur (substr cur 1 (1- (strlen cur))))
        )
        (while (setq p (vl-string-search "\\P" (strcase cur)))
          (setq lines (cons (substr cur 1 p) lines)
                cur   (substr cur (+ p 3)))
        )
        (setq lines (reverse (cons cur lines))
              out   "")
        (foreach ln lines
          (setq uLn (strcase (vl-string-trim " \t" (strip-all-mtext ln))))
          (if (and (/= uLn "")
                   (not (wcmatch uLn "GL=*,GL:*,GL *,IL=*,IL:*,IL *,D=*,D:*,DEPTH*")))
            (setq out (strcat out "\\P" ln))
          )
        )
        out
      )
    )
  )

  ;; Preserves "=" vs ": " separator style on existing Manhole callouts
  (defun detect-mh-sep (rawTxt / u)
    (setq u (strcase rawTxt))
    (cond
      ((or (wcmatch u "*GL: *,*IL: *")) ": ")
      ((or (wcmatch u "*GL:*,*IL:*"))   ":")
      (T "=")
    )
  )

  ;; Formats drainage size cleanly: pure diameter "600" -> "600%%c",
  ;; box/U-drain spec "600x600" or "U-DRAIN 300" -> preserved verbatim
  (defun format-drain-size (val1Str / s)
    (setq s (vl-string-trim " \t" val1Str))
    (if (is-pure-number-p s)
      (strcat (itoa (fix (+ (atof s) 0.5))) "%%c")
      s
    )
  )

  ;; -------------------------------------------------------------------------
  ;; 4. AUTOCAD-SAFE 3-LAYER TEXT READER & WRITER
  ;; -------------------------------------------------------------------------
  (defun get-text (ent / elist typ obj res item)
    (setq elist (entget ent) typ (cdr (assoc 0 elist)) res nil)
    (if (and (null res) (boundp 'getpropertyvalue))
      (progn
        (setq res
          (cond
            ((= typ "MULTILEADER") (vl-catch-all-apply 'getpropertyvalue (list ent "MText/Contents")))
            ((= typ "MTEXT")       (vl-catch-all-apply 'getpropertyvalue (list ent "Contents")))
            ((= typ "TEXT")        (vl-catch-all-apply 'getpropertyvalue (list ent "TextString")))
            (T nil)
          )
        )
        (if (or (vl-catch-all-error-p res) (/= (type res) 'STR) (= res ""))
          (setq res nil)
        )
      )
    )
    (if (null res)
      (progn
        (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
        (if (and obj (not (vl-catch-all-error-p obj)))
          (setq res (vl-catch-all-apply 'vlax-get-property (list obj 'TextString)))
        )
        (if (or (vl-catch-all-error-p res) (/= (type res) 'STR) (= res ""))
          (setq res nil)
        )
      )
    )
    (if (null res)
      (cond
        ((= typ "MULTILEADER")
         (setq res "")
         (foreach item elist
           (if (and (= (car item) 304)
                    (/= (strcase (cdr item)) "LEADER_LINE{")
                    (= res ""))
             (setq res (cdr item))
           )
         ))
        ((= typ "MTEXT")
         (setq res "")
         (foreach item elist
           (if (or (= (car item) 3) (= (car item) 1))
             (setq res (strcat res (cdr item)))
           )
         ))
        (T
         (setq res (cdr (assoc 1 elist))))
      )
    )
    (if (and res (= (type res) 'STR)) res "")
  )

  (defun put-text (ent newTxt / elist typ ok res newElist replaced obj item)
    (setq elist (entget ent) typ (cdr (assoc 0 elist)) ok nil)
    (if (and (not ok) (boundp 'setpropertyvalue))
      (progn
        (setq res
          (cond
            ((= typ "MULTILEADER") (vl-catch-all-apply 'setpropertyvalue (list ent "MText/Contents" newTxt)))
            ((= typ "MTEXT")       (vl-catch-all-apply 'setpropertyvalue (list ent "Contents" newTxt)))
            ((= typ "TEXT")        (vl-catch-all-apply 'setpropertyvalue (list ent "TextString" newTxt)))
            (T nil)
          )
        )
        (if (and (not (vl-catch-all-error-p res)) (= (get-text ent) newTxt))
          (setq ok T)
        )
      )
    )
    (if (not ok)
      (progn
        (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
        (if (and obj (not (vl-catch-all-error-p obj)))
          (progn
            (setq res (vl-catch-all-apply 'vlax-put-property (list obj 'TextString newTxt)))
            (if (not (vl-catch-all-error-p res))
              (progn
                (vl-catch-all-apply 'vla-update (list obj))
                (if (= (get-text ent) newTxt)
                  (setq ok T)
                )
              )
            )
          )
        )
      )
    )
    (if (not ok)
      (cond
        ((= typ "MULTILEADER")
         (setq newElist nil replaced nil)
         (foreach item elist
           (if (and (not replaced)
                    (= (car item) 304)
                    (/= (strcase (cdr item)) "LEADER_LINE{"))
             (progn
               (setq newElist (cons (cons 304 newTxt) newElist))
               (setq replaced T)
             )
             (setq newElist (cons item newElist))
           )
         )
         (entmod (reverse newElist)))

        ((= typ "MTEXT")
         (setq newElist nil)
         (foreach item elist
           (if (/= (car item) 3)
             (if (= (car item) 1)
               (setq newElist (cons (cons 1 newTxt) newElist))
               (setq newElist (cons item newElist))
             )
           )
         )
         (entmod (reverse newElist)))

        (T
         (if (assoc 1 elist)
           (entmod (subst (cons 1 newTxt) (assoc 1 elist) elist))
         ))
      )
    )
    (entupd ent)
  )

  ;; -------------------------------------------------------------------------
  ;; 5. QA/QC BOX GENERATOR (Dedicated Layer CSVUPDATE-QA-ERR — Auto-Cleared)
  ;; -------------------------------------------------------------------------
  (defun get-box-center (ent elist entType / vla pMin pMax p)
    (setq p nil *csvu_min* nil *csvu_max* nil)
    (setq vla (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
    (if (and vla (not (vl-catch-all-error-p vla))
             (not (vl-catch-all-error-p
                    (vl-catch-all-apply '(lambda () (vla-getboundingbox vla '*csvu_min* '*csvu_max*)))))
             *csvu_min* *csvu_max*)
      (progn
        (setq pMin (vl-catch-all-apply 'vlax-safearray->list (list *csvu_min*))
              pMax (vl-catch-all-apply 'vlax-safearray->list (list *csvu_max*)))
        (if (and (listp pMin) (listp pMax))
          (setq p (list (/ (+ (car pMin) (car pMax)) 2.0)
                        (/ (+ (cadr pMin) (cadr pMax)) 2.0)
                        0.0))
        )
      )
    )
    (if (null p)
      (progn
        (if (= entType "MULTILEADER")
          (setq p (cdr (assoc 12 elist)))
        )
        (if (null p)
          (setq p (cdr (assoc 10 elist)))
        )
        (if p
          (setq p (trans p ent 0))
          (setq p '(0.0 0.0 0.0))
        )
        (setq p (list (+ (car p) (* errBoxSize 0.25))
                      (- (cadr p) (* errBoxSize 0.25))
                      0.0))
      )
    )
    p
  )

  (defun draw-qa-box (pt rad col / p1 p2 p3 p4)
    (setq p1 (list (- (car pt) rad) (- (cadr pt) rad) 0.0)
          p2 (list (+ (car pt) rad) (- (cadr pt) rad) 0.0)
          p3 (list (+ (car pt) rad) (+ (cadr pt) rad) 0.0)
          p4 (list (- (car pt) rad) (+ (cadr pt) rad) 0.0))
    (entmake (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") '(100 . "AcDbPolyline")
                   (cons 8 qaLay) (cons 62 col) '(90 . 4) '(70 . 1) (cons 43 errBoxWidth)
                   (list 10 (car p1) (cadr p1)) (list 10 (car p2) (cadr p2))
                   (list 10 (car p3) (cadr p3)) (list 10 (car p4) (cadr p4))))
  )

  ;; -------------------------------------------------------------------------
  ;; 6. CLICK-THROUGH TARGET PICKER
  ;; -------------------------------------------------------------------------
  (defun pick-target-text ( / loop sel e pt ssPick picked)
    (setq loop T picked nil)
    (while loop
      (setq sel (entsel "\nSelect ONE target pipe/manhole text to lock its layer (or press Enter to exit): "))
      (if sel
        (progn
          (setq e  (car sel)
                pt (cadr sel))
          (if (member (cdr (assoc 0 (entget e))) '("TEXT" "MTEXT" "MULTILEADER"))
            (setq picked e loop nil)
            (if (setq ssPick (ssget pt '((0 . "TEXT,MTEXT,MULTILEADER"))))
              (setq picked (ssname ssPick 0) loop nil)
              (princ (strcat "\nClicked object is a " (cdr (assoc 0 (entget e))) ". Please click directly on the text."))
            )
          )
        )
        (setq loop nil)
      )
    )
    picked
  )

  (defun join-str-list (lst sep / out item)
    (if (null lst)
      ""
      (progn
        (setq out (car lst))
        (foreach item (cdr lst)
          (setq out (strcat out sep item))
        )
        out
      )
    )
  )

  (princ "\nCommand: CSVUPDATE v3.6 (Hardened SIL & Sewer-Pipe Filter + Zero-Match Guard)")
  (setvar "CMDECHO" 0)

  ;; =========================================================================
  ;; STEP 1: READ CSV FILE & BUILD TWO-TIER LOOKUP TABLES
  ;; =========================================================================
  (setq filename (getfiled "Select Engineer's CSV File" "" "csv" 0))
  (if (not filename) (progn (princ "\nNo file selected.") (exit)))

  (setq file (open filename "r"))
  (if (not file)
    (progn
      (alert "Error: Cannot open CSV file.\nPlease close the file in Excel and try again.")
      (exit)
    )
  )

  (setq dictExact nil dictCanon nil csvDupKeys nil csvIdList nil
        sampleCsvIds nil totalCsvRows 0 csvMode "DRAINAGE" lineIdx 0)

  (while (setq line (read-line file))
    (setq lineIdx (1+ lineIdx))
    (if (= lineIdx 1) (setq line (strip-bom line)))
    (if (/= (vl-string-trim " \t\r\n" line) "")
      (progn
        (setq cols (split-csv line))
        (cond
          ((>= (length cols) 5)
           (setq id       (nth 0 cols)
                 val1     (nth 1 cols)
                 val2     (nth 2 cols)
                 val3     (nth 3 cols)
                 category (strcase (nth 4 cols)))
           (if (wcmatch category "*SEWER*,*MH*") (setq category "SEWERAGE" csvMode "SEWERAGE"))
           (if (and (not (is-csv-header-p id val1))
                    (/= (setq keyEx (normalize-id-exact id)) ""))
             (progn
               (setq keyCn        (normalize-id-canon id)
                     totalCsvRows (1+ totalCsvRows))
               (if (< (length sampleCsvIds) 5)
                 (setq sampleCsvIds (cons id sampleCsvIds))
               )
               (if (assoc keyEx dictExact)
                 (if (not (member keyEx csvDupKeys))
                   (setq csvDupKeys (cons keyEx csvDupKeys))
                 )
                 (progn
                   (setq csvIdList (cons (cons keyEx (strcase id)) csvIdList)
                         dictExact (cons (cons keyEx (list val1 val2 val3 category)) dictExact))
                   (if (not (assoc keyCn dictCanon))
                     (setq dictCanon (cons (cons keyCn (list val1 val2 val3 category keyEx)) dictCanon))
                   )
                 )
               )
             )
           ))

          ((>= (length cols) 2)
           (setq id   (nth 0 cols)
                 val1 (nth 1 cols))
           (if (and (not (is-csv-header-p id val1))
                    (/= (setq keyEx (normalize-id-exact id)) ""))
             (progn
               (setq keyCn        (normalize-id-canon id)
                     totalCsvRows (1+ totalCsvRows))
               (if (< (length sampleCsvIds) 5)
                 (setq sampleCsvIds (cons id sampleCsvIds))
               )
               (if (assoc keyEx dictExact)
                 (if (not (member keyEx csvDupKeys))
                   (setq csvDupKeys (cons keyEx csvDupKeys))
                 )
                 (progn
                   (setq csvIdList (cons (cons keyEx (strcase id)) csvIdList)
                         dictExact (cons (cons keyEx (list val1 "" "" "RAW2COL")) dictExact))
                   (if (not (assoc keyCn dictCanon))
                     (setq dictCanon (cons (cons keyCn (list val1 "" "" "RAW2COL" keyEx)) dictCanon))
                   )
                 )
               )
             )
           ))
        )
      )
    )
  )
  (close file)
  (setq file nil
        csvIdList    (reverse csvIdList)
        sampleCsvIds (reverse sampleCsvIds))

  (if (not dictExact)
    (progn (alert "Error: No valid data found in CSV.") (exit))
  )

  ;; =========================================================================
  ;; STEP 2: SELECT REFERENCE TEXT & CHECK FOR LOCKED LAYER
  ;; =========================================================================
  (setq refEnt (pick-target-text))
  (if (not refEnt) (progn (princ "\nCommand cancelled.") (exit)))

  (setq refLayer (cdr (assoc 8 (entget refEnt))))

  ;; Guard against locked layers in AutoCAD (DXF 70 bit 4 = Locked)
  (setq layerFlags (cdr (assoc 70 (tblsearch "LAYER" refLayer))))
  (if (and layerFlags (= (logand layerFlags 4) 4))
    (progn
      (alert (strcat "ERROR: Layer \"" refLayer "\" is currently LOCKED!\n\nPlease unlock the layer in AutoCAD and run CSVUPDATE again."))
      (exit)
    )
  )

  (setq ss (ssget "_X" (list '(0 . "TEXT,MTEXT,MULTILEADER")
                             (cons 8 (esc-filter refLayer))
                             (cons 410 (getvar "CTAB")))))

  ;; =========================================================================
  ;; STEP 3: PRE-SCAN (DUPLICATE COUNT + ZERO-MATCH SAFETY CHECK)
  ;; =========================================================================
  (if ss
    (progn
      (setq count (sslength ss) i 0 cadIdCounts nil preMatchCnt 0 sampleCadIds nil)

      ;; PASS 1: Count target IDs & verify at least 1 match exists before modifying drawing
      (while (< i count)
        (setq ent      (ssname ss i)
              elist    (entget ent)
              entLayer (cdr (assoc 8 elist)))
        (if (= (strcase entLayer) (strcase refLayer))
          (progn
            (setq oldTxt (get-text ent))
            (if (not (should-skip-ent-p oldTxt))
              (progn
                (setq parsed    (split-mtext oldTxt)
                      displayId (nth 1 parsed)
                      match     (lookup-csv displayId)
                      matchKey  (if match
                                  (if (= (length (cadr match)) 5)
                                    (nth 4 (cadr match))
                                    (car match)
                                  )
                                  (normalize-id-canon displayId)))
                (if match (setq preMatchCnt (1+ preMatchCnt)))
                (if (and (/= displayId "") (< (length sampleCadIds) 5))
                  (setq sampleCadIds (cons displayId sampleCadIds))
                )
                (if (/= matchKey "")
                  (if (setq existingCnt (assoc matchKey cadIdCounts))
                    (setq cadIdCounts (subst (cons matchKey (1+ (cdr existingCnt))) existingCnt cadIdCounts))
                    (setq cadIdCounts (cons (cons matchKey 1) cadIdCounts))
                  )
                )
              )
            )
          )
        )
        (setq i (1+ i))
      )

      ;; Zero-Match Safety Guard: Stops wrong CSV / wrong layer from drawing Red boxes
      (setq proceed T)
      (if (= preMatchCnt 0)
        (progn
          (alert (strcat "CSVUPDATE SAFETY STOP — 0 MATCHES FOUND!\n\n"
                         "Target Layer: " refLayer "\n"
                         "Discipline Mode: " csvMode "\n\n"
                         "Sample CSV IDs: " (join-str-list sampleCsvIds ", ") "\n"
                         "Sample CAD IDs: " (if sampleCadIds (join-str-list (reverse sampleCadIds) ", ") "(None detected after filter)") "\n\n"
                         "No CAD texts were modified and no Red boxes were drawn.\n"
                         "Check that you picked the right CSV file and the right CAD layer."))
          (setq proceed nil)
        )
      )

      ;; PASS 2: Inject CSV Data & Draw Red/Blue Boxes on Dedicated QA Layer
      (if proceed
        (progn
          (command "_.UNDO" "_Begin")
          (setq undoStarted T)
          (ensure-layer qaLay errBoxColor)
          (clear-qa-boxes)

          (setq i 0 updated 0 missing 0 dupCount 0 skipped 0 badDataCnt 0
                dupIdNames nil cadDupIdNames nil matchedCsvKeys nil unmatchedCsvIds nil
                errorPt nil dupPt nil)
          (setvar "DIMZIN" 0)

          (while (< i count)
            (setq ent      (ssname ss i)
                  elist    (entget ent)
                  entType  (cdr (assoc 0 elist))
                  entLayer (cdr (assoc 8 elist)))

            (if (= (strcase entLayer) (strcase refLayer))
              (progn
                (setq oldTxt (get-text ent))

                (if (should-skip-ent-p oldTxt)
                  (setq skipped (1+ skipped))
                  (progn
                    (setq parsed      (split-mtext oldTxt)
                          stylePrefix (nth 0 parsed)
                          displayId   (nth 1 parsed)
                          delimChar   (nth 2 parsed)
                          closeBraces (nth 3 parsed)
                          tagSuffix   (nth 4 parsed)
                          match       (lookup-csv displayId)
                          matchKey    (if match
                                        (if (= (length (cadr match)) 5)
                                          (nth 4 (cadr match))
                                          (car match)
                                        )
                                        (normalize-id-canon displayId)))

                    (setq pt     (get-box-center ent elist entType)
                          hgt    (if (= entType "MULTILEADER") (cdr (assoc 140 elist)) (cdr (assoc 40 elist)))
                          boxRad (if (and hgt (> (* hgt 4.0) errBoxSize)) (* hgt 4.0) errBoxSize))

                    ;; Check Duplicate IDs in CAD or CSV
                    (setq isCadDup (and (/= matchKey "")
                                        (assoc matchKey cadIdCounts)
                                        (> (cdr (assoc matchKey cadIdCounts)) 1))
                          isCsvDup (and (/= matchKey "") (member matchKey csvDupKeys)))

                    (if isCadDup
                      (if (not (member (strcase displayId) cadDupIdNames))
                        (setq cadDupIdNames (cons (strcase displayId) cadDupIdNames))
                      )
                    )

                    (if (or isCadDup isCsvDup)
                      (progn
                        (draw-qa-box pt (* boxRad 1.15) dupBoxColor)
                        (setq dupCount (1+ dupCount))
                        (if (not (member (strcase displayId) dupIdNames))
                          (setq dupIdNames (cons (strcase displayId) dupIdNames))
                        )
                        (if (null dupPt) (setq dupPt pt))
                      )
                    )

                    ;; Match found in CSV -> validate data & inject
                    (if match
                      (progn
                        (if (not (member matchKey matchedCsvKeys))
                          (setq matchedCsvKeys (cons matchKey matchedCsvKeys))
                        )
                        (setq dataList (cadr match)
                              val1     (nth 0 dataList)
                              val2     (nth 1 dataList)
                              val3     (nth 2 dataList)
                              category (nth 3 dataList)
                              newTxt   nil)

                        (cond
                          ((= category "RAW2COL")
                           (if (/= (vl-string-trim " \t" val1) "")
                             (setq newTxt val1)
                             (setq badDataCnt (1+ badDataCnt))
                           ))

                          ((= category "SEWERAGE")
                           (setq glNum (safe-num val1)
                                 ilNum (safe-num val2)
                                 dNum  (safe-num val3))
                           (if (and glNum ilNum)
                             (progn
                               (if (null dNum) (setq dNum (- glNum ilNum)))
                               (setq glStr      (fmt-2dec glNum)
                                     ilStr      (fmt-2dec ilNum)
                                     dStr       (fmt-2dec dNum)
                                     mhSep      (detect-mh-sep oldTxt)
                                     extraLines (extract-extra-mh-lines oldTxt)
                                     newTxt     (strcat stylePrefix displayId tagSuffix delimChar
                                                        "\\PGL" mhSep glStr
                                                        "\\PIL" mhSep ilStr
                                                        "\\PD"  mhSep dStr
                                                        extraLines closeBraces))
                             )
                             (progn
                               (draw-qa-box pt boxRad errBoxColor)
                               (setq badDataCnt (1+ badDataCnt))
                               (if (null errorPt) (setq errorPt pt))
                             )
                           ))

                          (T
                           ;; DRAINAGE: supports circular sizes ("600" -> "600%%c") AND box/U-drain ("600x600")
                           (setq lenNum  (safe-num val2)
                                 gradNum (safe-num val3))
                           (if (and (/= (vl-string-trim " \t" val1) "") lenNum gradNum)
                             (progn
                               (setq szStr   (format-drain-size val1)
                                     lenStr  (itoa (fix (+ lenNum 0.5)))
                                     gradStr (itoa (fix (+ gradNum 0.5))))
                               (cond
                                 ((<= lenNum 6.0)
                                  (setq newTxt (strcat stylePrefix displayId delimChar "\\P" szStr "\\P" lenStr "m\\P1:" gradStr closeBraces)))
                                 ((<= lenNum 14.0)
                                  (setq newTxt (strcat stylePrefix displayId delimChar " " szStr "\\P" lenStr "m 1:" gradStr closeBraces)))
                                 (T
                                  (setq newTxt (strcat stylePrefix displayId delimChar " " szStr " " lenStr "m 1:" gradStr closeBraces)))
                               )
                             )
                             (progn
                               (draw-qa-box pt boxRad errBoxColor)
                               (setq badDataCnt (1+ badDataCnt))
                               (if (null errorPt) (setq errorPt pt))
                             )
                           ))
                        )

                        (if newTxt
                          (progn
                            (put-text ent newTxt)
                            (setq updated (1+ updated))
                          )
                        )
                      )
                      (progn
                        (draw-qa-box pt boxRad errBoxColor)
                        (setq missing (1+ missing))
                        (if (null errorPt) (setq errorPt pt))
                      )
                    )
                  )
                )
              )
            )
            (setq i (1+ i))
          )

          ;; Find CSV IDs missing in CAD
          (foreach csvEntry csvIdList
            (if (not (member (car csvEntry) matchedCsvKeys))
              (setq unmatchedCsvIds (cons (cdr csvEntry) unmatchedCsvIds))
            )
          )
          (setq unmatchedCsvIds (reverse unmatchedCsvIds)
                cadDupIdNames   (reverse cadDupIdNames)
                dupIdNames      (reverse dupIdNames))

          ;; Command-Line QA/QC Engineering Audit Report
          (princ "\n================================================================")
          (princ "\n          CSVUPDATE v3.6 — QA/QC ENGINEERING AUDIT REPORT       ")
          (princ "\n================================================================")
          (princ (strcat "\n  Target CAD Layer            : " refLayer))
          (princ (strcat "\n  Discipline Mode             : " csvMode))
          (princ (strcat "\n  QA/QC Box Layer             : " qaLay " (auto-cleared each run)"))
          (princ "\n----------------------------------------------------------------")
          (princ "\n  1. TOTAL CSV ROWS VS. TOTAL MATCHED IN CAD")
          (princ (strcat "\n     - Total CSV Rows Loaded  : " (itoa totalCsvRows) " (" (itoa (length csvIdList)) " unique CSV IDs)"))
          (princ (strcat "\n     - Total Matched in CAD   : " (itoa (length matchedCsvKeys)) " unique CSV IDs (" (itoa updated) " CAD texts updated)"))
          (princ (strcat "\n     - Non-Target Skipped     : " (itoa skipped)
                         (if (= csvMode "SEWERAGE")
                           " (Pipe Details / B.DIL / Spot Levels ignored)"
                           " (SIL / Spot Levels / Notes ignored)")))
          (princ (strcat "\n     - CSV IDs Not in CAD     : " (itoa (length unmatchedCsvIds))))
          (princ (strcat "\n     - CAD Texts Not in CSV   : " (itoa missing) " [Flagged with RED Box]"))
          (princ (strcat "\n     - Duplicate CAD Texts    : " (itoa dupCount) " [Flagged with BLUE Box]"))
          (if (> badDataCnt 0)
            (princ (strcat "\n     - Bad/Blank CSV Values   : " (itoa badDataCnt) " [Protected from 0.00 overwrite]"))
          )
          (princ "\n----------------------------------------------------------------")
          (princ "\n  2. CSV IDs NOT FOUND ANYWHERE IN CAD SELECTION:")
          (if unmatchedCsvIds
            (princ (strcat "\n     " (join-str-list unmatchedCsvIds ", ")))
            (princ "\n     None (All CSV IDs were found in CAD)")
          )
          (princ "\n----------------------------------------------------------------")
          (princ "\n  3. DUPLICATE IDs FOUND IN CAD:")
          (if cadDupIdNames
            (princ (strcat "\n     " (join-str-list cadDupIdNames ", ")))
            (if dupIdNames
              (princ (strcat "\n     " (join-str-list dupIdNames ", ")))
              (princ "\n     None (No duplicate IDs found in CAD)")
            )
          )
          (princ "\n================================================================\n")

          (setq zoomTarget (if errorPt errorPt dupPt))

          (alert (strcat "CSV DATA INJECTION COMPLETE (v3.6)\n\n"
                         "Target Layer: " refLayer "\n"
                         "Mode: " csvMode "\n\n"
                         "1. Summary:\n"
                         "   - CSV Rows Loaded: " (itoa totalCsvRows) " (" (itoa (length csvIdList)) " unique IDs)\n"
                         "   - Matched & Updated: " (itoa updated) " CAD texts\n"
                         "   - Non-Target Filtered Out: " (itoa skipped)
                         (if (= csvMode "SEWERAGE") " (Pipe Details/B.DIL/Levels)\n" " (SIL/Levels/Notes)\n")
                         "   - Missing from CSV (RED Box): " (itoa missing) "\n"
                         "   - Duplicate IDs Found (BLUE Box): " (itoa dupCount) "\n"
                         (if (> badDataCnt 0) (strcat "   - Invalid CSV Cells Skipped: " (itoa badDataCnt) "\n") "")
                         "\n2. CSV IDs NOT Found in CAD (" (itoa (length unmatchedCsvIds)) "):\n   "
                         (if unmatchedCsvIds (join-str-list unmatchedCsvIds ", ") "None") "\n\n"
                         "3. Duplicate IDs Found in CAD:\n   "
                         (if cadDupIdNames
                           (join-str-list cadDupIdNames ", ")
                           (if dupIdNames (join-str-list dupIdNames ", ") "None"))
                         "\n\nQA Boxes placed on layer [" qaLay "] (Press F2 for full report)."
                         (if zoomTarget "\nClick OK to jump directly to the first flagged box." "")))

          (if undoStarted (progn (command "_.UNDO" "_End") (setq undoStarted nil)))
          (if zoomTarget
            (vl-catch-all-apply '(lambda () (command "_.ZOOM" "_C" (trans zoomTarget 0 1) zoomHeight)))
          )
        )
      )
    )
    (alert (strcat "No text objects found on layer: " refLayer))
  )

  (if oldDimZin (setvar "DIMZIN" oldDimZin))
  (if oldCmd    (setvar "CMDECHO" oldCmd))
  (princ)
)
