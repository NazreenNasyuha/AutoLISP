;;; ==========================================================================
;;; SYSTEM      : Civil & Infrastructure CAD Automation Suite (ATJ 2A/2B v3.0)
;;; MODULE      : LISPS/atjbatch.lsp
;;; COMMAND     : ATJBATCH - Batch Excel/CSV Signage Schedule to CAD Detail Sheet
;;; REQUIRED TTF: LLMNARRO_0.ttf (LLMNARRO) & LLMNORMAL_C.ttf (LLMNORMA)
;;; DESCRIPTION : Imports a CSV Signage Schedule and batch-generates an entire
;;;               Modelspace grid of JKR ATJ 2A/2B TrueType signboards using
;;;               required LLMNARRO_0.ttf & LLMNORMAL_C.ttf fonts, automatic
;;;               ATJ mosaic spacing, dimensions, JKR specs, and BQ Area (m2).
;;; COMPATIBILITY: AutoCAD 2018-2026, AutoCAD LT 2024+, GstarCAD, ZWCAD, BricsCAD
;;; ==========================================================================

(vl-load-com)

(if (not (boundp 'atj:build-signboard))
  (if (findfile "atj-core.lsp") (load "atj-core.lsp"))
)

;; RFC-4180 quote-aware CSV line parser + UTF-8 BOM stripper
(defun atj:parse-csv-line (line / n i ch inQ cur out)
  (if (and (>= (strlen line) 3)
           (= (ascii (substr line 1 1)) 239)
           (= (ascii (substr line 2 1)) 187)
           (= (ascii (substr line 3 1)) 191))
    (setq line (substr line 4))
  )
  (setq n (strlen line) i 1 inQ nil cur "" out nil)
  (while (<= i n)
    (setq ch (substr line i 1))
    (cond
      ((and (= ch "\"") inQ (< i n) (= (substr line (1+ i) 1) "\""))
       (setq cur (strcat cur "\"") i (1+ i)))
      ((= ch "\"")
       (setq inQ (not inQ)))
      ((and (= ch ",") (not inQ))
       (setq out (cons (atj:clean-str cur) out) cur ""))
      (t
       (setq cur (strcat cur ch)))
    )
    (setq i (1+ i))
  )
  (setq out (cons (atj:clean-str cur) out))
  (reverse out)
)

;; Maps friendly Excel preset names/aliases to official ATJ preset IDs
(defun atj:resolve-preset-alias (raw / s)
  (setq s (strcase (atj:clean-str raw)))
  (cond
    ((assoc s *atj:presets*) s)
    ((or (vl-string-search "STREET" s) (vl-string-search "JALAN" s)) "STREET_NAME")
    ((or (vl-string-search "LLM" s) (vl-string-search "EXPRESS" s))  "LLM_GREEN")
    ((or (vl-string-search "RM5" s) (vl-string-search "MAND" s))     "RM5_MAND")
    ((or (vl-string-search "WD46" s) (vl-string-search "AWAS" s))    "WD46_AWAS")
    ((or (vl-string-search "WD49" s) (vl-string-search "WD50" s) (vl-string-search "PERINGAT" s)) "WD49_WARN")
    ((or (vl-string-search "WD51" s) (vl-string-search "KAMERA" s) (vl-string-search "CAM" s))    "WD51_CAM")
    ((or (= s "INFO1") (vl-string-search "SERVICE" s))               "INFO_1_SVC")
    ((or (= s "INFO2") (vl-string-search "REC" s) (vl-string-search "HERITAGE" s)) "INFO_2_REC")
    ((or (= s "INFO3") (vl-string-search "TAMAN" s) (vl-string-search "HOUS" s))   "INFO_3_HSG")
    ((or (= s "INFO4") (vl-string-search "RIVER" s) (vl-string-search "SUNGAI" s)) "INFO_4_RIV")
    ((or (= s "INFO5") (vl-string-search "TOWN" s) (vl-string-search "VILLAGE" s)) "INFO_5_TWN")
    ((or (= s "INFO6") (vl-string-search "GOV_BLDG" s) (vl-string-search "GOVT" s)) "INFO_6_GOV")
    ((or (= s "INFO7") (vl-string-search "KLIA" s) (vl-string-search "PREM" s))    "INFO_7_PRM")
    ((or (= s "INFO8") (vl-string-search "ADVICE" s) (vl-string-search "MSG" s))   "INFO_8_MSG")
    ((or (= s "INFO9") (vl-string-search "HAZARD" s))                              "INFO_9_WRN")
    (t "GUIDE_BLUE")
  )
)

;; Writes a ready-to-use Excel CSV template for the drafting team
(defun atj:write-batch-template ( / savePath f )
  (setq savePath (getfiled "Save ATJ Signage Schedule CSV Template"
                           (strcat (getvar "DWGPREFIX") "ATJ_Sign_Schedule_Template.csv")
                           "csv" 1))
  (if (and savePath (setq f (open savePath "w")))
    (progn
      (write-line "SignRef,Preset,SpeedKmh,Carriageway,HeightOverride,Arrow,Line1,Line2,Line3,Line4" f)
      (write-line "S-01,GUIDE_BLUE,80,SINGLE,,LEFT,Kuala Lumpur,Seremban,Sepang," f)
      (write-line "S-02,STREET_NAME,60,SINGLE,,NONE,JLN. ALOR SETAR - KANGAR,,," f)
      (write-line "S-03,RM5_MAND,90,MULTI,,NONE,KENDERAAN BERAT,IKUT KIRI,," f)
      (write-line "S-04,WD46_AWAS,80,SINGLE,200,NONE,AWAS,SELEKOH MERBAHAYA,100 m," f)
      (write-line "S-05,WD51_CAM,80,SINGLE,,NONE,ZON OPERASI,KAMERA,," f)
      (write-line "S-06,INFO_4_RIV,80,SINGLE,,NONE,Sg. Klang,,," f)
      (write-line "S-07,INFO_5_TWN,60,SINGLE,,NONE,Tampin,,," f)
      (write-line "S-08,LLM_GREEN,110,MULTI,,UP,Alor Setar,EXIT A,," f)
      (close f)
      (princ (strcat "\n[ATJBATCH] Template saved to: " savePath))
      (princ "\n  Open in Excel, fill your project signage schedule, save as CSV, then run ATJBATCH -> Import.")
    )
    (princ "\n[ATJBATCH] Template export cancelled.")
  )
)

(defun c:atjbatch ( / *error* oldCmd oldOs mode csvPath f line cols rows
                      pt0 colsPerRow gapX gapY colIdx rowMaxH curX curY
                      totalSigns totalArea bqLines rec sRef pId spBand cway
                      hOv H arr l1 l2 l3 l4 out panW panH areaM2 summaryStr )
  (setq oldCmd (getvar "CMDECHO")
        oldOs  (getvar "OSMODE"))

  (defun *error* (msg)
    (if f (vl-catch-all-apply 'close (list f)))
    (if oldOs  (setvar "OSMODE" oldOs))
    (if oldCmd (setvar "CMDECHO" oldCmd))
    (if (boundp 'command-s)
      (vl-catch-all-apply '(lambda () (command-s "_.UNDO" "_End")))
      (vl-catch-all-apply '(lambda () (command "_.UNDO" "_End")))
    )
    (if (and msg (not (member (strcase msg) '("CONSOLE BREAK" "FUNCTION CANCELLED" "QUIT / EXIT ABORT"))))
      (princ (strcat "\n[ATJBATCH] Error: " msg)))
    (princ)
  )

  (if (not (boundp 'atj:require-llm-fonts))
    (progn (princ "\n[ATJBATCH] Error: atj-core.lsp not loaded. Run LOADALL first.") (exit))
  )
  (if (not (atj:require-llm-fonts "ATJBATCH"))
    (exit)
  )

  (princ "\n================================================================")
  (princ "\n  ATJBATCH - Excel/CSV Signage Schedule to ATJ TrueType Boards  ")
  (princ "\n================================================================")

  (initget "Import Template")
  (setq mode (getkword "\nAction [Import (CSV schedule) / Template (create sample CSV)] <Import>: "))
  (if (null mode) (setq mode "Import"))

  (if (= (strcase mode) "TEMPLATE")
    (atj:write-batch-template)
    (progn
      (setq csvPath (getfiled "Select ATJ Signage Schedule CSV File" (getvar "DWGPREFIX") "csv" 0))
      (if (and csvPath (setq f (open csvPath "r")))
        (progn
          (setq rows nil)
          (while (setq line (read-line f))
            (if (/= (atj:clean-str line) "")
              (progn
                (setq cols (atj:parse-csv-line line))
                ;; Skip header row if first cell looks like header
                (if (not (and (null rows)
                              (or (= (strcase (car cols)) "SIGNREF")
                                  (= (strcase (car cols)) "REF")
                                  (= (strcase (car cols)) "SIGN REF"))))
                  (setq rows (cons cols rows))
                )
              )
            )
          )
          (close f)
          (setq f nil
                rows (reverse rows))

          (if (null rows)
            (princ "\n[ATJBATCH] No signage rows found in CSV file.")
            (progn
              (setq colsPerRow (getint (strcat "\nSigns per row in Modelspace grid (" (itoa (length rows)) " signs found) <3>: ")))
              (if (or (null colsPerRow) (< colsPerRow 1)) (setq colsPerRow 3))
              (setq pt0 (getpoint "\nPick top-left origin for Sign Face Detail Sheet grid: "))
              (if pt0
                (progn
                  (setvar "CMDECHO" 0)
                  (vl-catch-all-apply '(lambda () (command "_.UNDO" "_Begin")))
                  (setvar "OSMODE" 0)

                  (setq gapX       1200.0
                        gapY       1800.0
                        colIdx     0
                        rowMaxH    0.0
                        curX       (float (car pt0))
                        curY       (float (cadr pt0)) ; Top edge Y of current grid row
                        totalSigns 0
                        totalArea  0.0
                        bqLines    nil)

                  (foreach rec rows
                    (setq sRef   (if (nth 0 rec) (nth 0 rec) (strcat "S-" (itoa (1+ totalSigns))))
                          pId    (atj:resolve-preset-alias (if (nth 1 rec) (nth 1 rec) "GUIDE_BLUE"))
                          spBand (if (and (nth 2 rec) (/= (nth 2 rec) "")) (nth 2 rec) "80")
                          cway   (if (and (nth 3 rec) (/= (nth 3 rec) "")) (strcase (nth 3 rec)) "SINGLE")
                          hOv    (if (and (nth 4 rec) (/= (nth 4 rec) "")) (atof (nth 4 rec)) 0.0)
                          arr    (if (and (nth 5 rec) (/= (nth 5 rec) "")) (strcase (nth 5 rec)) "NONE")
                          l1     (if (nth 6 rec) (nth 6 rec) "")
                          l2     (if (nth 7 rec) (nth 7 rec) "")
                          l3     (if (nth 8 rec) (nth 8 rec) "")
                          l4     (if (nth 9 rec) (nth 9 rec) ""))

                    (setq H (if (> hOv 0.0) hOv (atj:get-speed-height spBand cway pId)))

                    ;; Only generate if at least 1 text line exists
                    (if (or (/= l1 "") (/= l2 "") (/= l3 "") (/= l4 ""))
                      (progn
                        ;; Pre-compute height so every sign in the row is cleanly TOP-aligned (zero overlap!)
                        ;; Preserve exact CSV casing (autoCase=nil) so CAPS vs Title Case routes each word's table accurately!
                        (setq panH (cadr (atj:calc-sign-dims pId (list l1 l2 l3 l4) H nil arr nil)))
                        (setq out
                          (atj:build-signboard
                            (list curX (- curY panH))
                            pId
                            (list l1 l2 l3 l4)
                            H
                            spBand
                            cway
                            nil
                            arr
                            T
                            sRef
                            nil
                          )
                        )
                        (setq panW       (cdr (assoc "WIDTH"  out))
                              panH       (cdr (assoc "HEIGHT" out))
                              areaM2     (cdr (assoc "AREA"   out))
                              totalSigns (1+ totalSigns)
                              totalArea  (+ totalArea areaM2)
                              rowMaxH    (max rowMaxH panH)
                              bqLines    (cons (strcat sRef " | " pId " | "
                                                       (itoa (fix (+ panW 0.5))) "x" (itoa (fix (+ panH 0.5)))
                                                       "mm | " (rtos areaM2 2 2) " m2")
                                               bqLines))

                        ;; Advance grid position
                        (setq colIdx (1+ colIdx))
                        (if (>= colIdx colsPerRow)
                          (setq colIdx  0
                                curX    (float (car pt0))
                                curY    (- curY rowMaxH gapY)
                                rowMaxH 0.0)
                          (setq curX (+ curX panW gapX))
                        )
                      )
                    )
                  )

                  ;; Place BQ Summary MTEXT neatly above the top row
                  (setq summaryStr
                    (strcat
                      "ATJ 2A/2B SIGNAGE SCHEDULE BQ SUMMARY"
                      "\\PTotal Signs Generated : " (itoa totalSigns)
                      "\\PTotal Sign Face Area  : " (rtos totalArea 2 2) " m2"
                      "\\PSource CSV            : " (vl-filename-base csvPath) ".csv"
                    )
                  )
                  (atj:ensure-layer "ATJ-SIGN-SPEC" 2)
                  (entmake
                    (list
                      '(0 . "MTEXT")
                      '(100 . "AcDbEntity")
                      '(8 . "ATJ-SIGN-SPEC")
                      '(62 . 2)
                      '(100 . "AcDbMText")
                      (list 10 (float (car pt0)) (+ (float (cadr pt0)) 1200.0) 0.0)
                      '(40 . 220.0)
                      '(71 . 7) ; Bottom Left above row 1
                      (cons 1 summaryStr)
                    )
                  )

                  (vl-catch-all-apply '(lambda () (command "_.UNDO" "_End")))
                  (setvar "OSMODE" oldOs)
                  (setvar "CMDECHO" oldCmd)

                  ;; Print Command-Line BQ Takeoff Audit
                  (princ "\n================================================================")
                  (princ "\n  ATJBATCH - SIGNAGE DETAIL SHEET & BQ AREA TAKEOFF COMPLETE    ")
                  (princ "\n================================================================")
                  (foreach line (reverse bqLines)
                    (princ (strcat "\n  " line))
                  )
                  (princ "\n----------------------------------------------------------------")
                  (princ (strcat "\n  TOTAL SIGNS : " (itoa totalSigns)))
                  (princ (strcat "\n  TOTAL AREA  : " (rtos totalArea 2 2) " m2"))
                  (princ "\n================================================================")

                  ;; Copy total area to clipboard via jrk-core 4-layer engine if loaded
                  (if (boundp 'jrk:copy-clip)
                    (if (jrk:copy-clip (rtos totalArea 2 2))
                      (princ "\n  [Clipboard] Total BQ Sign Area (m2) copied to clipboard.")
                    )
                  )
                )
              )
            )
          )
        )
        (princ "\n[ATJBATCH] Cancelled.")
      )
    )
  )
  (princ)
)

(princ)
