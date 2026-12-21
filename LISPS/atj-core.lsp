;;; ==========================================================================
;;; SYSTEM      : Civil & Infrastructure CAD Automation Suite (ATJ 2A/2B v2.0)
;;; MODULE      : LISPS/atj-core.lsp
;;; DESCRIPTION : Official JKR ATJ 2A/85 & ATJ 2B/85 (Pindaan 2019) Appendix 2
;;;               (pp. 92-100) Solid-Filled Vector Road Traffic Sign Engine:
;;;                 - Exact ATJ 2A pp. 95-96 Ccrige Narrow table (A-Z, a-z, 0-9)
;;;                 - Complete ATJ 2E / Transport Heavy Normal table (A-Z, a-z, 0-9)
;;;                 - Zero-TTF Solid-Filled JKR Vector Blocks (ATJ2_C_* / ATJ2_N_*)
;;;                   with true counter holes & Mosaic-Tile Origin (0,0)
;;;                 - Exact Mosaic-Tile stepping: L = { SW - (k1 + k2) } H
;;;                   and Hm = Hu + H + Hb = (0.085 + 1.000 + 0.364) H = 1.449 H
;;;                   with JKR "say 5mm" ceiling rounding
;;;                 - Dimensioned JKR Mosaic Tile & Calculation Sheet drafter
;;;                 - 16 standard JKR/LLM sign presets & XDATA round-trip editor
;;; COMPATIBILITY: AutoCAD 2018-2026, AutoCAD LT 2024+, GstarCAD, ZWCAD, BricsCAD
;;; ==========================================================================

(vl-load-com)

;; Auto-load solid-filled JKR glyph contour database (atj-glyphs.lsp) if not yet in memory
(if (not (boundp '*atj:jkr-glyphs*))
  (progn
    (cond
      ((findfile "atj-glyphs.lsp") (load (findfile "atj-glyphs.lsp")))
      ((and (findfile "load-all.lsp")
            (findfile (strcat (vl-filename-directory (findfile "load-all.lsp")) "\\LISPS\\atj-glyphs.lsp")))
       (load (strcat (vl-filename-directory (findfile "load-all.lsp")) "\\LISPS\\atj-glyphs.lsp")))
      ((and (/= (getvar "DWGPREFIX") "")
            (findfile (strcat (getvar "DWGPREFIX") "LISPS\\atj-glyphs.lsp")))
       (load (strcat (getvar "DWGPREFIX") "LISPS\\atj-glyphs.lsp")))
    )
  )
)

;; Register XDATA Application ID for smart sign editing & auditing
(if (not (tblsearch "APPID" "JRK_ATJ_SIGN"))
  (regapp "JRK_ATJ_SIGN")
)

;; ============================================================================
;; 1. EXACT ATJ 2A (PINDAAN 2019) APPENDIX 2 TABLES (PAGES 95-96)
;;    Format: (ascii-code k1 k2 w1 W)
;; ============================================================================

(setq *atj:narrow-table*
  '(
    ;; Upper Case A-Z - ATJ 2A Page 95 (Left Table)
    (65 0.061 0.061 0.594 0.715) ; A
    (66 0.133 0.085 0.521 0.739) ; B
    (67 0.073 0.061 0.582 0.715) ; C
    (68 0.133 0.073 0.564 0.770) ; D
    (69 0.121 0.067 0.442 0.630) ; E
    (70 0.133 0.048 0.394 0.576) ; F
    (71 0.073 0.115 0.576 0.764) ; G
    (72 0.127 0.127 0.533 0.788) ; H
    (73 0.121 0.121 0.200 0.442) ; I
    (74 0.030 0.121 0.321 0.473) ; J
    (75 0.133 0.048 0.545 0.727) ; K
    (76 0.127 0.048 0.370 0.545) ; L
    (77 0.121 0.121 0.642 0.885) ; M
    (78 0.121 0.121 0.539 0.782) ; N
    (79 0.067 0.067 0.600 0.733) ; O
    (80 0.121 0.048 0.515 0.685) ; P
    (81 0.061 0.067 0.600 0.727) ; Q
    (82 0.121 0.048 0.558 0.727) ; R
    (83 0.061 0.073 0.521 0.655) ; S
    (84 0.036 0.036 0.424 0.497) ; T
    (85 0.121 0.121 0.521 0.764) ; U
    (86 0.048 0.061 0.594 0.703) ; V
    (87 0.048 0.061 0.776 0.885) ; W
    (88 0.061 0.061 0.545 0.667) ; X
    (89 0.061 0.061 0.594 0.715) ; Y
    (90 0.061 0.061 0.461 0.582) ; Z

    ;; Lower Case a-z - ATJ 2A Page 95 (Right Table)
    (97  0.048 0.061 0.509 0.618) ; a
    (98  0.091 0.061 0.455 0.606) ; b
    (99  0.055 0.055 0.448 0.558) ; c
    (100 0.048 0.109 0.448 0.606) ; d
    (101 0.048 0.061 0.473 0.582) ; e
    (102 0.042 0.024 0.418 0.485) ; f
    (103 0.061 0.103 0.455 0.618) ; g
    (104 0.085 0.085 0.485 0.655) ; h
    (105 0.085 0.085 0.194 0.364) ; i
    (106 0.024 0.097 0.339 0.461) ; j
    (107 0.097 0.024 0.473 0.594) ; k
    (108 0.097 0.024 0.303 0.424) ; l
    (109 0.091 0.091 0.776 0.958) ; m
    (110 0.097 0.097 0.461 0.655) ; n
    (111 0.048 0.048 0.485 0.582) ; o
    (112 0.091 0.048 0.467 0.606) ; p
    (113 0.048 0.103 0.455 0.606) ; q
    (114 0.091 0.042 0.339 0.473) ; r
    (115 0.048 0.048 0.448 0.545) ; s
    (116 0.033 0.024 0.430 0.487) ; t
    (117 0.097 0.091 0.467 0.655) ; u
    (118 0.048 0.048 0.509 0.606) ; v
    (119 0.048 0.048 0.667 0.764) ; w
    (120 0.048 0.048 0.467 0.564) ; x
    (121 0.048 0.042 0.503 0.594) ; y
    (122 0.048 0.048 0.412 0.509) ; z

    ;; Ccrige Narrow Numbers 1-9, 0 - ATJ 2A Page 96 (Exact JKR printed values!)
    (49 0.061 0.133 0.303 0.497) ; 1
    (50 0.091 0.091 0.515 0.657) ; 2 (Exact printed W = 0.657 per ATJ 2A p. 96)
    (51 0.061 0.109 0.545 0.715) ; 3
    (52 0.042 0.091 0.594 0.727) ; 4
    (53 0.079 0.091 0.570 0.739) ; 5
    (54 0.073 0.103 0.552 0.727) ; 6
    (55 0.061 0.073 0.455 0.588) ; 7
    (56 0.079 0.079 0.545 0.703) ; 8
    (57 0.073 0.085 0.558 0.715) ; 9
    (48 0.073 0.073 0.594 0.739) ; 0

    ;; Standard Road Sign Punctuation
    (45 0.080 0.080 0.380 0.540) ; -
    (46 0.060 0.060 0.170 0.290) ; .
    (47 0.060 0.060 0.420 0.540) ; /
    (58 0.060 0.060 0.170 0.290) ; :
    (44 0.060 0.060 0.180 0.300) ; ,
    (40 0.060 0.060 0.260 0.380) ; (
    (41 0.060 0.060 0.260 0.380) ; )
    (38 0.060 0.060 0.580 0.700) ; &
    (43 0.070 0.070 0.460 0.600) ; +
  )
)

;; ============================================================================
;; 1B. COMPLETE NORMAL LETTERINGS TABLE (Transport Heavy - ATJ 2E / ATJ 2A pp. 98-100)
;;     Built on JKR's 1/165 master unit grid from official Transport Heavy tile
;;     widths, with all ATJ 2A pp. 98-100 sample constants (Sepang, km, 23) exact!
;; ============================================================================

(setq *atj:normal-table*
  '(
    ;; Upper Case A-Z (Transport Heavy Normal)
    (65 0.061 0.061 0.891 1.012) ; A (5.68 sw)
    (66 0.145 0.097 0.800 1.042) ; B (5.84 sw)
    (67 0.085 0.073 0.921 1.079) ; C (6.04 sw)
    (68 0.145 0.085 0.842 1.073) ; D (6.00 sw)
    (69 0.139 0.079 0.752 0.970) ; E (5.44 sw)
    (70 0.139 0.061 0.667 0.867) ; F (4.84 sw)
    (71 0.085 0.127 0.903 1.115) ; G (6.24 sw)
    (72 0.145 0.145 0.842 1.133) ; H (6.36 sw)
    (73 0.145 0.145 0.230 0.521) ; I (2.92 sw)
    (74 0.048 0.139 0.491 0.679) ; J (3.80 sw)
    (75 0.145 0.061 0.782 0.988) ; K (5.52 sw)
    (76 0.145 0.061 0.636 0.842) ; L (4.72 sw)
    (77 0.145 0.145 1.036 1.327) ; M (7.44 sw)
    (78 0.145 0.145 0.909 1.200) ; N (6.72 sw)
    (79 0.079 0.079 0.970 1.127) ; O (6.32 sw)
    (80 0.139 0.061 0.758 0.958) ; P (5.36 sw)
    (81 0.079 0.079 0.994 1.152) ; Q (6.44 sw)
    (82 0.139 0.061 0.855 1.055) ; R (5.92 sw)
    (83 0.073 0.091 0.878 1.042) ; S (Exact ATJ 2A Page 98: WS=1.042, k1=0.073)
    (84 0.048 0.048 0.745 0.842) ; T (4.72 sw)
    (85 0.145 0.145 0.830 1.121) ; U (6.28 sw)
    (86 0.061 0.061 0.830 0.952) ; V (5.32 sw)
    (87 0.061 0.061 1.255 1.376) ; W (7.72 sw)
    (88 0.073 0.073 0.782 0.927) ; X (5.20 sw)
    (89 0.067 0.067 0.782 0.915) ; Y (5.12 sw)
    (90 0.073 0.073 0.703 0.848) ; Z (4.76 sw)

    ;; Lower Case a-z (Transport Heavy Normal)
    (97  0.061 0.079 0.654 0.794) ; a (Exact ATJ 2A Page 98: Wa=0.794)
    (98  0.109 0.073 0.618 0.800) ; b (4.48 sw)
    (99  0.067 0.067 0.630 0.764) ; c (4.28 sw)
    (100 0.073 0.115 0.661 0.848) ; d (4.76 sw)
    (101 0.061 0.079 0.660 0.800) ; e (Exact ATJ 2A Page 98: We=0.800)
    (102 0.048 0.036 0.479 0.564) ; f (3.16 sw)
    (103 0.073 0.115 0.642 0.830) ; g (Exact ATJ 2A Page 98: Wg=0.830, k2=0.115)
    (104 0.109 0.109 0.630 0.848) ; h (4.76 sw)
    (105 0.097 0.097 0.200 0.394) ; i (2.20 sw)
    (106 0.036 0.109 0.364 0.509) ; j (2.84 sw)
    (107 0.097 0.036 0.673 0.806) ; k (Exact ATJ 2A Page 99: Wk=0.806, k1=0.097)
    (108 0.109 0.036 0.303 0.448) ; l (2.52 sw)
    (109 0.115 0.115 1.000 1.230) ; m (Exact ATJ 2A Page 99: Wm=1.230, k2=0.115)
    (110 0.115 0.115 0.612 0.842) ; n (Exact ATJ 2A Page 98: Wn=0.842)
    (111 0.067 0.067 0.685 0.818) ; o (4.60 sw)
    (112 0.109 0.061 0.691 0.861) ; p (Exact ATJ 2A Page 98: Wp=0.861)
    (113 0.061 0.109 0.691 0.861) ; q (4.80 sw)
    (114 0.109 0.061 0.618 0.788) ; r (4.40 sw)
    (115 0.061 0.061 0.594 0.715) ; s (4.00 sw)
    (116 0.048 0.036 0.515 0.600) ; t (3.36 sw)
    (117 0.115 0.109 0.630 0.855) ; u (4.80 sw)
    (118 0.061 0.061 0.642 0.764) ; v (4.28 sw)
    (119 0.061 0.061 1.018 1.139) ; w (6.40 sw)
    (120 0.061 0.061 0.667 0.788) ; x (4.40 sw)
    (121 0.061 0.055 0.642 0.758) ; y (4.24 sw)
    (122 0.061 0.061 0.545 0.667) ; z (3.72 sw)

    ;; Normal Numerals 1-9, 0 (Transport Heavy Normal - ATJ 2A Page 100 exact!)
    (49 0.073 0.145 0.364 0.582) ; 1 (3.36 sw)
    (50 0.036 0.109 0.703 0.848) ; 2 (Exact ATJ 2A Page 100: W2=0.848, k1=0.036)
    (51 0.073 0.121 0.739 0.933) ; 3 (Exact ATJ 2A Page 100: W3=0.933, k2=0.121)
    (52 0.048 0.103 0.800 0.952) ; 4 (5.52 sw)
    (53 0.085 0.103 0.709 0.897) ; 5 (5.20 sw)
    (54 0.085 0.109 0.697 0.891) ; 6 (5.16 sw)
    (55 0.067 0.079 0.594 0.739) ; 7 (4.28 sw)
    (56 0.091 0.091 0.770 0.952) ; 8 (5.52 sw)
    (57 0.085 0.103 0.703 0.891) ; 9 (5.16 sw)
    (48 0.085 0.085 0.830 1.000) ; 0 (5.80 sw)

    ;; Standard Road Sign Punctuation (Normal)
    (45 0.091 0.091 0.485 0.667) ; -
    (46 0.073 0.073 0.212 0.358) ; .
    (47 0.073 0.073 0.515 0.661) ; /
    (58 0.073 0.073 0.212 0.358) ; :
    (44 0.073 0.073 0.224 0.370) ; ,
    (40 0.073 0.073 0.321 0.467) ; (
    (41 0.073 0.073 0.321 0.467) ; )
    (38 0.073 0.073 0.739 0.885) ; &
    (43 0.085 0.085 0.576 0.745) ; +
  )
)

;; ============================================================================
;; 2. COLOR PALETTE & 16 OFFICIAL JKR ATJ 2A/2B SIGN PRESETS
;; ============================================================================

(defun atj:color-def (key)
  (cond
    ((= key "BLUE")   (cons 5   19096))    ; RGB(0, 74, 152)    JKR Highway Blue
    ((= key "MBLUE")  (cons 5   255))      ; RGB(0, 0, 255)     JKR Appendix 2 Mosaic Specimen Blue
    ((= key "GREEN")  (cons 3   31293))    ; RGB(0, 122, 61)    LLM/JKR Green
    ((= key "RED")    (cons 1   13374487)) ; RGB(204, 20, 23)   JKR Red
    ((= key "YELLOW") (cons 2   16763904)) ; RGB(255, 204, 0)   JKR Yellow
    ((= key "BROWN")  (cons 34  7224086))  ; RGB(110, 59, 22)   JKR Heritage Brown
    ((= key "WHITE")  (cons 7   16448250)) ; RGB(250, 250, 250) White
    ((= key "BLACK")  (cons 250 1315860))  ; RGB(20, 20, 20)    Black
    (t                (cons 7   16448250))
  )
)

(setq *atj:presets*
  '(
    ("GUIDE_BLUE"   "JKR Guide / Destination (White on Blue - Normal)"     "NORMAL" "BLUE"   "WHITE"  "WHITE"  "TITLE" 0.75 "AUTO8"   "ATJ 2B Guide | Normal | HIP")
    ("STREET_NAME"  "Local Street Name (Yellow on Blue - Normal)"          "NORMAL" "BLUE"   "YELLOW" "WHITE"  "UPPER" 0.75 "AUTO8"   "ATJ 2B 1C.3.1 | Normal | HIP")
    ("LLM_GREEN"    "LLM Expressway Guide (White on Green - Normal)"       "NORMAL" "GREEN"  "WHITE"  "WHITE"  "TITLE" 0.75 "AUTO8"   "LLM T1/07 | Normal | HIP")
    ("RM5_MAND"     "RM 5-7 Mandatory Board (White on Blue - Narrow)"      "NARROW" "BLUE"   "WHITE"  "WHITE"  "UPPER" 0.75 "FIXED40" "ATJ 2A RM 5-7 | Ccrige Narrow | HIP")
    ("WD46_AWAS"    "WD 46 AWAS Hazard Board (White on Red - Narrow)"      "NARROW" "RED"    "WHITE"  "WHITE"  "UPPER" 0.80 "AUTO8"   "ATJ 2A WD 46 | Ccrige Narrow | HIP")
    ("WD49_WARN"    "WD 49-50 Peringatan Warning (Black on Yellow - Nar)"  "NARROW" "YELLOW" "BLACK"  "BLACK"  "UPPER" 0.75 "AUTO8"   "ATJ 2A WD 49-50 | Ccrige Narrow | HIP")
    ("WD51_CAM"     "WD 51 Camera Zone (Black on Yellow - Narrow)"         "NARROW" "YELLOW" "BLACK"  "BLACK"  "UPPER" 1.00 "PCT2"    "ATJ 2A WD 51 | Ccrige Narrow | HIP")
    ("INFO_1_SVC"   "Info 1: General Services (White on Blue - Normal)"    "NORMAL" "BLUE"   "WHITE"  "WHITE"  "TITLE" 0.75 "AUTO8"   "ATJ 2B T2.4 #1 | Normal | HIP")
    ("INFO_2_REC"   "Info 2: Recreational/Heritage (White on Brown)"       "NORMAL" "BROWN"  "WHITE"  "WHITE"  "TITLE" 0.75 "AUTO8"   "ATJ 2B T2.4 #2 | Normal | HIP")
    ("INFO_3_HSG"   "Info 3: Housing Estate / Taman (Blue on White)"       "NORMAL" "WHITE"  "BLUE"   "BLUE"   "TITLE" 0.75 "AUTO8"   "ATJ 2B T2.4 #3 | Normal | HIP")
    ("INFO_4_RIV"   "Info 4: River Name / Sungai (Green on White)"         "NORMAL" "WHITE"  "GREEN"  "GREEN"  "TITLE" 0.75 "AUTO8"   "ATJ 2B T2.4 #4 | Normal | HIP")
    ("INFO_5_TWN"   "Info 5: Town / Village Name (Black on White)"         "NORMAL" "WHITE"  "BLACK"  "BLACK"  "TITLE" 0.75 "AUTO8"   "ATJ 2B T2.4 #5 | Normal | HIP")
    ("INFO_6_GOV"   "Info 6: Government Building (Yellow on Green)"        "NORMAL" "GREEN"  "YELLOW" "YELLOW" "UPPER" 0.75 "AUTO8"   "ATJ 2B T2.4 #6 | Normal | HIP")
    ("INFO_7_PRM"   "Info 7: Govt Related / KLIA (Green on White)"         "NORMAL" "WHITE"  "GREEN"  "GREEN"  "UPPER" 0.75 "AUTO8"   "ATJ 2B T2.4 #7 | Normal | HIP")
    ("INFO_8_MSG"   "Info 8: Advice Message (Black on Yellow - Normal)"    "NORMAL" "YELLOW" "BLACK"  "BLACK"  "UPPER" 0.75 "AUTO8"   "ATJ 2B T2.4 #8 | Normal | HIP")
    ("INFO_9_WRN"   "Info 9: Extreme Hazard Warning (White on Red)"        "NORMAL" "RED"    "WHITE"  "WHITE"  "UPPER" 0.75 "AUTO8"   "ATJ 2B T2.4 #9 | Normal | HIP")
  )
)

(defun atj:get-preset (pid / p)
  (setq p (assoc (strcase pid) *atj:presets*))
  (if p p (car *atj:presets*))
)

;; ============================================================================
;; 3. SPEED-BASED LETTER HEIGHT & APPENDIX C FORMULA (ATJ 2B Table 2.3 & App C)
;; ============================================================================

(defun atj:get-speed-height (speedBand cway presetId / sp multi)
  (setq sp    (strcase (if speedBand speedBand "80"))
        multi (= (strcase (if cway cway "SINGLE")) "MULTI"))
  (cond
    ((= (strcase (if presetId presetId "")) "WD51_CAM")
     (cond ((or (= sp "60") (= sp "<=60")) 150.0)
           ((or (= sp "80") (= sp "60-80")) 200.0)
           (t 250.0)))
    ((or (= sp "60") (= sp "<=60"))  (if multi 200.0 150.0))
    ((or (= sp "80") (= sp "60-80")) (if multi 250.0 200.0))
    ((or (= sp "90") (= sp "80-90")) (if multi 300.0 250.0))
    (t (if (and multi (= (strcase (if presetId presetId "")) "RM5_MAND")) 450.0 400.0))
  )
)

(defun atj:calc-appendix-c (speedKmh tSec sDist dRead / vMs)
  (setq vMs (/ (float speedKmh) 3.6))
  (/ (+ (* 2.0 tSec vMs) (* 5.7 sDist)) (* 0.04 dRead))
)

;; ============================================================================
;; 4. CHARACTER METRICS & EXACT JKR MOSAIC FORMULAE (ATJ 2A PAGES 97-100)
;; ============================================================================

;; Returns (k1 k2 w1 W) for ASCII code in fontMode ("NARROW" or "NORMAL")
(defun atj:char-metrics (code fontMode / rec)
  (if (= (strcase (if fontMode fontMode "NARROW")) "NORMAL")
    (progn
      (setq rec (assoc code *atj:normal-table*))
      (if rec (cdr rec) '(0.073 0.073 0.654 0.800))
    )
    (progn
      (setq rec (assoc code *atj:narrow-table*))
      (if rec (cdr rec) '(0.061 0.061 0.500 0.622))
    )
  )
)

(defun atj:clean-str (str / s)
  (setq s (if str (vl-string-trim " \t\r\n" str) ""))
  (while (vl-string-search "  " s)
    (setq s (vl-string-subst " " "  " s))
  )
  s
)

(defun atj:split-str (str delim / pos out)
  (setq out nil)
  (if (and str (/= str ""))
    (progn
      (while (setq pos (vl-string-search delim str))
        (setq out (cons (substr str 1 pos) out)
              str (substr str (+ pos (strlen delim) 1)))
      )
      (setq out (cons str out))
      (reverse out)
    )
  )
)

(defun atj:format-casing (str caseMode / words out w lw)
  (setq str (atj:clean-str str))
  (cond
    ((= str "") "")
    ((= (strcase caseMode) "UPPER") (strcase str))
    ((= (strcase caseMode) "TITLE")
     (setq words (atj:split-str str " ") out "")
     (foreach w words
       (setq lw (strcase w T))
       (setq w
         (cond
           ((member lw '("km" "m" "km/j")) lw)
           ((> (strlen lw) 1) (strcat (strcase (substr lw 1 1)) (substr lw 2)))
           (t (strcase lw))
         )
       )
       (setq out (if (= out "") w (strcat out " " w)))
     )
     out)
    (t str)
  )
)

;; Exact ATJ 2A Word Length Formula (pp. 97-100):
;;   L = { SW - (k1_first + k2_last) } * H
(defun atj:calc-single-word-len (word H fontMode / n i code m sumW k1First k2Last)
  (setq n (strlen word))
  (if (= n 0)
    0.0
    (progn
      (setq sumW 0.0 i 1)
      (while (<= i n)
        (setq code (ascii (substr word i 1))
              m    (atj:char-metrics code fontMode)
              sumW (+ sumW (nth 3 m)))
        (if (= i 1) (setq k1First (nth 0 m)))
        (if (= i n) (setq k2Last  (nth 1 m)))
        (setq i (1+ i))
      )
      (* (- sumW (+ k1First k2Last)) (float H))
    )
  )
)

;; Multi-word line length (inter-word gap = 1.0 * H)
(defun atj:calc-line-len (line H fontMode / words total w)
  (setq line (atj:clean-str line))
  (if (= line "")
    0.0
    (progn
      (setq words (atj:split-str line " ") total 0.0)
      (foreach w words
        (if (> total 0.0) (setq total (+ total (float H))))
        (setq total (+ total (atj:calc-single-word-len w H fontMode)))
      )
      total
    )
  )
)

;; Mosaic Height Formula (ATJ 2A pp. 97-100):
;;   Hu = 0.085 H, Hb = 0.364 H, Hm = Hu + H + Hb = 1.449 H
(defun atj:calc-mosaic-height (H)
  (* 1.449 (float H))
)

;; General ceiling to step (floating-point safe: 456 -> 460, 455 -> 455, 962.25 -> 965)
(defun atj:ceil-to (val step / q iq)
  (if (<= (float val) 0.0)
    0.0
    (progn
      (setq q  (/ (- (float val) 1e-7) (float step))
            iq (fix q))
      (* (if (> q iq) (1+ iq) iq) (float step))
    )
  )
)

;; Official JKR "say ___ mm" 5mm rounding (Pages 97-100: 962.25->965, 1245.3->1250, 456->460, 406->410, 362.3->365)
(defun atj:say-5mm (val)
  (atj:ceil-to val 5.0)
)

;; ============================================================================
;; 5. ZERO-TTF SOLID-FILLED JKR VECTOR LETTER BLOCK ENGINE (ATJ2_C_* / ATJ2_N_*)
;;    Each block's origin (0,0,0) is (Mosaic Tile Left Edge = 0, Baseline = 0).
;;    Inside the block, the solid-filled JKR glyph occupies X = [k1 .. k1+w1].
;; ============================================================================

(defun atj:glyph-block-name (code fontMode / pfx ch)
  (setq pfx (if (= (strcase fontMode) "NORMAL") "ATJ2_N_" "ATJ2_C_")
        ch  (chr code))
  (cond
    ((and (>= code 65) (<= code 90))  (strcat pfx "U" ch))
    ((and (>= code 97) (<= code 122)) (strcat pfx "L" (strcase ch)))
    ((and (>= code 48) (<= code 57))  (strcat pfx "D" ch))
    ((= code 45) (strcat pfx "DASH"))
    ((= code 46) (strcat pfx "DOT"))
    ((= code 47) (strcat pfx "SLASH"))
    ((= code 58) (strcat pfx "COLON"))
    ((= code 44) (strcat pfx "COMMA"))
    ((= code 40) (strcat pfx "LPAR"))
    ((= code 41) (strcat pfx "RPAR"))
    ((= code 38) (strcat pfx "AMP"))
    ((= code 43) (strcat pfx "PLUS"))
    (t           (strcat pfx "UNK_" (itoa code)))
  )
)

;; Emits all SOLID trapezoid fills + closed LWPOLYLINE outlines for ASCII code
(defun atj:emit-jkr-solid-glyph (code k1 w1 / gRec loops quads q lp elist pt)
  (setq gRec (if (boundp '*atj:jkr-glyphs*) (assoc code *atj:jkr-glyphs*) nil))
  (if gRec
    (progn
      (setq loops (nth 1 gRec)
            quads (nth 2 gRec))
      ;; 1. Solid interior trapezoid strips (native DXF SOLID, BYBLOCK color, 100% transparent holes!)
      (foreach q quads
        (entmake
          (list
            '(0 . "SOLID")
            '(100 . "AcDbEntity")
            '(8 . "0")
            '(62 . 0) ; BYBLOCK
            '(100 . "AcDbTrace")
            (list 10 (+ k1 (* (nth 0 q) w1)) (float (nth 1 q)) 0.0)
            (list 11 (+ k1 (* (nth 2 q) w1)) (float (nth 3 q)) 0.0)
            (list 12 (+ k1 (* (nth 4 q) w1)) (float (nth 5 q)) 0.0)
            (list 13 (+ k1 (* (nth 6 q) w1)) (float (nth 7 q)) 0.0)
          )
        )
      )
      ;; 2. Crisp closed zero-width LWPOLYLINE perimeter & counter outlines (for CNC/wireframe clarity)
      (foreach lp loops
        (setq elist
          (list
            '(0 . "LWPOLYLINE")
            '(100 . "AcDbEntity")
            '(8 . "0")
            '(62 . 0) ; BYBLOCK
            '(100 . "AcDbPolyline")
            (cons 90 (length lp))
            '(70 . 1)
            '(43 . 0.0)
          )
        )
        (foreach pt lp
          (setq elist (append elist (list (list 10 (+ k1 (* (car pt) w1)) (float (cadr pt))))))
        )
        (entmake elist)
      )
    )
    ;; Minimal rectangular fallback if an unknown ASCII char is typed
    (entmake
      (list
        '(0 . "SOLID") '(100 . "AcDbEntity") '(8 . "0") '(62 . 0) '(100 . "AcDbTrace")
        (list 10 k1 0.0 0.0) (list 11 (+ k1 w1) 0.0 0.0)
        (list 12 k1 0.75 0.0) (list 13 (+ k1 w1) 0.75 0.0)
      )
    )
  )
)

;; Ensures solid-filled JKR vector block exists in current DWG; returns block name
(defun atj:ensure-glyph-block (code fontMode / bname m k1 w1)
  (setq bname (atj:glyph-block-name code fontMode))
  (if (not (tblsearch "BLOCK" bname))
    (progn
      (setq m  (atj:char-metrics code fontMode)
            k1 (float (nth 0 m))
            w1 (float (nth 2 m)))
      (entmake (list '(0 . "BLOCK") (cons 2 bname) '(70 . 0) '(10 0.0 0.0 0.0)))
      (atj:emit-jkr-solid-glyph code k1 w1)
      (entmake '((0 . "ENDBLK")))
    )
  )
  bname
)

;; ============================================================================
;; 6. LAYER & XDATA HELPERS
;; ============================================================================

(defun atj:ensure-layer (layName aci)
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

(defun atj:set-ent-layer-color (ent layName colPair / ed cleanEd)
  (if (and ent (setq ed (entget ent)))
    (progn
      (setq cleanEd (vl-remove-if '(lambda (pair) (member (car pair) '(8 62 420))) ed))
      (entmod (append cleanEd (list (cons 8 layName) (cons 62 (car colPair)) (cons 420 (cdr colPair)))))
    )
  )
)

(defun atj:attach-xdata (ent payloadList / ed xd s)
  (if (and ent (setq ed (entget ent)))
    (progn
      (setq xd (list "JRK_ATJ_SIGN"))
      (foreach s payloadList
        (setq xd (append xd (list (cons 1000 (if s s "")))))
      )
      (entmod (append ed (list (list -3 xd))))
    )
  )
)

(defun atj:read-xdata (ent / ed xd app)
  (if (and ent (setq ed (entget ent '("JRK_ATJ_SIGN"))))
    (if (setq xd (cdr (assoc -3 ed)))
      (if (setq app (assoc "JRK_ATJ_SIGN" xd))
        (mapcar 'cdr (cdr app))
      )
    )
  )
)

(defun atj:new-sign-id ()
  (strcat "SIGN_" (rtos (getvar "DATE") 2 8) "_" (itoa (rem (fix (* 100000.0 (getvar "TDUSRTIMER"))) 99999)))
)

(defun atj:delete-sign-by-tag (tagId / ss i ent xd)
  (if (and tagId (/= tagId ""))
    (if (setq ss (ssget "_X" (list (list -3 '("JRK_ATJ_SIGN")))))
      (progn
        (setq i 0)
        (while (< i (sslength ss))
          (setq ent (ssname ss i)
                xd  (atj:read-xdata ent))
          (if (and xd (= (car xd) tagId))
            (entdel ent)
          )
          (setq i (1+ i))
        )
      )
    )
  )
)

(defun atj:find-sign-outer (tagId / ss i ent xd found)
  (setq found nil)
  (if (and tagId (/= tagId ""))
    (if (setq ss (ssget "_X" (list (list -3 '("JRK_ATJ_SIGN")))))
      (progn
        (setq i 0)
        (while (and (null found) (< i (sslength ss)))
          (setq ent (ssname ss i)
                xd  (atj:read-xdata ent))
          (if (and xd (= (car xd) tagId) (= (cadr xd) "OUTER"))
            (setq found ent)
          )
          (setq i (1+ i))
        )
      )
    )
  )
  found
)

(defun atj:poly-bbox (ent / ed xs ys p)
  (if (and ent (setq ed (entget ent)) (= (cdr (assoc 0 ed)) "LWPOLYLINE"))
    (progn
      (setq xs nil ys nil)
      (foreach p ed
        (if (= (car p) 10)
          (setq xs (cons (cadr p) xs)
                ys (cons (caddr p) ys))
        )
      )
      (if (and xs ys)
        (list (list (apply 'min xs) (apply 'min ys))
              (list (apply 'max xs) (apply 'max ys)))
      )
    )
  )
)

;; Helper: Draws a single JKR Mosaic Tile [tx0..tx1] x [ty0..ty1]
;; mode: "BLUE" (solid blue tile + black frame, matching ATJ 2A pp. 92-98) or T (wireframe outline)
(defun atj:draw-mosaic-tile (tx0 ty0 tx1 ty1 mode tagId / bCol fCol sEnt bEnt out)
  (setq out nil)
  (atj:ensure-layer "ATJ-MOSAIC" 8)
  (if (= mode "BLUE")
    (progn
      (setq bCol (atj:color-def "BLUE")
            fCol (atj:color-def "BLACK"))
      (if (entmake
            (list '(0 . "SOLID") '(100 . "AcDbEntity") '(8 . "ATJ-MOSAIC")
                  (cons 62 (car bCol)) (cons 420 (cdr bCol)) '(100 . "AcDbTrace")
                  (list 10 (float tx0) (float ty0) 0.0)
                  (list 11 (float tx1) (float ty0) 0.0)
                  (list 12 (float tx0) (float ty1) 0.0)
                  (list 13 (float tx1) (float ty1) 0.0)))
        (progn
          (setq sEnt (entlast) out (cons sEnt out))
          (if tagId (atj:attach-xdata sEnt (list tagId "MOSAIC_BG")))
          (vl-catch-all-apply '(lambda () (command "_.DRAWORDER" sEnt "" "_B")))
        )
      )
    )
  )
  (if (entmake
        (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") '(8 . "ATJ-MOSAIC")
              (cons 62 (if (= mode "BLUE") 7 8))
              '(100 . "AcDbPolyline") '(90 . 4) '(70 . 1)
              (list 10 (float tx0) (float ty0))
              (list 10 (float tx1) (float ty0))
              (list 10 (float tx1) (float ty1))
              (list 10 (float tx0) (float ty1))))
    (progn
      (setq bEnt (entlast) out (cons bEnt out))
      (if tagId (atj:attach-xdata bEnt (list tagId "MOSAIC")))
    )
  )
  out
)

;; ============================================================================
;; 7. EXACT JKR MOSAIC-TILE WORD & LINE PLACER (Stepping by W_i * H)
;;    drawMosaic: nil (none), T (per-character wireframe tiles trimmed at ends),
;;                "BLUE" (solid JKR blue per-character tiles trimmed at ends),
;;                "FULLBLUE" (untrimmed full W_i*H blue tiles for ATJGLYPHS!)
;; ============================================================================

(defun atj:place-vector-line (line basePt H fontMode colorKey layName drawMosaic tagId
                              / clean words totalLen curX baseY w n i code m1 m
                                tileX tx0 tx1 mBoxY1 mBoxY2 bname colPair insEnt ents tEnts fullTiles)
  (setq clean     (atj:clean-str line)
        ents      nil
        fullTiles (= drawMosaic "FULLBLUE"))
  (if (= clean "")
    (cons 0.0 nil)
    (progn
      (atj:ensure-layer layName 7)
      (setq colPair  (atj:color-def colorKey)
            totalLen (atj:calc-line-len clean H fontMode)
            curX     (float (car basePt))
            baseY    (float (cadr basePt))
            mBoxY1   (- baseY (* 0.364 (float H))) ; -Hb
            mBoxY2   (+ baseY (* 1.085 (float H))) ; H + Hu
            words    (atj:split-str clean " "))

      (foreach w words
        (setq n (strlen w))
        (if (> n 0)
          (progn
            (setq m1    (atj:char-metrics (ascii (substr w 1 1)) fontMode)
                  ;; In FULLBLUE specimen mode, start at curX (untrimmed); in word mode, trim k1_first!
                  tileX (if fullTiles curX (- curX (* (nth 0 m1) (float H))))
                  i     1)
            (while (<= i n)
              (setq code  (ascii (substr w i 1))
                    m     (atj:char-metrics code fontMode)
                    bname (atj:ensure-glyph-block code fontMode))

              ;; Optional per-character JKR Mosaic Tile (drawn BEFORE glyph so SOLID tile sits behind!)
              (if drawMosaic
                (progn
                  (setq tx0 (if (and (not fullTiles) (= i 1))
                              (+ tileX (* (nth 0 m) (float H)))
                              tileX)
                        tx1 (if (and (not fullTiles) (= i n))
                              (+ tileX (* (- (nth 3 m) (nth 1 m)) (float H)))
                              (+ tileX (* (nth 3 m) (float H))))
                        tEnts (atj:draw-mosaic-tile
                                tx0 mBoxY1 tx1 mBoxY2
                                (if (or (= drawMosaic "BLUE") fullTiles) "BLUE" T)
                                tagId)
                        ents  (append tEnts ents))
                )
              )

              ;; Place solid-filled JKR character block at exact tile origin (tileX, baseY)
              (if (entmake
                    (list
                      '(0 . "INSERT")
                      '(100 . "AcDbEntity")
                      (cons 8 layName)
                      (cons 62 (car colPair))
                      (cons 420 (cdr colPair))
                      '(100 . "AcDbBlockReference")
                      (cons 2 bname)
                      (list 10 tileX baseY 0.0)
                      (cons 41 (float H))
                      (cons 42 (float H))
                      (cons 43 (float H))
                      '(50 . 0.0)
                    )
                  )
                (progn
                  (setq insEnt (entlast)
                        ents   (cons insEnt ents))
                  (if tagId (atj:attach-xdata insEnt (list tagId "GLYPH")))
                )
              )

              ;; Exact JKR ATJ 2A Mosaic Tile Stepping: advance by W_i * H
              (setq tileX (+ tileX (* (nth 3 m) (float H)))
                    i     (1+ i))
            )
            ;; Advance curX to exact trimmed word end + 1.0*H inter-word gap
            (setq curX (+ (if fullTiles
                            tileX
                            (- tileX (* (nth 1 m) (float H))))
                          (if fullTiles (* 0.35 (float H)) (float H))))
          )
        )
      )
      (cons totalLen ents)
    )
  )
)

;; ============================================================================
;; 8. OFFICIAL JKR PAGES 97-100 STEP-BY-STEP CALCULATION & DETAIL SHEET DRAFTER
;; ============================================================================

;; Builds official JKR step-by-step calculation lines for a word/number (ATJ 2A pp. 97-100)
;; Returns association list with "LINES" (list of strings), "L", "LSAY", "HM", "HMSAY", "SW", "K1", "K2"
(defun atj:format-jkr-calc (word H fontMode / clean n i ch code m wTerms tStr sumW k1 k2 cFirst cLast
                                              netFactor exactL sayL Hu Hb exactHm sayHm fLabel swJoin lines)
  (setq clean (atj:clean-str word))
  ;; Strip internal spaces if single-word formula requested; for multi-word, sum each word + 1.0H space
  (if (= clean "") (setq clean "TAMPIN"))
  (setq fLabel (if (= (strcase fontMode) "NORMAL") "NORMAL" "NARROW")
        n      (strlen clean)
        wTerms nil
        sumW   0.0
        i      1)
  (while (<= i n)
    (setq ch (substr clean i 1))
    (if (= ch " ")
      (setq wTerms (append wTerms (list "1.000"))
            sumW   (+ sumW 1.000))
      (progn
        (setq code   (ascii ch)
              m      (atj:char-metrics code fontMode)
              wTerms (append wTerms (list (rtos (nth 3 m) 2 3)))
              sumW   (+ sumW (nth 3 m)))
        (if (= i 1) (setq k1 (nth 0 m) cFirst ch))
        (if (= i n) (setq k2 (nth 1 m) cLast  ch))
      )
    )
    (setq i (1+ i))
  )
  (if (null k1) (setq k1 0.0 cFirst ""))
  (if (null k2) (setq k2 0.0 cLast  ""))

  (setq swJoin "" i 0)
  (foreach tStr wTerms
    (setq swJoin (if (= swJoin "") tStr (strcat swJoin " + " tStr)))
  )

  (setq netFactor (- sumW (+ k1 k2))
        exactL    (* netFactor (float H))
        sayL      (atj:say-5mm exactL)
        Hu        (* 0.085 (float H))
        Hb        (* 0.364 (float H))
        exactHm   (+ Hu (float H) Hb)
        sayHm     (atj:say-5mm exactHm))

  (setq lines
    (list
      (strcat "LETTER TYPE - " fLabel)
      (strcat "HEIGHT OF LETTER : H = " (rtos H 2 0) " mm")
      ""
      "The above calculation is as follows:-"
      "From formulae:-"
      "L = { SW - (k1 + k2) } H"
      (strcat "  k1 = Constant for first character '" cFirst "' = " (rtos k1 2 3))
      (strcat "  k2 = Constant for last character  '" cLast  "' = " (rtos k2 2 3))
      (strcat "  L  = { (" swJoin ") - (" (rtos k1 2 3) " + " (rtos k2 2 3) ") } x " (rtos H 2 0))
      (strcat "     = { (" (rtos sumW 2 3) ") - (" (rtos (+ k1 k2) 2 3) ") } x " (rtos H 2 0))
      (strcat "     = " (rtos netFactor 2 3) " x " (rtos H 2 0))
      (strcat "     = " (rtos exactL 2 2) "   say " (rtos sayL 2 0) " mm")
      ""
      "To calculate height of mosaic ( Hm ) :-"
      (strcat "  Hu = 0.085 H = " (rtos Hu 2 2) " mm")
      (strcat "  Hb = 0.364 H = " (rtos Hb 2 2) " mm")
      "  Hm = Hu + H + Hb"
      (strcat "     = 0.085 (" (rtos H 2 0) ") + " (rtos H 2 0) " + 0.364 (" (rtos H 2 0) ")")
      (strcat "     = " (rtos exactHm 2 1) "   say " (rtos sayHm 2 0) " mm")
    )
  )
  (list (cons "LINES" lines)
        (cons "L"     exactL)
        (cons "LSAY"  sayL)
        (cons "HM"    exactHm)
        (cons "HMSAY" sayHm)
        (cons "SW"    sumW)
        (cons "K1"    k1)
        (cons "K2"    k2))
)

;; Drafts the complete JKR ATJ 2A Page 97 / Page 98 Mosaic Calculation & Tile Detail Sheet in CAD!
(defun atj:draw-jkr-calc-sheet (pt0 word H fontMode / clean calc lines s code1 m1 k1 k2 w1 W
                                                      x0 y0 tileX tileY tx0 ty0 tx1 ty1
                                                      lx0 lx1 ly0 ly1 bname mtStr mkDim)
  (setq clean (atj:clean-str word))
  (if (= clean "") (setq clean "TAMPIN"))
  (setq calc  (atj:format-jkr-calc clean H fontMode)
        lines (cdr (assoc "LINES" calc))
        code1 (ascii (substr clean 1 1))
        m1    (atj:char-metrics code1 fontMode)
        k1    (nth 0 m1) k2 (nth 1 m1) w1 (nth 2 m1) W (nth 3 m1)
        x0    (float (car pt0))
        y0    (float (cadr pt0)))

  (atj:ensure-layer "ATJ-SIGN-TEXT" 7)
  (atj:ensure-layer "ATJ-SIGN-SPEC" 2)
  (atj:ensure-layer "ATJ-MOSAIC"    8)

  ;; Helper: places a clean linear Rotated Dimension with exact JKR symbolic label (or value)
  (defun mkDim (p1 p2 dPt rot labelTxt)
    (entmake
      (list '(0 . "DIMENSION") '(100 . "AcDbEntity") '(8 . "ATJ-SIGN-SPEC")
            '(100 . "AcDbDimension") '(210 0.0 0.0 1.0)
            (cons 3 (getvar "DIMSTYLE"))
            (list 10 (float (car dPt)) (float (cadr dPt)) 0.0)
            '(70 . 32)
            (cons 1 labelTxt)
            '(100 . "AcDbAlignedDimension")
            (list 13 (float (car p1)) (float (cadr p1)) 0.0)
            (list 14 (float (car p2)) (float (cadr p2)) 0.0)
            (cons 50 (float rot))
            '(100 . "AcDbRotatedDimension")))
  )

  ;; 1. Top Row: Assembled Word inside JKR Blue Mosaic Tiles (with L and Hm dimensions!)
  (atj:place-vector-line clean (list x0 y0) H fontMode "WHITE" "ATJ-SIGN-TEXT" "BLUE" nil)
  (mkDim (list x0 (+ y0 (* 1.085 H)))
         (list (+ x0 (cdr (assoc "L" calc))) (+ y0 (* 1.085 H)))
         (list (+ x0 (* 0.5 (cdr (assoc "L" calc)))) (+ y0 (* 1.45 H)))
         0.0
         (strcat "L = " (rtos (cdr (assoc "L" calc)) 2 2) " (say " (rtos (cdr (assoc "LSAY" calc)) 2 0) " mm)"))
  (mkDim (list x0 (- y0 (* 0.364 H)))
         (list x0 (+ y0 (* 1.085 H)))
         (list (- x0 (* 0.45 H)) (+ y0 (* 0.36 H)))
         (/ pi 2.0)
         (strcat "Hm = " (rtos (cdr (assoc "HM" calc)) 2 1) " (say " (rtos (cdr (assoc "HMSAY" calc)) 2 0) " mm)"))

  ;; 2. Right Side: Single-Character JKR Dimensioned Mosaic Diagram (W, W1, k1, k2, H, Hu, Hb - like Page 97/98!)
  (setq tileX (+ x0 (max (* 4.0 H) (+ (cdr (assoc "L" calc)) (* 1.8 H))))
        tileY y0
        tx0   tileX
        tx1   (+ tileX (* W H))
        ty0   (- tileY (* 0.364 H))
        ty1   (+ tileY (* 1.085 H))
        lx0   (+ tileX (* k1 H))
        lx1   (+ lx0   (* w1 H))
        ly0   tileY
        ly1   (+ tileY H)
        bname (atj:ensure-glyph-block code1 fontMode))

  (atj:draw-mosaic-tile tx0 ty0 tx1 ty1 "BLUE" nil)
  (entmake
    (list '(0 . "INSERT") '(100 . "AcDbEntity") '(8 . "ATJ-SIGN-TEXT")
          '(62 . 7) '(420 . 16448250) '(100 . "AcDbBlockReference")
          (cons 2 bname) (list 10 tx0 tileY 0.0)
          (cons 41 (float H)) (cons 42 (float H)) (cons 43 (float H)) '(50 . 0.0)))

  ;; JKR Page 97/98 Symbolic + Numeric Dimensions around the First-Letter Mosaic Tile:
  (mkDim (list lx0 ly1) (list lx1 ly1) (list (* 0.5 (+ lx0 lx1)) (+ ty1 (* 0.30 H))) 0.0
         (strcat "W1=" (rtos (* w1 H) 2 1)))
  (mkDim (list tx0 ty1) (list tx1 ty1) (list (* 0.5 (+ tx0 tx1)) (+ ty1 (* 0.62 H))) 0.0
         (strcat "W=" (rtos (* W H) 2 1)))
  (mkDim (list tx0 ty0) (list lx0 ty0) (list (* 0.5 (+ tx0 lx0)) (- ty0 (* 0.32 H))) 0.0
         (strcat "k1=" (rtos (* k1 H) 2 1)))
  (mkDim (list lx1 ty0) (list tx1 ty0) (list (* 0.5 (+ lx1 tx1)) (- ty0 (* 0.32 H))) 0.0
         (strcat "k2=" (rtos (* k2 H) 2 1)))
  (mkDim (list tx0 ly0) (list tx0 ly1) (list (- tx0 (* 0.38 H)) (* 0.5 (+ ly0 ly1))) (/ pi 2.0)
         (strcat "H=" (rtos H 2 0)))
  (mkDim (list tx1 ly1) (list tx1 ty1) (list (+ tx1 (* 0.38 H)) (* 0.5 (+ ly1 ty1))) (/ pi 2.0)
         (strcat "Hu=" (rtos (* 0.085 H) 2 1)))
  (mkDim (list tx1 ty0) (list tx1 ly0) (list (+ tx1 (* 0.38 H)) (* 0.5 (+ ty0 ly0))) (/ pi 2.0)
         (strcat "Hb=" (rtos (* 0.364 H) 2 1)))

  ;; 3. Below Word: Official JKR Step-by-Step Formula & Sample Calculation MTEXT
  (setq mtStr "")
  (foreach s lines
    (setq mtStr (if (= mtStr "") s (strcat mtStr "\\P" s)))
  )
  (entmake
    (list '(0 . "MTEXT") '(100 . "AcDbEntity") '(8 . "ATJ-SIGN-SPEC") '(62 . 7)
          '(100 . "AcDbMText")
          (list 10 x0 (- ty0 (* 0.65 H)) 0.0)
          (cons 40 (max 35.0 (* 0.16 H)))
          '(71 . 1) ; Top Left
          (cons 1 mtStr)))
  calc
)

;; ============================================================================
;; 9. ROUNDED RECTANGLE, ARROW & FULL ATJ SIGNBOARD BUILDER
;; ============================================================================

(defun atj:calc-sign-dims (presetId rawLines H autoCase arrowDir
                           / preset fontMode caseMode gapF lines l cleanL
                             nLines idx lineH lw maxLineW totalTxtH
                             marginX marginY lineGap arrowPad innerW innerH Lmax B C panW panH)
  (setq preset   (atj:get-preset presetId)
        fontMode (nth 2 preset)
        caseMode (if autoCase (nth 6 preset) "KEEP")
        gapF     (nth 7 preset)
        lines    nil)
  (foreach l rawLines
    (setq cleanL (atj:clean-str l))
    (if (/= cleanL "")
      (setq lines (cons (atj:format-casing cleanL caseMode) lines))
    )
  )
  (setq lines (reverse lines))
  (if (null lines) (setq lines '("AWAS")))

  (setq nLines (length lines) maxLineW 0.0 totalTxtH 0.0 idx 0)
  (foreach l lines
    (setq lineH     (if (and (= (strcase presetId) "WD46_AWAS") (> idx 0))
                      (* 0.75 (float H))
                      (float H))
          ;; Use JKR "say 5mm" rounded line length for generous compliant board width
          lw        (atj:say-5mm (atj:calc-line-len l lineH fontMode))
          maxLineW  (max maxLineW lw)
          totalTxtH (+ totalTxtH lineH)
          idx       (1+ idx))
  )
  (setq marginX  (* 0.75 (float H))
        marginY  (* 0.75 (float H))
        lineGap  (* gapF (float H))
        arrowDir (strcase (if arrowDir arrowDir "NONE"))
        arrowPad (if (member arrowDir '("LEFT" "RIGHT")) (* 1.65 (float H)) 0.0)
        innerW   (+ maxLineW arrowPad (* 2.0 marginX))
        innerH   (+ totalTxtH (* (max 0 (1- nLines)) lineGap) (* 2.0 marginY)))
  (if (= arrowDir "UP") (setq innerH (+ innerH (* 1.55 (float H)))))
  (setq Lmax (max innerW innerH)
        B    (max (* 0.015 Lmax) 20.0)
        C    (* 0.5 B)
        panW (atj:ceil-to (+ innerW (* 2.0 (+ B C))) 10.0)
        panH (atj:ceil-to (+ innerH (* 2.0 (+ B C))) 10.0))
  (list panW panH)
)

(defun atj:make-rounded-rect (x0 y0 W H R layName colPair strokeW / x1 y1 b elist)
  (setq R  (max 1.0 (min (float R) (* 0.45 (min (float W) (float H)))))
        x0 (float x0) y0 (float y0)
        x1 (+ x0 (float W)) y1 (+ y0 (float H))
        b  0.41421356)
  (setq elist
    (list
      '(0 . "LWPOLYLINE") '(100 . "AcDbEntity")
      (cons 8 layName) (cons 62 (car colPair)) (cons 420 (cdr colPair))
      '(100 . "AcDbPolyline") '(90 . 8) '(70 . 1) (cons 43 (float strokeW))
      (list 10 (+ x0 R) y0) '(42 . 0.0)
      (list 10 (- x1 R) y0) (cons 42 b)
      (list 10 x1 (+ y0 R)) '(42 . 0.0)
      (list 10 x1 (- y1 R)) (cons 42 b)
      (list 10 (- x1 R) y1) '(42 . 0.0)
      (list 10 (+ x0 R) y1) (cons 42 b)
      (list 10 x0 (- y1 R)) '(42 . 0.0)
      (list 10 x0 (+ y0 R)) (cons 42 b)
    )
  )
  (if (entmake elist) (entlast) nil)
)

(defun atj:make-arrow (cx cy sz dir layName colPair tagId / s pts p elist ent hEnt)
  (setq s (/ (float sz) 2.0))
  (setq pts
    (cond
      ((= (strcase dir) "LEFT")
       (list (list (- cx s) cy)
             (list (- cx (* 0.10 s)) (+ cy (* 0.72 s)))
             (list (+ cx (* 0.25 s)) (+ cy (* 0.72 s)))
             (list (- cx (* 0.30 s)) (+ cy (* 0.22 s)))
             (list (+ cx s) (+ cy (* 0.22 s)))
             (list (+ cx s) (- cy (* 0.22 s)))
             (list (- cx (* 0.30 s)) (- cy (* 0.22 s)))
             (list (+ cx (* 0.25 s)) (- cy (* 0.72 s)))
             (list (- cx (* 0.10 s)) (- cy (* 0.72 s)))))
      ((= (strcase dir) "RIGHT")
       (list (list (+ cx s) cy)
             (list (+ cx (* 0.10 s)) (- cy (* 0.72 s)))
             (list (- cx (* 0.25 s)) (- cy (* 0.72 s)))
             (list (+ cx (* 0.30 s)) (- cy (* 0.22 s)))
             (list (- cx s) (- cy (* 0.22 s)))
             (list (- cx s) (+ cy (* 0.22 s)))
             (list (+ cx (* 0.30 s)) (+ cy (* 0.22 s)))
             (list (- cx (* 0.25 s)) (+ cy (* 0.72 s)))
             (list (+ cx (* 0.10 s)) (+ cy (* 0.72 s)))))
      (t
       (list (list cx (+ cy s))
             (list (- cx (* 0.72 s)) (+ cy (* 0.10 s)))
             (list (- cx (* 0.72 s)) (- cy (* 0.25 s)))
             (list (- cx (* 0.22 s)) (+ cy (* 0.30 s)))
             (list (- cx (* 0.22 s)) (- cy s))
             (list (+ cx (* 0.22 s)) (- cy s))
             (list (+ cx (* 0.22 s)) (+ cy (* 0.30 s)))
             (list (+ cx (* 0.72 s)) (- cy (* 0.25 s)))
             (list (+ cx (* 0.72 s)) (+ cy (* 0.10 s)))))
    )
  )
  (setq elist
    (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity")
          (cons 8 layName) (cons 62 (car colPair)) (cons 420 (cdr colPair))
          '(100 . "AcDbPolyline") (cons 90 (length pts)) '(70 . 1)))
  (foreach p pts
    (setq elist (append elist (list (list 10 (float (car p)) (float (cadr p))))))
  )
  (if (entmake elist)
    (progn
      (setq ent (entlast))
      (if tagId (atj:attach-xdata ent (list tagId "ARROW")))
      (vl-catch-all-apply '(lambda () (command "_.-HATCH" "_P" "SOLID" "_S" ent "" "")))
      (setq hEnt (entlast))
      (if (and hEnt (/= hEnt ent))
        (progn
          (atj:set-ent-layer-color hEnt layName colPair)
          (if tagId (atj:attach-xdata hEnt (list tagId "ARROW_HATCH")))
        )
      )
      ent
    )
  )
)

(defun atj:build-signboard
  (pt0 presetId rawLines H speedBand cway autoCase arrowDir addSpec signRef
   / preset fontMode bgKey txtKey brdKey caseMode gapF cornerMode specNote
     lines l cleanL maxLineW lineWidths lw nLines idx lineH lineHs totalTxtH
     marginX marginY lineGap arrowPad innerW innerH Lmax B C R panW panH
     x0 y0 bgCol txtCol brdCol outerEnt borderEnt hatchEnt tagId
     curY lStartX areaM2 specText specEnt oldOs oldCmd)

  (setq oldOs  (getvar "OSMODE")
        oldCmd (getvar "CMDECHO"))
  (setvar "OSMODE" 0)
  (setvar "CMDECHO" 0)

  (setq preset     (atj:get-preset presetId)
        fontMode   (nth 2 preset)
        bgKey      (nth 3 preset)
        txtKey     (nth 4 preset)
        brdKey     (nth 5 preset)
        caseMode   (if autoCase (nth 6 preset) "KEEP")
        gapF       (nth 7 preset)
        cornerMode (nth 8 preset)
        specNote   (nth 9 preset)
        lines      nil)

  (foreach l rawLines
    (setq cleanL (atj:clean-str l))
    (if (/= cleanL "")
      (setq lines (cons (atj:format-casing cleanL caseMode) lines))
    )
  )
  (setq lines (reverse lines))
  (if (null lines) (setq lines '("AWAS")))

  (setq nLines     (length lines)
        lineHs     nil
        lineWidths nil
        maxLineW   0.0
        totalTxtH  0.0
        idx        0)
  (foreach l lines
    (setq lineH (if (and (= (strcase presetId) "WD46_AWAS") (> idx 0))
                  (* 0.75 (float H))
                  (float H))
          lw    (atj:calc-line-len l lineH fontMode))
    (setq lineHs     (append lineHs (list lineH))
          lineWidths (append lineWidths (list lw))
          maxLineW   (max maxLineW (atj:say-5mm lw))
          totalTxtH  (+ totalTxtH lineH)
          idx        (1+ idx))
  )

  (setq marginX  (* 0.75 (float H))
        marginY  (* 0.75 (float H))
        lineGap  (* gapF (float H))
        arrowDir (strcase (if arrowDir arrowDir "NONE"))
        arrowPad (if (member arrowDir '("LEFT" "RIGHT")) (* 1.65 (float H)) 0.0)
        innerW   (+ maxLineW arrowPad (* 2.0 marginX))
        innerH   (+ totalTxtH (* (max 0 (1- nLines)) lineGap) (* 2.0 marginY)))
  (if (= arrowDir "UP") (setq innerH (+ innerH (* 1.55 (float H)))))

  (setq Lmax (max innerW innerH)
        B    (max (* 0.015 Lmax) 20.0)
        C    (* 0.5 B)
        panW (atj:ceil-to (+ innerW (* 2.0 (+ B C))) 10.0)
        panH (atj:ceil-to (+ innerH (* 2.0 (+ B C))) 10.0))

  (setq R
    (cond
      ((= cornerMode "FIXED40") 40.0)
      ((= cornerMode "PCT2")    (max 25.0 (* 0.02 (max panW panH))))
      (t                        (min 300.0 (max 40.0 (* 0.125 (min panW panH)))))
    )
  )

  (atj:ensure-layer "ATJ-SIGN-BG"     8)
  (atj:ensure-layer "ATJ-SIGN-BORDER" 7)
  (atj:ensure-layer "ATJ-SIGN-TEXT"   7)
  (atj:ensure-layer "ATJ-SIGN-SPEC"   2)

  (setq x0     (float (car pt0))
        y0     (float (cadr pt0))
        bgCol  (atj:color-def bgKey)
        txtCol (atj:color-def txtKey)
        brdCol (atj:color-def brdKey)
        tagId  (atj:new-sign-id))

  ;; 1. Outer Signboard Boundary + Solid Background Hatch (sent to back)
  (setq outerEnt (atj:make-rounded-rect x0 y0 panW panH R "ATJ-SIGN-BG" bgCol 0.0))
  (if outerEnt
    (progn
      (atj:attach-xdata outerEnt
        (list tagId "OUTER" (car preset) fontMode
              (if speedBand speedBand "80") (if cway cway "SINGLE")
              (rtos H 2 2) (if autoCase "1" "0") arrowDir
              (if addSpec "1" "0") (if signRef signRef "")
              (apply 'strcat (mapcar '(lambda (s) (strcat s "|")) lines))))
      (vl-catch-all-apply '(lambda () (command "_.-HATCH" "_P" "SOLID" "_S" outerEnt "" "")))
      (setq hatchEnt (entlast))
      (if (and hatchEnt (/= hatchEnt outerEnt))
        (progn
          (atj:set-ent-layer-color hatchEnt "ATJ-SIGN-BG" bgCol)
          (atj:attach-xdata hatchEnt (list tagId "HATCH"))
          (vl-catch-all-apply '(lambda () (command "_.DRAWORDER" hatchEnt "" "_B")))
        )
      )
    )
  )

  ;; 2. Inner Rounded Border
  (setq borderEnt
    (atj:make-rounded-rect
      (+ x0 C (* 0.5 B)) (+ y0 C (* 0.5 B))
      (- panW (* 2.0 C) B) (- panH (* 2.0 C) B)
      (max 10.0 (- R C (* 0.5 B)))
      "ATJ-SIGN-BORDER" brdCol B))
  (if borderEnt (atj:attach-xdata borderEnt (list tagId "BORDER")))

  ;; 3. Optional Directional Arrow
  (cond
    ((= arrowDir "LEFT")
     (atj:make-arrow (+ x0 C B marginX (* 0.65 (float H))) (+ y0 (/ panH 2.0))
                     (* 1.25 (float H)) "LEFT" "ATJ-SIGN-TEXT" txtCol tagId))
    ((= arrowDir "RIGHT")
     (atj:make-arrow (- (+ x0 panW) C B marginX (* 0.65 (float H))) (+ y0 (/ panH 2.0))
                     (* 1.25 (float H)) "RIGHT" "ATJ-SIGN-TEXT" txtCol tagId))
    ((= arrowDir "UP")
     (atj:make-arrow (+ x0 (/ panW 2.0)) (- (+ y0 panH) C B marginY (* 0.55 (float H)))
                     (* 1.15 (float H)) "UP" "ATJ-SIGN-TEXT" txtCol tagId))
  )

  ;; 4. Place All Solid-Filled JKR Vector Lettering Lines
  (setq curY (+ y0 (/ (+ panH totalTxtH (* (max 0 (1- nLines)) lineGap)) 2.0)))
  (if (= arrowDir "UP") (setq curY (- curY (* 0.72 (float H)))))

  (setq idx 0)
  (while (< idx nLines)
    (setq lineH (nth idx lineHs)
          lw    (nth idx lineWidths)
          curY  (- curY lineH))
    (setq lStartX
      (cond
        ((= arrowDir "LEFT")
         (+ x0 C B marginX arrowPad (/ (- (- panW (* 2.0 (+ C B marginX)) arrowPad) lw) 2.0)))
        ((= arrowDir "RIGHT")
         (+ x0 C B marginX (/ (- (- panW (* 2.0 (+ C B marginX)) arrowPad) lw) 2.0)))
        (t
         (+ x0 (/ (- panW lw) 2.0)))
      )
    )
    (atj:place-vector-line (nth idx lines) (list lStartX curY) lineH fontMode txtKey "ATJ-SIGN-TEXT" nil tagId)
    (setq curY (- curY lineGap)
          idx  (1+ idx))
  )

  ;; 5. Optional Spec / BQ Dimension Callout
  (setq areaM2 (/ (* panW panH) 1000000.0))
  (if addSpec
    (progn
      (setq specText
        (strcat
          (if (and signRef (/= signRef "")) (strcat "[" signRef "] ") "")
          (itoa (fix (+ panW 0.5))) " x " (itoa (fix (+ panH 0.5))) " mm"
          " (" (rtos areaM2 2 2) " m2)"
          "\\PH=" (itoa (fix (+ H 0.5))) "mm (Hm=" (rtos (atj:say-5mm (atj:calc-mosaic-height H)) 2 0) "mm) | " specNote
        )
      )
      (if (entmake
            (list '(0 . "MTEXT") '(100 . "AcDbEntity") '(8 . "ATJ-SIGN-SPEC") '(62 . 2)
                  '(100 . "AcDbMText")
                  (list 10 (+ x0 (/ panW 2.0)) (- y0 (* 0.45 (float H))) 0.0)
                  (cons 40 (max 60.0 (* 0.35 (float H))))
                  '(71 . 2)
                  (cons 1 specText)))
        (progn
          (setq specEnt (entlast))
          (atj:attach-xdata specEnt (list tagId "SPEC"))
        )
      )
    )
  )

  (if oldOs  (setvar "OSMODE" oldOs))
  (if oldCmd (setvar "CMDECHO" oldCmd))

  (list (cons "TAG" tagId)
        (cons "WIDTH" panW)
        (cons "HEIGHT" panH)
        (cons "AREA" areaM2)
        (cons "OUTER" outerEnt))
)

(defun atj:ensure-core-loaded () T)

(princ)
