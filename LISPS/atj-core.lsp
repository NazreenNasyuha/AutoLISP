;;; ==========================================================================
;;; SYSTEM      : Civil & Infrastructure CAD Automation Suite (ATJ 2A/2B Module)
;;; MODULE      : LISPS/atj-core.lsp
;;; DESCRIPTION : Shared JKR ATJ 2A/85 & ATJ 2B/85 (Pindaan 2019) Vector
;;;               Road Traffic Sign Engine:
;;;                 - Exact ATJ 2A Appendix 2 Ccrige Narrow spacing tables
;;;                 - Normal (Transport Heavy proportion) spacing tables
;;;                 - Zero-TTF self-generating vector letter block library
;;;                 - Exact mosaic word length & height calculators
;;;                 - ATJ 2B Table 2.3 / ATJ 2A RM 5 / Appendix C speed sizing
;;;                 - 16 standard JKR sign presets & rounded signboard builder
;;;                 - XDATA sign metadata tagging for round-trip ATJFILL/ATJCALC
;;; COMPATIBILITY: AutoCAD 2018-2026, AutoCAD LT 2024+, GstarCAD, ZWCAD, BricsCAD
;;; ==========================================================================

(vl-load-com)

;; Register XDATA Application ID for smart sign editing & auditing
(if (not (tblsearch "APPID" "JRK_ATJ_SIGN"))
  (regapp "JRK_ATJ_SIGN")
)

;; ============================================================================
;; 1. EXACT ATJ 2A (PINDAAN 2019) APPENDIX 2 METRICS
;;    Format: (char-code k1 k2 w1 W)
;;    Source: ATJ 2A/85 (Pindaan 2019) pp. 95-96
;; ============================================================================

(setq *atj:narrow-table*
  '(
    ;; Upper Case A-Z (ASCII 65-90)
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

    ;; Lower Case a-z (ASCII 97-122)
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

    ;; Numerals 0-9 (ASCII 48-57; Note: '2' uses corrected sum 0.697 for exact non-overlap)
    (48 0.073 0.073 0.594 0.739) ; 0
    (49 0.061 0.133 0.303 0.497) ; 1
    (50 0.091 0.091 0.515 0.697) ; 2
    (51 0.061 0.109 0.545 0.715) ; 3
    (52 0.042 0.091 0.594 0.727) ; 4
    (53 0.079 0.091 0.570 0.739) ; 5
    (54 0.073 0.103 0.552 0.727) ; 6
    (55 0.061 0.073 0.455 0.588) ; 7
    (56 0.079 0.079 0.545 0.703) ; 8
    (57 0.073 0.085 0.558 0.715) ; 9

    ;; Standard Road Sign Punctuation
    (45 0.080 0.080 0.380 0.540) ; - (dash)
    (46 0.060 0.060 0.170 0.290) ; . (dot)
    (47 0.060 0.060 0.420 0.540) ; / (slash)
    (58 0.060 0.060 0.170 0.290) ; : (colon)
    (44 0.060 0.060 0.180 0.300) ; , (comma)
    (40 0.060 0.060 0.260 0.380) ; (
    (41 0.060 0.060 0.260 0.380) ; )
    (38 0.060 0.060 0.580 0.700) ; &
    (43 0.070 0.070 0.460 0.600) ; +
  )
)

;; Exact ATJ 2A Worked-Example Overrides for Normal (Transport Heavy) pp. 98-100
;; Remaining Normal glyphs scale proportionally by 1.33x width & 1.15x spacing
(setq *atj:normal-exact*
  '(
    (83  0.073 0.091 0.878 1.042) ; S (Sepang p.98)
    (101 0.061 0.079 0.660 0.800) ; e
    (112 0.109 0.061 0.691 0.861) ; p
    (97  0.061 0.079 0.654 0.794) ; a
    (110 0.115 0.115 0.612 0.842) ; n
    (103 0.073 0.115 0.642 0.830) ; g
    (107 0.097 0.036 0.673 0.806) ; k (km p.99)
    (109 0.115 0.115 1.000 1.230) ; m
    (50  0.036 0.109 0.703 0.848) ; 2 (23 p.100)
    (51  0.073 0.121 0.739 0.933) ; 3
  )
)

;; ============================================================================
;; 2. COLOR PALETTE & 16 OFFICIAL JKR ATJ 2A/2B SIGN PRESETS
;; ============================================================================

;; Returns (aci . truecolor) pair
(defun atj:color-def (key)
  (cond
    ((= key "BLUE")   (cons 5   19096))    ; RGB(0, 74, 152)   JKR Highway Blue
    ((= key "GREEN")  (cons 3   31293))    ; RGB(0, 122, 61)   LLM/JKR Green
    ((= key "RED")    (cons 1   13374487)) ; RGB(204, 20, 23)  JKR Red
    ((= key "YELLOW") (cons 2   16763904)) ; RGB(255, 204, 0)  JKR Yellow
    ((= key "BROWN")  (cons 34  7224086))  ; RGB(110, 59, 22)  JKR Heritage Brown
    ((= key "WHITE")  (cons 7   16448250)) ; RGB(250, 250, 250) White
    ((= key "BLACK")  (cons 250 1315860))  ; RGB(20, 20, 20)   Black
    (t                (cons 7   16448250))
  )
)

;; Preset structure:
;; (id label fontMode bgColor textColor borderColor caseMode lineGapFactor cornerMode specNote)
;; caseMode: "TITLE" (places/rivers), "UPPER" (messages), "KEEP" (preserve user)
;; cornerMode: "FIXED40" (RM 5-7), "PCT2" (WD 51), "AUTO8" (1/8 lesser side max 300)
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

;; speedBand: "60" (<=60), "80" (60-80), "90" (80-90), "110" (>90)
;; cway: "SINGLE" or "MULTI"
;; presetId: optional string (WD51_CAM caps at 250; RM5_MAND uses 450 for >90 MULTI)
(defun atj:get-speed-height (speedBand cway presetId / sp multi)
  (setq sp (strcase (if speedBand speedBand "80"))
        multi (= (strcase (if cway cway "SINGLE")) "MULTI"))
  (cond
    ((= (strcase (if presetId presetId "")) "WD51_CAM")
     (cond ((or (= sp "60") (= sp "<=60")) 150.0)
           ((or (= sp "80") (= sp "60-80")) 200.0)
           (t 250.0)))
    ((or (= sp "60") (= sp "<=60"))
     (if multi 200.0 150.0))
    ((or (= sp "80") (= sp "60-80"))
     (if multi 250.0 200.0))
    ((or (= sp "90") (= sp "80-90"))
     (if multi 300.0 250.0))
    (t ;; >90 km/h
     (if (and multi (= (strcase (if presetId presetId "")) "RM5_MAND"))
       450.0
       400.0))
  )
)

;; ATJ 2B Appendix C analytical minimum letter height (mm):
;; H = (2*t*V + 5.7*s) / (0.04*d)
;; Default t=1.5s, s=6.6m, d=15m; speedKmh in km/h
(defun atj:calc-appendix-c (speedKmh tSec sDist dRead / vMs)
  (setq vMs (/ (float speedKmh) 3.6))
  (/ (+ (* 2.0 tSec vMs) (* 5.7 sDist)) (* 0.04 dRead))
)

;; ============================================================================
;; 4. CHARACTER METRICS & WORD MOSAIC CALCULATOR
;; ============================================================================

;; Returns (k1 k2 w1 W) for ASCII code in fontMode ("NARROW" or "NORMAL")
(defun atj:char-metrics (code fontMode / rec ex k1 k2 w1 W)
  (setq fontMode (strcase (if fontMode fontMode "NARROW")))
  (if (= fontMode "NORMAL")
    (progn
      (setq ex (assoc code *atj:normal-exact*))
      (if ex
        (cdr ex)
        (progn
          (setq rec (assoc code *atj:narrow-table*))
          (if rec
            (progn
              (setq k1 (* (nth 1 rec) 1.15)
                    k2 (* (nth 2 rec) 1.15)
                    w1 (* (nth 3 rec) 1.33)
                    W  (+ k1 w1 k2))
              (list k1 k2 w1 W)
            )
            (list 0.070 0.070 0.650 0.790) ; fallback glyph
          )
        )
      )
    )
    (progn
      (setq rec (assoc code *atj:narrow-table*))
      (if rec
        (cdr rec)
        (list 0.060 0.060 0.500 0.620) ; fallback glyph
      )
    )
  )
)

;; Trims leading/trailing whitespace & collapses multiple spaces
(defun atj:clean-str (str / s)
  (setq s (if str (vl-string-trim " \t\r\n" str) ""))
  (while (vl-string-search "  " s)
    (setq s (vl-string-subst " " "  " s))
  )
  s
)

;; Splits string by delimiter char (e.g. " " or "|")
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

;; Formats text according to ATJ 2B Clause 1C.5.2 casing rules
;; Preserves lowercase unit tokens ("km", "m", "km/j") in TITLE mode
(defun atj:format-casing (str caseMode / words out w lw)
  (setq str (atj:clean-str str))
  (cond
    ((= str "") "")
    ((= (strcase caseMode) "UPPER") (strcase str))
    ((= (strcase caseMode) "TITLE")
     (setq words (atj:split-str str " ")
           out   "")
     (foreach w words
       (setq lw (strcase w T))
       (setq w
         (cond
           ((member lw '("km" "m" "km/j" "jln." "sg." "kg." "tmn."))
            (if (member lw '("km" "m" "km/j"))
              lw
              (strcat (strcase (substr lw 1 1)) (substr lw 2))))
           ((> (strlen lw) 1)
            (strcat (strcase (substr lw 1 1)) (substr lw 2)))
           (t (strcase lw))
         )
       )
       (setq out (if (= out "") w (strcat out " " w)))
     )
     out)
    (t str)
  )
)

;; Calculates exact ATJ 2A word length (mm) for a single word (no spaces)
;; Formula: L = [Sum(W) - (k1_first + k2_last)] * H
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

;; Calculates exact ATJ 2A line length (mm) for a multi-word line
;; Word-to-word space = 1.0 * H (ATJ 2A RM 5-7 & WD 51)
(defun atj:calc-line-len (line H fontMode / words total w)
  (setq line (atj:clean-str line))
  (if (= line "")
    0.0
    (progn
      (setq words (atj:split-str line " ")
            total 0.0)
      (foreach w words
        (if (> total 0.0) (setq total (+ total (float H))))
        (setq total (+ total (atj:calc-single-word-len w H fontMode)))
      )
      total
    )
  )
)

;; Calculates ATJ 2A Mosaic Height Hm = 1.449 * H
(defun atj:calc-mosaic-height (H)
  (* 1.449 (float H))
)

;; Rounds up to nearest multiple (e.g. 5 mm or 10 mm)
(defun atj:ceil-to (val step / q)
  (setq q (/ (float val) (float step)))
  (if (> q (fix q))
    (* (1+ (fix q)) (float step))
    (* (fix q) (float step))
  )
)

;; ============================================================================
;; 5. ZERO-TTF SELF-GENERATING VECTOR LETTER BLOCK ENGINE
;;    Case-safe AutoCAD block naming:
;;      Uppercase A-Z : ATJ_C_UA .. ATJ_C_UZ  (or ATJ_N_UA .. ATJ_N_UZ)
;;      Lowercase a-z : ATJ_C_LA .. ATJ_C_LZ  (or ATJ_N_LA .. ATJ_N_LZ)
;;      Digits 0-9    : ATJ_C_D0 .. ATJ_C_D9  (or ATJ_N_D0 .. ATJ_N_D9)
;;      Punctuation   : ATJ_C_DASH, DOT, SLASH, COLON, COMMA, LPAR, RPAR, AMP, PLUS
;;    All geometry sits on Layer "0", Color BYBLOCK (62 . 0) with thick
;;    LWPOLYLINE strokes in unit height H=1.0, spanning X=[0..w1], Y=[0..1.0].
;;    NOTE: If your company already defines these blocks in a template DWG,
;;    ATJ automatically uses your custom block definitions!
;; ============================================================================

(defun atj:glyph-block-name (code fontMode / pfx ch)
  (setq pfx (if (= (strcase fontMode) "NORMAL") "ATJ_N_" "ATJ_C_")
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

;; Helper: emits one LWPOLYLINE stroke inside an active BLOCK entmake
;; pts: list of (x y) or (x y bulge)
(defun atj:emit-stroke (pts closed sw / elist p b)
  (setq elist
    (list
      '(0 . "LWPOLYLINE")
      '(100 . "AcDbEntity")
      '(8 . "0")
      '(62 . 0) ; BYBLOCK so INSERT inherits any sign colour
      '(100 . "AcDbPolyline")
      (cons 90 (length pts))
      (cons 70 (if closed 1 0))
      (cons 43 (float sw))
    )
  )
  (foreach p pts
    (setq b (if (nth 2 p) (float (nth 2 p)) 0.0))
    (setq elist
      (append elist
        (list
          (list 10 (float (car p)) (float (cadr p)))
          (cons 42 b)
        )
      )
    )
  )
  (entmake elist)
)

;; Helper: safe closed stadium (rounded oval) centerline points
(defun atj:stadium-pts (xL xR yB yT / r y1 y2)
  (setq r (/ (- xR xL) 2.0))
  (if (>= (* 2.0 r) (- yT yB))
    (setq r (- (/ (- yT yB) 2.0) 0.002))
  )
  (if (< r 0.005) (setq r 0.005))
  (setq y1 (+ yB r)
        y2 (- yT r))
  (list
    (list xR y1 0.0)
    (list xR y2 1.0)
    (list xL y2 0.0)
    (list xL y1 1.0)
  )
)

;; Emits all vector strokes for ASCII code inside width w1, unit cap height 1.0
;; Lowercase loop x-height = 0.75 (exact ATJ 2B Clause 1C.5.2 1-1/3 ratio)
(defun atj:emit-glyph-strokes (code w1 fontMode / sw hw xL xR xM yB yT yM yX yD r r2 rx y1 y2 yc ymB ymT)
  ;; Stroke width scales cleanly for Narrow vs Normal and lowercase
  (setq sw (if (= (strcase fontMode) "NORMAL") 0.165 0.140))
  (if (and (>= code 97) (<= code 122))
    (setq sw (* sw 0.90))
  )
  (if (> sw (* w1 0.85)) (setq sw (* w1 0.85)))
  (setq hw (/ sw 2.0)
        xL hw
        xR (max hw (- w1 hw))
        xM (/ w1 2.0)
        yB hw
        yT (- 1.0 hw)
        yM 0.50
        yX (- 0.75 hw)      ; exact 0.75H lowercase loop top
        yD (+ -0.25 hw)     ; descender bottom inside Hb=0.364H
        r  (max 0.01 (min (/ (- xR xL) 2.0) 0.24))
  )

  (cond
    ;; ================= UPPER CASE A-Z =================
    ((= code 65) ; A
     (atj:emit-stroke (list (list xL yB) (list xM yT) (list xR yB)) nil sw)
     (atj:emit-stroke (list (list (+ xL (* 0.20 (- xR xL))) 0.34)
                            (list (- xR (* 0.20 (- xR xL))) 0.34)) nil (* sw 0.92)))

    ((= code 66) ; B
     (setq ymT 0.53 r2 (min (- xR xL) (/ (- yT ymT) 2.0)))
     (atj:emit-stroke (list (list xL yB) (list xL yT)) nil sw)
     (atj:emit-stroke (list (list xL yT) (list (- xR r2) yT -1.0) (list (- xR r2) ymT) (list xL ymT)) nil sw)
     (setq r2 (min (- xR xL) (/ (- ymT yB) 2.0)))
     (atj:emit-stroke (list (list xL ymT) (list (- xR r2) ymT -1.0) (list (- xR r2) yB) (list xL yB)) nil sw))

    ((= code 67) ; C
     (setq r2 (min (/ (- xR xL) 2.0) (/ (- yT yB) 2.2)))
     (atj:emit-stroke
       (list (list xR (- yT r2) 1.0)
             (list xL (- yT r2) 0.0)
             (list xL (+ yB r2) 1.0)
             (list xR (+ yB r2) 0.0)) nil sw))

    ((= code 68) ; D
     (setq r2 (min (* 0.72 (- xR xL)) (/ (- yT yB) 2.1)))
     (atj:emit-stroke
       (list (list xL yB 0.0)
             (list (- xR r2) yB 0.4142)
             (list xR (+ yB r2) 0.0)
             (list xR (- yT r2) 0.4142)
             (list (- xR r2) yT 0.0)
             (list xL yT 0.0)) T sw))

    ((= code 69) ; E
     (atj:emit-stroke (list (list xR yT) (list xL yT) (list xL yB) (list xR yB)) nil sw)
     (atj:emit-stroke (list (list xL 0.52) (list (- xR (* 0.14 (- xR xL))) 0.52)) nil sw))

    ((= code 70) ; F
     (atj:emit-stroke (list (list xR yT) (list xL yT) (list xL yB)) nil sw)
     (atj:emit-stroke (list (list xL 0.52) (list (- xR (* 0.14 (- xR xL))) 0.52)) nil sw))

    ((= code 71) ; G
     (setq r2 (min (/ (- xR xL) 2.0) (/ (- yT yB) 2.2)))
     (atj:emit-stroke
       (list (list xR (- yT r2) 1.0)
             (list xL (- yT r2) 0.0)
             (list xL (+ yB r2) 1.0)
             (list xR (+ yB r2) 0.0)
             (list xR 0.48 0.0)
             (list xM 0.48 0.0)) nil sw))

    ((= code 72) ; H
     (atj:emit-stroke (list (list xL yB) (list xL yT)) nil sw)
     (atj:emit-stroke (list (list xR yB) (list xR yT)) nil sw)
     (atj:emit-stroke (list (list xL 0.52) (list xR 0.52)) nil sw))

    ((= code 73) ; I
     (atj:emit-stroke (list (list xM yB) (list xM yT)) nil (min sw w1)))

    ((= code 74) ; J
     (setq r2 (min (/ (- xR xL) 2.0) 0.25))
     (atj:emit-stroke
       (list (list xR yT 0.0)
             (list xR (+ yB r2) -1.0)
             (list xL (+ yB r2) 0.0)) nil sw))

    ((= code 75) ; K
     (atj:emit-stroke (list (list xL yB) (list xL yT)) nil sw)
     (atj:emit-stroke (list (list xR yT) (list xL 0.46)) nil sw)
     (atj:emit-stroke (list (list (+ xL (* 0.34 (- xR xL))) 0.58) (list xR yB)) nil sw))

    ((= code 76) ; L
     (atj:emit-stroke (list (list xL yT) (list xL yB) (list xR yB)) nil sw))

    ((= code 77) ; M
     (atj:emit-stroke (list (list xL yB) (list xL yT) (list xM 0.32) (list xR yT) (list xR yB)) nil sw))

    ((= code 78) ; N
     (atj:emit-stroke (list (list xL yB) (list xL yT) (list xR yB) (list xR yT)) nil sw))

    ((= code 79) ; O
     (atj:emit-stroke (atj:stadium-pts xL xR yB yT) T sw))

    ((= code 80) ; P
     (setq ymT 0.48 r2 (min (- xR xL) (/ (- yT ymT) 2.0)))
     (atj:emit-stroke (list (list xL yB) (list xL yT)) nil sw)
     (atj:emit-stroke (list (list xL yT) (list (- xR r2) yT -1.0) (list (- xR r2) ymT) (list xL ymT)) nil sw))

    ((= code 81) ; Q
     (atj:emit-stroke (atj:stadium-pts xL xR yB yT) T sw)
     (atj:emit-stroke (list (list (+ xM (* 0.08 (- xR xL))) 0.28)
                            (list (+ xR (* 0.06 (- xR xL))) (- yB 0.04))) nil (* sw 0.90)))

    ((= code 82) ; R
     (setq ymT 0.48 r2 (min (- xR xL) (/ (- yT ymT) 2.0)))
     (atj:emit-stroke (list (list xL yB) (list xL yT)) nil sw)
     (atj:emit-stroke (list (list xL yT) (list (- xR r2) yT -1.0) (list (- xR r2) ymT) (list xL ymT)) nil sw)
     (atj:emit-stroke (list (list (- xR (* 0.38 (- xR xL))) ymT) (list xR yB)) nil sw))

    ((= code 83) ; S
     (setq r2 (min (/ (- xR xL) 2.0) (/ (- yT yB) 4.2)))
     (atj:emit-stroke
       (list (list xR (- yT r2) 1.0)
             (list xL (- yT r2) 0.4142)
             (list (+ xL r2) (- yT (* 2.0 r2)) 0.0)
             (list (- xR r2) (+ yB (* 2.0 r2)) -0.4142)
             (list xR (+ yB r2) -1.0)
             (list xL (+ yB r2) 0.0)) nil sw))

    ((= code 84) ; T
     (atj:emit-stroke (list (list xL yT) (list xR yT)) nil sw)
     (atj:emit-stroke (list (list xM yT) (list xM yB)) nil sw))

    ((= code 85) ; U
     (setq r2 (min (/ (- xR xL) 2.0) (/ (- yT yB) 2.2)))
     (atj:emit-stroke
       (list (list xL yT 0.0)
             (list xL (+ yB r2) 1.0)
             (list xR (+ yB r2) 0.0)
             (list xR yT 0.0)) nil sw))

    ((= code 86) ; V
     (atj:emit-stroke (list (list xL yT) (list xM yB) (list xR yT)) nil sw))

    ((= code 87) ; W
     (atj:emit-stroke
       (list (list xL yT)
             (list (+ xL (* 0.24 (- xR xL))) yB)
             (list xM 0.62)
             (list (- xR (* 0.24 (- xR xL))) yB)
             (list xR yT)) nil sw))

    ((= code 88) ; X
     (atj:emit-stroke (list (list xL yT) (list xR yB)) nil sw)
     (atj:emit-stroke (list (list xR yT) (list xL yB)) nil sw))

    ((= code 89) ; Y
     (atj:emit-stroke (list (list xL yT) (list xM 0.48) (list xR yT)) nil sw)
     (atj:emit-stroke (list (list xM 0.48) (list xM yB)) nil sw))

    ((= code 90) ; Z
     (atj:emit-stroke (list (list xL yT) (list xR yT) (list xL yB) (list xR yB)) nil sw))

    ;; ================= LOWER CASE a-z (x-height = 0.75) =================
    ((= code 97) ; a
     (setq r2 (min (/ (- xR xL) 2.0) 0.16))
     (atj:emit-stroke
       (list (list xL (- yX r2) -0.80)
             (list xR (- yX r2) 0.0)
             (list xR yB 0.0)) nil sw)
     (atj:emit-stroke
       (list (list xR 0.42 0.0)
             (list (+ xL r2) 0.42 0.4142)
             (list xL (+ yB r2) 0.4142)
             (list (+ xL r2) yB 0.0)
             (list xR yB 0.0)) nil sw))

    ((= code 98) ; b
     (atj:emit-stroke (list (list xL yT) (list xL yB)) nil sw)
     (atj:emit-stroke (atj:stadium-pts xL xR yB yX) T sw))

    ((= code 99) ; c
     (setq r2 (min (/ (- xR xL) 2.0) (/ (- yX yB) 2.1)))
     (atj:emit-stroke
       (list (list xR (- yX r2) 1.0)
             (list xL (- yX r2) 0.0)
             (list xL (+ yB r2) 1.0)
             (list xR (+ yB r2) 0.0)) nil sw))

    ((= code 100) ; d
     (atj:emit-stroke (list (list xR yT) (list xR yB)) nil sw)
     (atj:emit-stroke (atj:stadium-pts xL xR yB yX) T sw))

    ((= code 101) ; e
     (setq r2 (min (/ (- xR xL) 2.0) (/ (- yX yB) 2.1)))
     (atj:emit-stroke
       (list (list xL 0.40 0.0)
             (list xR 0.40 0.0)
             (list xR (- yX r2) 1.0)
             (list xL (- yX r2) 0.0)
             (list xL (+ yB r2) 1.0)
             (list xR (+ yB r2) 0.0)) nil sw))

    ((= code 102) ; f
     (setq r2 (min (/ (- xR xL) 2.0) 0.16))
     (atj:emit-stroke
       (list (list xR (- yT r2) 1.0)
             (list xM (- yT r2) 0.0)
             (list xM yB 0.0)) nil sw)
     (atj:emit-stroke (list (list xL yX) (list xR yX)) nil sw))

    ((= code 103) ; g
     (setq r2 (min (/ (- xR xL) 2.0) 0.18))
     (atj:emit-stroke (atj:stadium-pts xL xR 0.08 yX) T sw)
     (atj:emit-stroke
       (list (list xR yX 0.0)
             (list xR (+ yD r2) -1.0)
             (list xL (+ yD r2) 0.0)) nil sw))

    ((= code 104) ; h
     (setq r2 (min (/ (- xR xL) 2.0) 0.18))
     (atj:emit-stroke (list (list xL yT) (list xL yB)) nil sw)
     (atj:emit-stroke
       (list (list xL (- yX r2) -1.0)
             (list xR (- yX r2) 0.0)
             (list xR yB 0.0)) nil sw))

    ((= code 105) ; i
     (atj:emit-stroke (list (list xM yX) (list xM yB)) nil (min sw w1))
     (atj:emit-stroke (list (list xM (- yT 0.02)) (list xM (- yT 0.10))) nil (min sw w1)))

    ((= code 106) ; j
     (setq r2 (min (/ (- xR xL) 2.0) 0.15))
     (atj:emit-stroke
       (list (list xR yX 0.0)
             (list xR (+ yD r2) -1.0)
             (list xL (+ yD r2) 0.0)) nil sw)
     (atj:emit-stroke (list (list xR (- yT 0.02)) (list xR (- yT 0.10))) nil sw))

    ((= code 107) ; k
     (atj:emit-stroke (list (list xL yT) (list xL yB)) nil sw)
     (atj:emit-stroke (list (list xR yX) (list xL 0.34)) nil sw)
     (atj:emit-stroke (list (list (+ xL (* 0.35 (- xR xL))) 0.44) (list xR yB)) nil sw))

    ((= code 108) ; l
     (setq r2 (min (/ (- xR xL) 2.0) 0.12))
     (atj:emit-stroke
       (list (list xL yT 0.0)
             (list xL (+ yB r2) 0.4142)
             (list (+ xL r2) yB 0.0)
             (list xR yB 0.0)) nil sw))

    ((= code 109) ; m
     (setq r2 (min (/ (- xM xL) 2.0) 0.16))
     (atj:emit-stroke (list (list xL yX) (list xL yB)) nil sw)
     (atj:emit-stroke
       (list (list xL (- yX r2) -1.0)
             (list xM (- yX r2) 0.0)
             (list xM yB 0.0)) nil sw)
     (atj:emit-stroke
       (list (list xM (- yX r2) -1.0)
             (list xR (- yX r2) 0.0)
             (list xR yB 0.0)) nil sw))

    ((= code 110) ; n
     (setq r2 (min (/ (- xR xL) 2.0) 0.18))
     (atj:emit-stroke (list (list xL yX) (list xL yB)) nil sw)
     (atj:emit-stroke
       (list (list xL (- yX r2) -1.0)
             (list xR (- yX r2) 0.0)
             (list xR yB 0.0)) nil sw))

    ((= code 111) ; o
     (atj:emit-stroke (atj:stadium-pts xL xR yB yX) T sw))

    ((= code 112) ; p
     (atj:emit-stroke (list (list xL yX) (list xL yD)) nil sw)
     (atj:emit-stroke (atj:stadium-pts xL xR yB yX) T sw))

    ((= code 113) ; q
     (atj:emit-stroke (list (list xR yX) (list xR yD)) nil sw)
     (atj:emit-stroke (atj:stadium-pts xL xR yB yX) T sw))

    ((= code 114) ; r
     (setq r2 (min (/ (- xR xL) 2.0) 0.16))
     (atj:emit-stroke (list (list xL yX) (list xL yB)) nil sw)
     (atj:emit-stroke (list (list xL (- yX r2) -0.80) (list xR (- yX (* 0.4 r2)))) nil sw))

    ((= code 115) ; s
     (setq r2 (min (/ (- xR xL) 2.0) (/ (- yX yB) 4.2)))
     (atj:emit-stroke
       (list (list xR (- yX r2) 1.0)
             (list xL (- yX r2) 0.4142)
             (list (+ xL r2) (- yX (* 2.0 r2)) 0.0)
             (list (- xR r2) (+ yB (* 2.0 r2)) -0.4142)
             (list xR (+ yB r2) -1.0)
             (list xL (+ yB r2) 0.0)) nil sw))

    ((= code 116) ; t
     (setq r2 (min (/ (- xR xM) 1.5) 0.14))
     (atj:emit-stroke
       (list (list xM (- yT 0.05) 0.0)
             (list xM (+ yB r2) 0.4142)
             (list (+ xM r2) yB 0.0)
             (list xR yB 0.0)) nil sw)
     (atj:emit-stroke (list (list xL yX) (list xR yX)) nil sw))

    ((= code 117) ; u
     (setq r2 (min (/ (- xR xL) 2.0) 0.18))
     (atj:emit-stroke
       (list (list xL yX 0.0)
             (list xL (+ yB r2) 1.0)
             (list xR (+ yB r2) 0.0)
             (list xR yX 0.0)) nil sw)
     (atj:emit-stroke (list (list xR (+ yB r2)) (list xR yB)) nil sw))

    ((= code 118) ; v
     (atj:emit-stroke (list (list xL yX) (list xM yB) (list xR yX)) nil sw))

    ((= code 119) ; w
     (atj:emit-stroke
       (list (list xL yX)
             (list (+ xL (* 0.25 (- xR xL))) yB)
             (list xM (* 0.72 yX))
             (list (- xR (* 0.25 (- xR xL))) yB)
             (list xR yX)) nil sw))

    ((= code 120) ; x
     (atj:emit-stroke (list (list xL yX) (list xR yB)) nil sw)
     (atj:emit-stroke (list (list xR yX) (list xL yB)) nil sw))

    ((= code 121) ; y
     (atj:emit-stroke (list (list xL yX) (list xM yB)) nil sw)
     (atj:emit-stroke (list (list xR yX) (list (+ xL (* 0.15 (- xR xL))) yD)) nil sw))

    ((= code 122) ; z
     (atj:emit-stroke (list (list xL yX) (list xR yX) (list xL yB) (list xR yB)) nil sw))

    ;; ================= NUMERALS 0-9 =================
    ((= code 48) ; 0
     (atj:emit-stroke (atj:stadium-pts xL xR yB yT) T sw))

    ((= code 49) ; 1
     (atj:emit-stroke (list (list xL (- yT 0.18)) (list xR yT) (list xR yB)) nil sw))

    ((= code 50) ; 2
     (setq r2 (min (/ (- xR xL) 2.0) 0.23))
     (atj:emit-stroke
       (list (list xL (- yT r2) -1.0)
             (list xR (- yT r2) -0.25)
             (list xL yB 0.0)
             (list xR yB 0.0)) nil sw))

    ((= code 51) ; 3
     (setq r2 (min (/ (- xR xL) 2.0) (/ (- yT yB) 4.1)))
     (atj:emit-stroke
       (list (list xL (- yT r2) -1.0)
             (list xR (- yT r2) -0.4142)
             (list (- xR r2) 0.52 0.0)
             (list xM 0.52 0.0)) nil sw)
     (atj:emit-stroke
       (list (list (- xR r2) 0.52 -0.4142)
             (list xR (+ yB r2) -1.0)
             (list xL (+ yB r2) 0.0)) nil sw))

    ((= code 52) ; 4
     (atj:emit-stroke
       (list (list (- xR (* 0.20 (- xR xL))) yB)
             (list (- xR (* 0.20 (- xR xL))) yT)
             (list xL 0.34)
             (list xR 0.34)) nil sw))

    ((= code 53) ; 5
     (setq r2 (min (/ (- xR xL) 2.0) 0.24))
     (atj:emit-stroke
       (list (list xR yT 0.0)
             (list xL yT 0.0)
             (list xL 0.56 0.0)
             (list (- xR r2) 0.56 -0.4142)
             (list xR (+ yB r2) -1.0)
             (list xL (+ yB r2) 0.0)) nil sw))

    ((= code 54) ; 6
     (setq r2 (min (/ (- xR xL) 2.0) 0.23))
     (atj:emit-stroke
       (list (list xR (- yT r2) 1.0)
             (list xL (- yT r2) 0.0)
             (list xL (+ yB r2) 1.0)
             (list xR (+ yB r2) 0.0)
             (list xR 0.42 1.0)
             (list xL 0.42 0.0)) nil sw))

    ((= code 55) ; 7
     (atj:emit-stroke (list (list xL yT) (list xR yT) (list (+ xL (* 0.28 (- xR xL))) yB)) nil sw))

    ((= code 56) ; 8
     (atj:emit-stroke (atj:stadium-pts (+ xL 0.02) (- xR 0.02) 0.50 yT) T sw)
     (atj:emit-stroke (atj:stadium-pts xL xR yB 0.52) T sw))

    ((= code 57) ; 9
     (setq r2 (min (/ (- xR xL) 2.0) 0.23))
     (atj:emit-stroke
       (list (list xL (+ yB r2) 1.0)
             (list xR (+ yB r2) 0.0)
             (list xR (- yT r2) 1.0)
             (list xL (- yT r2) 0.0)
             (list xL 0.58 1.0)
             (list xR 0.58 0.0)) nil sw))

    ;; ================= PUNCTUATION =================
    ((= code 45) ; -
     (atj:emit-stroke (list (list xL 0.45) (list xR 0.45)) nil sw))

    ((= code 46) ; .
     (atj:emit-stroke (list (list xM yB) (list xM (+ yB 0.05))) nil (min sw w1)))

    ((= code 47) ; /
     (atj:emit-stroke (list (list xL yB) (list xR yT)) nil sw))

    ((= code 58) ; :
     (atj:emit-stroke (list (list xM 0.22) (list xM 0.28)) nil (min sw w1))
     (atj:emit-stroke (list (list xM 0.62) (list xM 0.68)) nil (min sw w1)))

    ((= code 44) ; ,
     (atj:emit-stroke (list (list xM (+ yB 0.08)) (list (- xM 0.05) (- yB 0.12))) nil (min sw w1)))

    ((= code 40) ; (
     (atj:emit-stroke (list (list xR yT 0.40) (list xR yB 0.0)) nil sw))

    ((= code 41) ; )
     (atj:emit-stroke (list (list xL yT -0.40) (list xL yB 0.0)) nil sw))

    ((= code 43) ; +
     (atj:emit-stroke (list (list xL 0.48) (list xR 0.48)) nil sw)
     (atj:emit-stroke (list (list xM 0.22) (list xM 0.74)) nil sw))

    ((= code 38) ; &
     (atj:emit-stroke
       (list (list xR yB)
             (list xL 0.68 -0.90)
             (list (- xR (* 0.15 (- xR xL))) 0.68)
             (list xL 0.24 0.90)
             (list xR 0.42)) nil (* sw 0.90)))

    ;; Fallback unknown char: clean outline box
    (t
     (atj:emit-stroke (list (list xL yB) (list xR yB) (list xR yT) (list xL yT)) T (* sw 0.7)))
  )
)

;; Ensures vector letter block exists in current drawing; returns block name
(defun atj:ensure-glyph-block (code fontMode / bname m w1)
  (setq bname (atj:glyph-block-name code fontMode))
  (if (not (tblsearch "BLOCK" bname))
    (progn
      (setq m  (atj:char-metrics code fontMode)
            w1 (nth 2 m))
      (entmake (list '(0 . "BLOCK") (cons 2 bname) '(70 . 0) '(10 0.0 0.0 0.0)))
      (atj:emit-glyph-strokes code w1 fontMode)
      (entmake '((0 . "ENDBLK")))
    )
  )
  bname
)

;; ============================================================================
;; 6. LAYER & ENTITY HELPERS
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

;; Safely sets Layer (DXF 8), ACI Color (DXF 62), and TrueColor (DXF 420)
(defun atj:set-ent-layer-color (ent layName colPair / ed cleanEd)
  (if (and ent (setq ed (entget ent)))
    (progn
      (setq cleanEd
        (vl-remove-if
          '(lambda (pair) (member (car pair) '(8 62 420)))
          ed
        )
      )
      (entmod
        (append cleanEd
          (list
            (cons 8 layName)
            (cons 62 (car colPair))
            (cons 420 (cdr colPair))
          )
        )
      )
    )
  )
)

;; Pre-calculates exact outer signboard dimensions (panW panH) without drawing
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
          lw        (atj:calc-line-len l lineH fontMode)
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

;; Attaches XDATA ("JRK_ATJ_SIGN") to an entity
;; payloadList: list of strings stored as DXF 1000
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

;; Reads XDATA ("JRK_ATJ_SIGN") string list from entity (or nil)
(defun atj:read-xdata (ent / ed xd app)
  (if (and ent (setq ed (entget ent '("JRK_ATJ_SIGN"))))
    (if (setq xd (cdr (assoc -3 ed)))
      (if (setq app (assoc "JRK_ATJ_SIGN" xd))
        (mapcar 'cdr (cdr app))
      )
    )
  )
)

;; Generates a compact unique sign tag ID
(defun atj:new-sign-id ()
  (strcat "SIGN_" (rtos (getvar "DATE") 2 8) "_" (itoa (rem (fix (* 100000.0 (getvar "TDUSRTIMER"))) 99999)))
)

;; Deletes all entities belonging to a sign tag ID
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

;; Finds the OUTER signboard entity for a given sign tag ID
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

;; Pure-DXF 2D bounding box for LWPOLYLINE (100% AutoCAD LT safe, no COM required)
;; Returns (list (list minX minY) (list maxX maxY)) or nil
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

;; Ensures atj-core helper autoload message
(defun atj:ensure-core-loaded () T)

;; ============================================================================
;; 7. VECTOR WORD & LINE PLACER (Exact ATJ 2A Mosaic Stepping)
;; ============================================================================

;; Places a single multi-word line of vector letter blocks at basePt (left-bottom of line)
;; align: "LEFT", "CENTER", "RIGHT"
;; Returns (lineLen . listOfCreatedEntities)
(defun atj:place-vector-line (line basePt H fontMode colorKey layName drawMosaic tagId
                              / clean words totalLen curX baseY w n i code m nextCode nextM
                                bname colPair insEnt ents mBoxY1 mBoxY2 wStartX wLen)
  (setq clean (atj:clean-str line)
        ents  nil)
  (if (= clean "")
    (cons 0.0 nil)
    (progn
      (atj:ensure-layer layName 7)
      (setq colPair  (atj:color-def colorKey)
            totalLen (atj:calc-line-len clean H fontMode)
            curX     (float (car basePt))
            baseY    (float (cadr basePt))
            words    (atj:split-str clean " "))

      (foreach w words
        (setq wStartX curX
              n       (strlen w)
              i       1)
        (while (<= i n)
          (setq code  (ascii (substr w i 1))
                m     (atj:char-metrics code fontMode)
                bname (atj:ensure-glyph-block code fontMode))
          (if (entmake
                (list
                  '(0 . "INSERT")
                  '(100 . "AcDbEntity")
                  (cons 8 layName)
                  (cons 62 (car colPair))
                  (cons 420 (cdr colPair))
                  '(100 . "AcDbBlockReference")
                  (cons 2 bname)
                  (list 10 curX baseY 0.0)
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
          ;; Exact ATJ 2A stepping: advance by (w1_i + k2_i + k1_{i+1}) * H
          (if (< i n)
            (progn
              (setq nextCode (ascii (substr w (1+ i) 1))
                    nextM    (atj:char-metrics nextCode fontMode)
                    curX     (+ curX (* (+ (nth 2 m) (nth 1 m) (nth 0 nextM)) (float H))))
            )
            (setq curX (+ curX (* (nth 2 m) (float H))))
          )
          (setq i (1+ i))
        )

        ;; Optional ATJ 2A mosaic bounding frame (Hu=0.085H, Hb=0.364H -> Hm=1.449H)
        (if drawMosaic
          (progn
            (atj:ensure-layer "ATJ-MOSAIC" 8)
            (setq mBoxY1 (- baseY (* 0.364 (float H)))
                  mBoxY2 (+ baseY (* 1.085 (float H))))
            (if (entmake
                  (list
                    '(0 . "LWPOLYLINE")
                    '(100 . "AcDbEntity")
                    '(8 . "ATJ-MOSAIC")
                    '(62 . 8)
                    '(100 . "AcDbPolyline")
                    '(90 . 4)
                    '(70 . 1)
                    (list 10 wStartX mBoxY1)
                    (list 10 curX    mBoxY1)
                    (list 10 curX    mBoxY2)
                    (list 10 wStartX mBoxY2)
                  )
                )
              (progn
                (setq ents (cons (entlast) ents))
                (if tagId (atj:attach-xdata (entlast) (list tagId "MOSAIC")))
              )
            )
          )
        )
        ;; Add exact 1.0*H inter-word gap before next word
        (setq curX (+ curX (float H)))
      )
      (cons totalLen ents)
    )
  )
)

;; ============================================================================
;; 8. ROUNDED RECTANGLE, ARROW & FULL ATJ SIGNBOARD BUILDER
;; ============================================================================

;; Draws a rounded-corner rectangle LWPOLYLINE (x0,y0 bottom-left, width W, height H, corner radius R)
(defun atj:make-rounded-rect (x0 y0 W H R layName colPair strokeW / x1 y1 b elist)
  (setq R (max 1.0 (min (float R) (* 0.45 (min (float W) (float H)))))
        x0 (float x0) y0 (float y0)
        x1 (+ x0 (float W)) y1 (+ y0 (float H))
        b  0.41421356) ; tan(22.5 deg) = exact 90-deg CCW fillet arc
  (setq elist
    (list
      '(0 . "LWPOLYLINE")
      '(100 . "AcDbEntity")
      (cons 8 layName)
      (cons 62 (car colPair))
      (cons 420 (cdr colPair))
      '(100 . "AcDbPolyline")
      '(90 . 8)
      '(70 . 1)
      (cons 43 (float strokeW))
      (list 10 (+ x0 R) y0)       '(42 . 0.0)
      (list 10 (- x1 R) y0)       (cons 42 b)
      (list 10 x1 (+ y0 R))       '(42 . 0.0)
      (list 10 x1 (- y1 R))       (cons 42 b)
      (list 10 (- x1 R) y1)       '(42 . 0.0)
      (list 10 (+ x0 R) y1)       (cons 42 b)
      (list 10 x0 (- y1 R))       '(42 . 0.0)
      (list 10 x0 (+ y0 R))       (cons 42 b)
    )
  )
  (if (entmake elist) (entlast) nil)
)

;; Draws a clean ATJ directional arrow vector polygon centered at (cx, cy) scaled to sz
;; dir: "LEFT", "RIGHT", "UP"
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
      (t ; UP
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

;; Builds a complete ATJ 2A/2B Signboard at insertion point pt0 (bottom-left of outer board)
;; Returns association list: (("TAG" . tagId) ("WIDTH" . panW) ("HEIGHT" . panH) ("AREA" . areaM2) ("OUTER" . outerEnt))
(defun atj:build-signboard
  (pt0 presetId rawLines H speedBand cway autoCase arrowDir addSpec signRef
   / preset fontMode bgKey txtKey brdKey caseMode gapF cornerMode specNote
     lines l cleanL maxLineW lineWidths lw nLines i lineH lineHs totalTxtH
     marginX marginY lineGap arrowPad innerW innerH Lmax B C R panW panH
     x0 y0 bgCol txtCol brdCol outerEnt borderEnt hatchEnt tagId
     curY lStartX areaM2 specText specEnt oldOs oldCmd oldLay idx)

  (setq oldOs  (getvar "OSMODE")
        oldCmd (getvar "CMDECHO"))
  (setvar "OSMODE" 0)
  (setvar "CMDECHO" 0)

  ;; Resolve preset & AWAS safety rule (ATJ 2A: AWAS must use White on Red)
  (setq preset     (atj:get-preset presetId)
        fontMode   (nth 2 preset)
        bgKey      (nth 3 preset)
        txtKey     (nth 4 preset)
        brdKey     (nth 5 preset)
        caseMode   (if autoCase (nth 6 preset) "KEEP")
        gapF       (nth 7 preset)
        cornerMode (nth 8 preset)
        specNote   (nth 9 preset))

  ;; Clean & case-format non-empty lines
  (setq lines nil)
  (foreach l rawLines
    (setq cleanL (atj:clean-str l))
    (if (/= cleanL "")
      (setq lines (cons (atj:format-casing cleanL caseMode) lines))
    )
  )
  (setq lines (reverse lines))
  (if (null lines) (setq lines '("AWAS")))

  ;; Enforce WD 46 AWAS title-to-body ratio if WD46_AWAS preset has >1 lines (Title=H, Body=0.75H)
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
          maxLineW   (max maxLineW lw)
          totalTxtH  (+ totalTxtH lineH)
          idx        (1+ idx))
  )

  ;; Standard ATJ margins & spacing: 0.75*H margins, gapF*H line gap
  (setq marginX  (* 0.75 (float H))
        marginY  (* 0.75 (float H))
        lineGap  (* gapF (float H))
        arrowDir (strcase (if arrowDir arrowDir "NONE"))
        arrowPad (if (member arrowDir '("LEFT" "RIGHT")) (* 1.65 (float H)) 0.0))

  (setq innerW (+ maxLineW arrowPad (* 2.0 marginX))
        innerH (+ totalTxtH (* (max 0 (1- nLines)) lineGap) (* 2.0 marginY)))
  (if (= arrowDir "UP")
    (setq innerH (+ innerH (* 1.55 (float H))))
  )

  ;; Border thickness B = max(1.5% * L', 20mm), Edge offset C = 0.5*B
  (setq Lmax (max innerW innerH)
        B    (max (* 0.015 Lmax) 20.0)
        C    (* 0.5 B)
        panW (atj:ceil-to (+ innerW (* 2.0 (+ B C))) 10.0)
        panH (atj:ceil-to (+ innerH (* 2.0 (+ B C))) 10.0))

  ;; Corner radius R per ATJ 2A/2B
  (setq R
    (cond
      ((= cornerMode "FIXED40") 40.0)
      ((= cornerMode "PCT2")    (max 25.0 (* 0.02 (max panW panH))))
      (t                        (min 300.0 (max 40.0 (* 0.125 (min panW panH)))))
    )
  )

  ;; Ensure standard layers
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
      ;; Store full sign metadata on outerEnt for ATJFILL & ATJCALC round-trip editing
      (atj:attach-xdata outerEnt
        (list tagId
              "OUTER"
              (car preset)
              fontMode
              (if speedBand speedBand "80")
              (if cway cway "SINGLE")
              (rtos H 2 2)
              (if autoCase "1" "0")
              arrowDir
              (if addSpec "1" "0")
              (if signRef signRef "")
              (apply 'strcat (mapcar '(lambda (s) (strcat s "|")) lines))
        )
      )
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

  ;; 2. Inner Rounded Border (inset by C + B/2 so outer edge sits at C from panel edge)
  (setq borderEnt
    (atj:make-rounded-rect
      (+ x0 C (* 0.5 B))
      (+ y0 C (* 0.5 B))
      (- panW (* 2.0 C) B)
      (- panH (* 2.0 C) B)
      (max 10.0 (- R C (* 0.5 B)))
      "ATJ-SIGN-BORDER"
      brdCol
      B
    )
  )
  (if borderEnt (atj:attach-xdata borderEnt (list tagId "BORDER")))

  ;; 3. Optional Directional Arrow
  (cond
    ((= arrowDir "LEFT")
     (atj:make-arrow (+ x0 C B marginX (* 0.65 (float H)))
                     (+ y0 (/ panH 2.0))
                     (* 1.25 (float H))
                     "LEFT" "ATJ-SIGN-TEXT" txtCol tagId))
    ((= arrowDir "RIGHT")
     (atj:make-arrow (- (+ x0 panW) C B marginX (* 0.65 (float H)))
                     (+ y0 (/ panH 2.0))
                     (* 1.25 (float H))
                     "RIGHT" "ATJ-SIGN-TEXT" txtCol tagId))
    ((= arrowDir "UP")
     (atj:make-arrow (+ x0 (/ panW 2.0))
                     (- (+ y0 panH) C B marginY (* 0.55 (float H)))
                     (* 1.15 (float H))
                     "UP" "ATJ-SIGN-TEXT" txtCol tagId))
  )

  ;; 4. Place All Vector Lettering Lines (Top to Bottom, Centered horizontally)
  (setq curY (+ y0 (/ (+ panH totalTxtH (* (max 0 (1- nLines)) lineGap)) 2.0)))
  (if (= arrowDir "UP") (setq curY (- curY (* 0.72 (float H)))))

  (setq idx 0)
  (while (< idx nLines)
    (setq lineH (nth idx lineHs)
          lw    (nth idx lineWidths)
          curY  (- curY lineH))
    ;; Compute horizontal start X accounting for Left/Right arrow zone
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

  ;; 5. Optional Spec / BQ Dimension Callout beneath signboard
  (setq areaM2 (/ (* panW panH) 1000000.0))
  (if addSpec
    (progn
      (setq specText
        (strcat
          (if (and signRef (/= signRef "")) (strcat "[" signRef "] ") "")
          (itoa (fix (+ panW 0.5))) " x " (itoa (fix (+ panH 0.5))) " mm"
          " (" (rtos areaM2 2 2) " m2)"
          "\\PH=" (itoa (fix (+ H 0.5))) "mm | " specNote
        )
      )
      (if (entmake
            (list
              '(0 . "MTEXT")
              '(100 . "AcDbEntity")
              '(8 . "ATJ-SIGN-SPEC")
              '(62 . 2)
              '(100 . "AcDbMText")
              (list 10 (+ x0 (/ panW 2.0)) (- y0 (* 0.45 (float H))) 0.0)
              (cons 40 (max 60.0 (* 0.35 (float H))))
              '(71 . 2) ; Top Center
              (cons 1 specText)
            )
          )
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

(princ)
