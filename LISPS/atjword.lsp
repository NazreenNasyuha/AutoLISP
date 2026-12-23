;;; ==========================================================================
;;; SYSTEM      : Civil & Infrastructure CAD Automation Suite (ATJ 2A/2B v3.0)
;;; MODULE      : LISPS/atjword.lsp
;;; COMMANDS    : ATJWORD   - Official JKR ATJ 2A LLM TrueType Word Placer
;;;               ATJGLYPHS - Official JKR Pages 92-94 Blue-Mosaic Specimen Sheets
;;; REQUIRED TTF: LLMNARRO_0.ttf (LLMNARRO) & LLMNORMAL_C.ttf (LLMNORMA)
;;; DESCRIPTION : Places road sign words using required LLMNARRO_0.ttf and
;;;               LLMNORMAL_C.ttf TrueType fonts with 100% automatic JKR ATJ 2A
;;;               mosaic tile spacing (W_i * H), end trimming -(k1+k2)*H, 1.0*H
;;;               word gaps, optional Wireframe/Blue Mosaic Tiles, and 1-click
;;;               JKR Pages 97-100 Dimensioned Mosaic Detail Sheet!
;;; COMPATIBILITY: AutoCAD 2018-2026, AutoCAD LT 2024+, GstarCAD, ZWCAD, BricsCAD
;;; ==========================================================================

(vl-load-com)

(if (not (boundp 'atj:place-ttf-line))
  (if (findfile "atj-core.lsp") (load "atj-core.lsp"))
)

;; Session defaults ("AUTO" routes each word automatically per JKR ATJ 2A pp. 97-100!)
(if (null *atjword:font*)   (setq *atjword:font*   "AUTO"))
(if (null *atjword:height*) (setq *atjword:height* 250.0))
(if (null *atjword:align*)  (setq *atjword:align*  "LEFT"))
(if (null *atjword:color*)  (setq *atjword:color*  "WHITE"))
(if (null *atjword:mosaic*) (setq *atjword:mosaic* "None")) ; "None" | "Wire" | "Blue" | "Sheet"

(defun c:atjword ( / *error* oldCmd oldOs oldDyn fIn hIn aIn cIn mIn
                     txt pt lineLen startPt mosMode calc cLine )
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
      (princ (strcat "\n[ATJWORD] Error: " msg)))
    (princ)
  )

  (if (not (boundp 'atj:require-llm-fonts))
    (progn
      (princ "\n[ATJWORD] Error: atj-core.lsp is not loaded. Run LOADALL first.")
      (exit)
    )
  )
  (if (not (atj:require-llm-fonts "ATJWORD"))
    (exit)
  )

  (princ "\n================================================================")
  (princ "\n  ATJWORD - JKR ATJ 2A v3.0 LLM TrueType Automatic Word Placer  ")
  (princ "\n================================================================")

  ;; 1. Lettering Table Mode (Auto per Word / Narrow / Normal)
  (initget "Auto Narrow Normal")
  (setq fIn
    (getkword
      (strcat "\nLetter table [Auto (CAPS=Narrow, Title/km/123=Normal) / Narrow / Normal] <"
              *atjword:font* ">: ")))
  (if fIn (setq *atjword:font* (strcase fIn)))

  ;; 2. Nominal Upper-Case Letter Height H (mm)
  (setq hIn (getreal (strcat "\nHeight of letter H in mm <" (rtos *atjword:height* 2 0) ">: ")))
  (if (and hIn (> hIn 0.0)) (setq *atjword:height* (float hIn)))

  ;; 3. Mosaic Display Mode (None / Wire / Blue / Sheet = Full JKR Page 97-100 Detail Sheet!)
  (initget "None Wire Blue Sheet")
  (setq mIn
    (getkword
      (strcat "\nMosaic output [None / Wire (boxes) / Blue (JKR blue tiles) / Sheet (full JKR calc detail)] <"
              *atjword:mosaic* ">: ")))
  (if mIn (setq *atjword:mosaic* mIn))

  ;; 4. Alignment & Colour (skipped if full JKR Sheet mode, which draws white-on-blue + dimensions)
  (if (/= (strcase *atjword:mosaic*) "SHEET")
    (progn
      (initget "Left Center Right")
      (setq aIn (getkword (strcat "\nAlignment [Left/Center/Right] <" *atjword:align* ">: ")))
      (if aIn (setq *atjword:align* (strcase aIn)))

      (initget "White Black Yellow Blue Green Red")
      (setq cIn (getkword (strcat "\nLetter colour [White/Black/Yellow/Blue/Green/Red] <" *atjword:color* ">: ")))
      (if cIn (setq *atjword:color* (strcase cIn)))
    )
  )

  ;; 5. Text String (Temporarily disable DYNMODE so Spacebar types spaces!)
  (if oldDyn (vl-catch-all-apply 'setvar (list "DYNMODE" 0)))
  (setq txt (getstring T "\nEnter word / number (e.g. TAMPIN, Sepang, km, 23): "))
  (if oldDyn (vl-catch-all-apply 'setvar (list "DYNMODE" oldDyn)))

  (setq txt (atj:clean-str txt))
  (if (= txt "")
    (princ "\n[ATJWORD] Cancelled (empty text).")
    (progn
      (setq pt (getpoint "\nPick insertion point: "))
      (if pt
        (progn
          (setvar "CMDECHO" 0)
          (vl-catch-all-apply '(lambda () (command "_.UNDO" "_Begin")))
          (setvar "OSMODE" 0)

          (if (= (strcase *atjword:mosaic*) "SHEET")
            (setq calc (atj:draw-jkr-calc-sheet pt txt *atjword:height* *atjword:font*))
            (progn
              (setq lineLen (atj:calc-line-len txt *atjword:height* *atjword:font*)
                    startPt
                    (cond
                      ((= *atjword:align* "CENTER") (list (- (car pt) (/ lineLen 2.0)) (cadr pt)))
                      ((= *atjword:align* "RIGHT")  (list (- (car pt) lineLen) (cadr pt)))
                      (t                            (list (car pt) (cadr pt)))
                    )
                    mosMode
                    (cond
                      ((= (strcase *atjword:mosaic*) "BLUE") "BLUE")
                      ((= (strcase *atjword:mosaic*) "WIRE") T)
                      (t nil)
                    ))
              (atj:place-ttf-line
                txt startPt *atjword:height* *atjword:font*
                *atjword:color* "ATJ-SIGN-TEXT" mosMode nil)
              (setq calc (atj:format-jkr-calc txt *atjword:height* *atjword:font*))
            )
          )

          (vl-catch-all-apply '(lambda () (command "_.UNDO" "_End")))
          (setvar "OSMODE" oldOs)
          (setvar "CMDECHO" oldCmd)

          ;; Print official JKR ATJ 2A Pages 97-100 step-by-step calculation!
          (princ "\n================================================================")
          (foreach cLine (cdr (assoc "LINES" calc))
            (princ (strcat "\n  " cLine))
          )
          (princ "\n================================================================")
        )
      )
    )
  )
  (princ)
)

;; ============================================================================
;; ATJGLYPHS - Reproduces Official JKR ATJ 2A Pages 92, 93 & 94 Specimen Sheets
;;   - Sheet 1 (Page 92): Upper Case A-Z (7 / 7 / 7 / 5) inside Blue Mosaic Tiles
;;   - Sheet 2 (Page 93): Lower Case a-z (6 / 6 / 6 / 8) inside Blue Mosaic Tiles
;;   - Sheet 3 (Page 94): Numerals 1-0   (5 / 5)         inside Blue Mosaic Tiles
;; ============================================================================
(defun c:atjglyphs ( / *error* oldCmd oldOs fIn fMode pt H sheetGap x0 y0
                       drawSheet upperRows lowerRows numRows )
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
      (princ (strcat "\n[ATJGLYPHS] Error: " msg)))
    (princ)
  )

  (if (not (boundp 'atj:require-llm-fonts))
    (progn (princ "\n[ATJGLYPHS] Error: atj-core.lsp not loaded. Run LOADALL first.") (exit))
  )
  (if (not (atj:require-llm-fonts "ATJGLYPHS"))
    (exit)
  )

  (initget "Narrow Normal")
  (setq fIn (getkword "\nSpecimen alphabet [Narrow (LLMNARRO_0.ttf) / Normal (LLMNORMAL_C.ttf)] <Narrow>: "))
  (setq fMode (if fIn (strcase fIn) "NARROW"))
  (setq pt (getpoint "\nPick top-left insertion point for JKR Pages 92-94 Blue-Mosaic Specimen Sheets: "))

  (if pt
    (progn
      (setvar "CMDECHO" 0)
      (vl-catch-all-apply '(lambda () (command "_.UNDO" "_Begin")))
      (setvar "OSMODE" 0)
      (setq H        250.0
            x0       (float (car pt))
            y0       (float (cadr pt))
            sheetGap (* 8.5 H))

      ;; Helper to draw one titled JKR specimen sheet with spaced individual FULLBLUE tiles
      (defun drawSheet (sx sy title rowList / ry r )
        (atj:ensure-layer "ATJ-SIGN-SPEC" 2)
        (entmake
          (list '(0 . "MTEXT") '(100 . "AcDbEntity") '(8 . "ATJ-SIGN-SPEC") '(62 . 2)
                '(100 . "AcDbMText") (list 10 sx (+ sy (* 1.65 H)) 0.0)
                (cons 40 (* 0.30 H)) '(71 . 7) (cons 1 title)))
        (setq ry sy)
        (foreach r rowList
          (atj:place-ttf-line r (list sx ry) H fMode "WHITE" "ATJ-SIGN-TEXT" "FULLBLUE" nil)
          (setq ry (- ry (* 1.72 H)))
        )
      )

      ;; Exact JKR ATJ 2A Page 92, 93, 94 row arrangements!
      (setq upperRows '("A B C D E F G" "H I J K L M N" "O P Q R S T U" "V W X Y Z")
            lowerRows '("a b c d e f" "g h i j k l" "m n o p q r" "s t u v w x y z")
            numRows   '("1 2 3 4 5" "6 7 8 9 0"))

      (drawSheet x0 y0 (strcat "LETTERING - " fMode " UPPER CASE (ATJ 2A p.92)") upperRows)
      (drawSheet (+ x0 sheetGap) y0 (strcat "LETTERING - " fMode " LOWER CASE (ATJ 2A p.93)") lowerRows)
      (drawSheet (+ x0 (* 2.0 sheetGap)) y0 (strcat "NUMERALS FOR TRAFFIC SIGNS - " fMode " (ATJ 2A p.94)") numRows)

      (vl-catch-all-apply '(lambda () (command "_.UNDO" "_End")))
      (setvar "OSMODE" oldOs)
      (setvar "CMDECHO" oldCmd)
      (princ (strcat "\n[ATJGLYPHS] Generated JKR Pages 92-94 " fMode " solid white-on-blue mosaic specimen sheets (H=250mm)."))
    )
  )
  (princ)
)

(princ)
