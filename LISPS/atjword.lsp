;;; ==========================================================================
;;; SYSTEM      : Civil & Infrastructure CAD Automation Suite (ATJ 2A/2B Module)
;;; MODULE      : LISPS/atjword.lsp
;;; COMMANDS    : ATJWORD   - Zero-TTF ATJ 2A Vector Letter-Block Word Placer
;;;               ATJGLYPHS - Generate Full Vector Alphabet Block Specimen Sheet
;;; DESCRIPTION : Places road sign words as exact ATJ 2A Appendix 2 vector
;;;               letter blocks (no TTF fonts needed!) with exact k1/k2/W
;;;               mosaic stepping, optional mosaic verification tiles, and
;;;               customizable CAD block definitions (ATJ_C_* / ATJ_N_*).
;;; COMPATIBILITY: AutoCAD 2018-2026, AutoCAD LT 2024+, GstarCAD, ZWCAD, BricsCAD
;;; ==========================================================================

(vl-load-com)

(if (not (boundp 'atj:place-vector-line))
  (if (findfile "atj-core.lsp") (load "atj-core.lsp"))
)

;; Session defaults for rapid drafting
(if (null *atjword:font*)   (setq *atjword:font*   "NARROW"))
(if (null *atjword:height*) (setq *atjword:height* 250.0))
(if (null *atjword:align*)  (setq *atjword:align*  "LEFT"))
(if (null *atjword:color*)  (setq *atjword:color*  "WHITE"))
(if (null *atjword:mosaic*) (setq *atjword:mosaic* "No"))

(defun c:atjword ( / *error* oldCmd oldOs oldDyn fIn hIn aIn cIn mIn
                     txt pt lineLen startPt res Hm )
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

  (if (not (boundp 'atj:place-vector-line))
    (progn
      (princ "\n[ATJWORD] Error: atj-core.lsp is not loaded. Run LOADALL first.")
      (exit)
    )
  )

  (princ "\n================================================================")
  (princ "\n  ATJWORD - JKR ATJ 2A Zero-TTF Vector Letter-Block Placer      ")
  (princ "\n================================================================")

  ;; 1. Font Mode (Narrow = Ccrige Narrow | Normal = Transport Heavy proportions)
  (initget "Narrow Normal")
  (setq fIn (getkword (strcat "\nLettering style [Narrow/Normal] <" *atjword:font* ">: ")))
  (if fIn (setq *atjword:font* (strcase fIn)))

  ;; 2. Nominal Letter Height H (mm)
  (setq hIn (getreal (strcat "\nNominal letter height H in mm <" (rtos *atjword:height* 2 0) ">: ")))
  (if (and hIn (> hIn 0.0)) (setq *atjword:height* (float hIn)))

  ;; 3. Alignment
  (initget "Left Center Right")
  (setq aIn (getkword (strcat "\nAlignment [Left/Center/Right] <" *atjword:align* ">: ")))
  (if aIn (setq *atjword:align* (strcase aIn)))

  ;; 4. ATJ Colour
  (initget "White Black Yellow Blue Green Red")
  (setq cIn (getkword (strcat "\nLetter colour [White/Black/Yellow/Blue/Green/Red] <" *atjword:color* ">: ")))
  (if cIn (setq *atjword:color* (strcase cIn)))

  ;; 5. Optional Mosaic Bounding Boxes
  (initget "Yes No")
  (setq mIn (getkword (strcat "\nDraw ATJ 2A mosaic checking boxes? [Yes/No] <" *atjword:mosaic* ">: ")))
  (if mIn (setq *atjword:mosaic* mIn))

  ;; 6. Text String (Temporarily disable DYNMODE so Spacebar types spaces!)
  (if oldDyn (vl-catch-all-apply 'setvar (list "DYNMODE" 0)))
  (setq txt (getstring T "\nEnter sign text (spaces allowed, Enter to finish): "))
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

          (setq lineLen (atj:calc-line-len txt *atjword:height* *atjword:font*)
                Hm      (atj:calc-mosaic-height *atjword:height*))
          (setq startPt
            (cond
              ((= *atjword:align* "CENTER") (list (- (car pt) (/ lineLen 2.0)) (cadr pt)))
              ((= *atjword:align* "RIGHT")  (list (- (car pt) lineLen) (cadr pt)))
              (t                            (list (car pt) (cadr pt)))
            )
          )

          (setq res
            (atj:place-vector-line
              txt
              startPt
              *atjword:height*
              *atjword:font*
              *atjword:color*
              "ATJ-SIGN-TEXT"
              (= (strcase *atjword:mosaic*) "YES")
              nil
            )
          )

          (vl-catch-all-apply '(lambda () (command "_.UNDO" "_End")))
          (setvar "OSMODE" oldOs)
          (setvar "CMDECHO" oldCmd)

          (princ "\n----------------------------------------------------------------")
          (princ (strcat "\n  Text Placed   : \"" txt "\""))
          (princ (strcat "\n  Style / H     : " *atjword:font* " | H = " (rtos *atjword:height* 2 1) " mm"))
          (princ (strcat "\n  Exact Length L: " (rtos lineLen 2 2) " mm (Rounded 5mm: " (rtos (atj:ceil-to lineLen 5.0) 2 0) " mm)"))
          (princ (strcat "\n  Mosaic Hm     : " (rtos Hm 2 2) " mm (Rounded 5mm: " (rtos (atj:ceil-to Hm 5.0) 2 0) " mm)"))
          (princ (strcat "\n  Blocks Placed : " (itoa (length (cdr res)))))
          (princ "\n----------------------------------------------------------------")
        )
      )
    )
  )
  (princ)
)

;; ============================================================================
;; ATJGLYPHS - Generates the Complete Vector Block Specimen Sheet (A-Z, a-z, 0-9)
;; Useful for inspecting all vector blocks or customizing any letter via BEDIT!
;; ============================================================================
(defun c:atjglyphs ( / *error* oldCmd oldOs fIn fMode pt H rows yOff r )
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

  (if (not (boundp 'atj:place-vector-line))
    (progn (princ "\n[ATJGLYPHS] Error: atj-core.lsp not loaded.") (exit))
  )

  (initget "Narrow Normal")
  (setq fIn (getkword "\nSpecimen font [Narrow/Normal] <Narrow>: "))
  (setq fMode (if fIn (strcase fIn) "NARROW"))
  (setq pt (getpoint "\nPick top-left insertion point for ATJ Vector Glyph Specimen Sheet: "))

  (if pt
    (progn
      (setvar "CMDECHO" 0)
      (vl-catch-all-apply '(lambda () (command "_.UNDO" "_Begin")))
      (setvar "OSMODE" 0)
      (setq H 250.0)
      (setq rows
        (list
          "ABCDEFGHIJKLM"
          "NOPQRSTUVWXYZ"
          "abcdefghijklm"
          "nopqrstuvwxyz"
          "0123456789 -./:,()&+"
        )
      )
      (setq yOff 0.0)
      (foreach r rows
        (atj:place-vector-line r (list (car pt) (- (cadr pt) yOff)) H fMode "WHITE" "ATJ-SIGN-TEXT" T nil)
        (setq yOff (+ yOff (* 2.0 H)))
      )
      (vl-catch-all-apply '(lambda () (command "_.UNDO" "_End")))
      (setvar "OSMODE" oldOs)
      (setvar "CMDECHO" oldCmd)
      (princ (strcat "\n[ATJGLYPHS] Generated full " fMode " vector block library specimen (H=250mm)."))
      (princ "\n  Tip: Use BEDIT on any block (e.g. ATJ_C_UA, ATJ_C_LA, ATJ_C_D1) to customize strokes globally.")
    )
  )
  (princ)
)

(princ)
