;;; ==========================================================================
;;; SYSTEM      : Civil & Infrastructure CAD Automation Suite (ATJ 2A/2B v3.0)
;;; MODULE      : LISPS/atjfill.lsp
;;; COMMAND     : ATJFILL - Smart Sign Template Filler & Auto-Fit Box
;;; REQUIRED TTF: LLMNARRO_0.ttf (LLMNARRO) & LLMNORMAL_C.ttf (LLMNORMA)
;;; DESCRIPTION : 1) Click any ATJSIGN / ATJBATCH signboard -> opens pre-filled
;;;                  DCL editor, updates LLM TrueType lettering & auto-resizes.
;;;               2) Click any legacy polyline panel or sign block -> fills
;;;                  centered ATJ-spaced LLM TrueType text inside it (with
;;;                  overflow QA check) or replaces with an auto-fitted board.
;;; COMPATIBILITY: AutoCAD 2018-2026, AutoCAD LT 2024+, GstarCAD, ZWCAD, BricsCAD
;;; ==========================================================================

(vl-load-com)

(if (not (boundp 'atj:build-signboard))
  (if (findfile "atj-core.lsp") (load "atj-core.lsp"))
)
(if (not (boundp 'atj:show-sign-dialog))
  (if (findfile "atjsign.lsp") (load "atjsign.lsp"))
)

;; Safe entity bounding box (Pure DXF for LWPOLYLINE, protected VLA for INSERT/others)
(defun atj:safe-ent-bbox (ent / bb vla pMin pMax)
  (setq bb (atj:poly-bbox ent))
  (if bb
    bb
    (progn
      (setq *atj_tmp_min* nil *atj_tmp_max* nil)
      (setq vla (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
      (if (and vla (not (vl-catch-all-error-p vla))
               (not (vl-catch-all-error-p
                      (vl-catch-all-apply '(lambda () (vla-getboundingbox vla '*atj_tmp_min* '*atj_tmp_max*))))))
        (progn
          (setq pMin (vlax-safearray->list *atj_tmp_min*)
                pMax (vlax-safearray->list *atj_tmp_max*))
          (list (list (car pMin) (cadr pMin))
                (list (car pMax) (cadr pMax)))
        )
        nil
      )
    )
  )
)

(defun c:atjfill ( / *error* oldCmd oldOs sel ent xd tagId outerEnt oxd
                     rawLines initAlist dlgRes bb anchorPt out fillMode
                     cx cy boxW boxH preset fontMode txtKey caseMode gapF
                     H lines l cleanL nLines lineGap totalH curY lw maxW reqW reqH )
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
      (princ (strcat "\n[ATJFILL] Error: " msg)))
    (princ)
  )

  (if (or (not (boundp 'atj:require-llm-fonts)) (not (boundp 'atj:show-sign-dialog)))
    (progn (princ "\n[ATJFILL] Error: atj-core.lsp / atjsign.lsp not loaded. Run LOADALL first.") (exit))
  )
  (if (not (atj:require-llm-fonts "ATJFILL"))
    (exit)
  )

  (princ "\n[ATJFILL] Select an existing ATJSIGN board, OR any legacy signboard polyline/block:")
  (setq sel (entsel "\nPick signboard entity: "))

  (if (null sel)
    (princ "\n[ATJFILL] Cancelled.")
    (progn
      (setq ent (car sel)
            xd  (atj:read-xdata ent))

      ;; ====================================================================
      ;; CASE A: Existing ATJSIGN / ATJBATCH Board (Full Round-Trip Edit)
      ;; ====================================================================
      (if xd
        (progn
          (setq tagId    (car xd)
                outerEnt (if (= (cadr xd) "OUTER") ent (atj:find-sign-outer tagId)))
          (if (and outerEnt (setq oxd (atj:read-xdata outerEnt)) (setq bb (atj:poly-bbox outerEnt)))
            (progn
              (setq anchorPt (car bb)
                    rawLines (vl-remove "" (atj:split-str (nth 11 oxd) "|")))
              (while (< (length rawLines) 5)
                (setq rawLines (append rawLines (list "")))
              )
              (setq initAlist
                (list
                  (cons "PRESET" (nth 2 oxd))
                  (cons "FONT"   (nth 3 oxd))
                  (cons "SPEED"  (nth 4 oxd))
                  (cons "CWAY"   (nth 5 oxd))
                  (cons "HEIGHT" (atof (nth 6 oxd)))
                  (cons "CASE"   (= (nth 7 oxd) "1"))
                  (cons "ARROW"  (nth 8 oxd))
                  (cons "SPEC"   (= (nth 9 oxd) "1"))
                  (cons "REF"    (nth 10 oxd))
                  (cons "LINES"  rawLines)
                )
              )

              (setq dlgRes (atj:show-sign-dialog "ATJFILL - Edit & Auto-Resize ATJ Signboard" initAlist))
              (if dlgRes
                (progn
                  (setq *atjsign:last* dlgRes)
                  (setvar "CMDECHO" 0)
                  (vl-catch-all-apply '(lambda () (command "_.UNDO" "_Begin")))

                  (atj:delete-sign-by-tag tagId)
                  (setq out
                    (atj:build-signboard
                      anchorPt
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

                  (princ (strcat "\n[ATJFILL] Updated & auto-resized signboard to "
                                 (itoa (fix (+ (cdr (assoc "WIDTH" out)) 0.5))) " x "
                                 (itoa (fix (+ (cdr (assoc "HEIGHT" out)) 0.5))) " mm ("
                                 (rtos (cdr (assoc "AREA" out)) 2 3) " m2)."))
                )
                (princ "\n[ATJFILL] Edit cancelled.")
              )
            )
            (princ "\n[ATJFILL] Could not read outer signboard boundary.")
          )
        )

        ;; ==================================================================
        ;; CASE B: Legacy Polyline Frame or Standard Sign Block
        ;; ==================================================================
        (progn
          (setq bb (atj:safe-ent-bbox ent))
          (if (null bb)
            (princ "\n[ATJFILL] Selected entity has no measurable frame boundary.")
            (progn
              (setq boxW (- (caadr bb) (caar bb))
                    boxH (- (cadadr bb) (cadar bb))
                    cx   (/ (+ (caar bb) (caadr bb)) 2.0)
                    cy   (/ (+ (cadar bb) (cadadr bb)) 2.0))
              (princ (strcat "\n[ATJFILL] Detected legacy frame: "
                             (rtos boxW 2 0) " mm (W) x " (rtos boxH 2 0) " mm (H)."))

              (initget "FillInside AutoFitNew")
              (setq fillMode
                (getkword "\nMode [FillInside (place ATJ TTF text inside frame) / AutoFitNew (build new ATJ board)] <FillInside>: "))
              (if (null fillMode) (setq fillMode "FillInside"))

              (setq dlgRes (atj:show-sign-dialog "ATJFILL - Fill ATJ TrueType Lettering into Frame" *atjsign:last*))
              (if dlgRes
                (progn
                  (setq *atjsign:last* dlgRes)
                  (setvar "CMDECHO" 0)
                  (vl-catch-all-apply '(lambda () (command "_.UNDO" "_Begin")))
                  (setvar "OSMODE" 0)

                  (if (= (strcase fillMode) "AUTOFITNEW")
                    (progn
                      (setq out
                        (atj:build-signboard
                          (car bb)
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
                      (princ (strcat "\n[ATJFILL] Built auto-fitted ATJ signboard: "
                                     (itoa (fix (+ (cdr (assoc "WIDTH" out)) 0.5))) " x "
                                     (itoa (fix (+ (cdr (assoc "HEIGHT" out)) 0.5))) " mm."))
                    )
                    ;; FillInside: Place centered ATJ TrueType lines inside existing frame
                    (progn
                      (setq preset   (atj:get-preset (cdr (assoc "PRESET" dlgRes)))
                            fontMode (if (cdr (assoc "FONT" dlgRes)) (cdr (assoc "FONT" dlgRes)) (nth 2 preset))
                            txtKey   (nth 4 preset)
                            caseMode (if (cdr (assoc "CASE" dlgRes)) (nth 6 preset) "KEEP")
                            gapF     (nth 7 preset)
                            H        (cdr (assoc "HEIGHT" dlgRes))
                            lines    nil)
                      (foreach l (cdr (assoc "LINES" dlgRes))
                        (setq cleanL (atj:clean-str l))
                        (if (/= cleanL "")
                          (setq lines (cons (atj:format-casing cleanL caseMode) lines))
                        )
                      )
                      (setq lines  (reverse lines)
                            nLines (length lines))
                      (if (> nLines 0)
                        (progn
                          (setq lineGap (* gapF (float H))
                                totalH  (+ (* nLines (float H)) (* (max 0 (1- nLines)) lineGap))
                                curY    (+ cy (/ totalH 2.0))
                                maxW    0.0)
                          (foreach l lines
                            (setq lw   (atj:calc-line-len l H fontMode)
                                  maxW (max maxW lw)
                                  curY (- curY (float H)))
                            (atj:place-ttf-line l (list (- cx (/ lw 2.0)) curY) H fontMode txtKey "ATJ-SIGN-TEXT" nil nil)
                            (setq curY (- curY lineGap))
                          )
                          (setq reqW (+ maxW (* 1.5 H))
                                reqH (+ totalH (* 1.5 H)))
                          (princ (strcat "\n[ATJFILL] Placed " (itoa nLines) " ATJ TrueType line(s) centered inside frame."))
                          (if (or (> reqW boxW) (> reqH boxH))
                            (princ (strcat "\n  [QA WARNING] Text + 0.75H ATJ margins require at least "
                                           (rtos reqW 2 0) " x " (rtos reqH 2 0)
                                           " mm, exceeding legacy frame (" (rtos boxW 2 0) " x " (rtos boxH 2 0) " mm)!"))
                            (princ "\n  [QA PASS] ATJ TrueType lettering & 0.75H margins fit cleanly inside existing frame.")
                          )
                        )
                      )
                    )
                  )

                  (vl-catch-all-apply '(lambda () (command "_.UNDO" "_End")))
                  (setvar "OSMODE" oldOs)
                  (setvar "CMDECHO" oldCmd)
                )
                (princ "\n[ATJFILL] Cancelled.")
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
