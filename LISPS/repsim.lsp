;;; ==========================================================================
;;; SYSTEM      : Civil & Infrastructure CAD Automation Suite
;;; MODULE      : repsim.lsp
;;; COMMAND     : REPSIM (Aliases: CPSTYLE, UMP)
;;; DESCRIPTION : Ultimate MatchProp (v3.0) - Supercharged Format Painter
;;;               Works like AutoCAD MATCHPROP, upgraded for Civil/CAD:
;;;               1. Pick SOURCE object (any CAD entity: TEXT, MTEXT, MLEADER,
;;;                  LINE, LWPOLYLINE, CIRCLE, HATCH, DIMENSION, INSERT, etc.)
;;;               2. Click or Window-Select destination objects to paint
;;;                  instantly in a continuous loop (zero popups in your way!)
;;;               3. Copies ALL properties including ones native MATCHPROP
;;;                  misses:
;;;                    - Layer, Color (ACI + TrueColor 420 + ColorBook 430)
;;;                    - Linetype, Linetype Scale, Lineweight, Transparency
;;;                    - Text Style, Height, Width Factor, Oblique, Line Spacing
;;;                    - MTEXT/MLeader inline formatting ({\W...;\f...;\C...;})
;;;                      (strips conflicting embedded codes cleanly!)
;;;                    - MLeader Style, Arrowhead, Dogleg, Landing, Justification
;;;                    - Polyline Global Width (DXF 43)
;;;                    - Dimension Style (DXF 3)
;;;                    - Hatch Pattern, Scale, Angle & Solid Fill
;;;                    - Optional Rotation & Text Content matching (Settings)
;;;               4. Bonus bulk targets: [SameLayer] & [SimilarText] & [Undo]
;;; COMPATIBILITY: Universal (AutoCAD 2018-2026, AutoCAD LT 2024+, GstarCAD)
;;; ==========================================================================

(vl-load-com)

;; Persistent Ultimate MatchProp toggles across runs in the same CAD session
(if (null *ump:layer*)    (setq *ump:layer*    "1"))
(if (null *ump:color*)    (setq *ump:color*    "1"))
(if (null *ump:ltype*)    (setq *ump:ltype*    "1"))
(if (null *ump:tstyle*)   (setq *ump:tstyle*   "1"))
(if (null *ump:theight*)  (setq *ump:theight*  "1"))
(if (null *ump:twidth*)   (setq *ump:twidth*   "1"))
(if (null *ump:inline*)   (setq *ump:inline*   "1"))
(if (null *ump:special*)  (setq *ump:special*  "1")) ; PolyWidth, DimStyle, MLeader, Hatch
(if (null *ump:rot*)      (setq *ump:rot*      "0")) ; Off by default (like MATCHPROP)
(if (null *ump:content*)  (setq *ump:content*  "0")) ; Off by default (toggle ON to copy text wording too)

(defun c:REPSIM ( / *error* oldCmd undoStarted dclFile dclId
                    ;; --- helper functions ---
                    rs:cleanup rs:tmpName rs:writeDCL rs:show-settings rs:settings-cli
                    esc-filter get-text put-text
                    split-mtext-style strip-inline-fmt color-name
                    extract-props set-dxf rem-dxf apply-props-to-ent paint-ss
                    ;; --- workflow variables ---
                    srcSel srcEnt sData loop sel errCode ss pickEnt pickEd
                    pickLay pickTxt pickBody nPainted )

  (setq oldCmd      (getvar "CMDECHO")
        undoStarted nil
        dclFile     nil
        dclId       nil)
  (setvar "CMDECHO" 0)

  ;; =========================================================================
  ;; 1. RESOURCE CLEANUP & ERROR HANDLING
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
    (if oldCmd (setvar "CMDECHO" oldCmd))
    (if (and msg (not (member (strcase msg) '("CONSOLE BREAK" "FUNCTION CANCELLED" "QUIT / EXIT ABORT"))))
      (princ (strcat "\n[REPSIM Error]: " msg))
    )
    (princ)
  )

  (defun rs:tmpName ()
    (if (boundp 'vl-filename-mktemp)
      (vl-filename-mktemp "repsim.dcl")
      (strcat (cond ((getenv "TEMP")) ((getenv "TMP")) (".")) "\\repsim_" (itoa (getvar "MILLISECS")) ".dcl")
    )
  )

  ;; =========================================================================
  ;; 2. UNIVERSAL 3-LAYER TEXT ENGINE & MTEXT INLINE STYLE STRIPPER
  ;; =========================================================================
  (defun esc-filter (str / idx ch out)
    (if (boundp 'jrk:esc-filter)
      (jrk:esc-filter str)
      (progn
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
    )
  )

  (defun get-text (ent / elist typ obj res item)
    (if (boundp 'jrk:get-text)
      (jrk:get-text ent)
      (progn
        (setq elist (entget ent) typ (cdr (assoc 0 elist)) res nil)
        (if (and (null res) (boundp 'getpropertyvalue))
          (progn
            (setq res
              (cond
                ((= typ "MULTILEADER") (vl-catch-all-apply 'getpropertyvalue (list ent "MText/Contents")))
                ((= typ "MTEXT")       (vl-catch-all-apply 'getpropertyvalue (list ent "Contents")))
                ((member typ '("TEXT" "ATTRIB" "ATTDEF"))
                 (vl-catch-all-apply 'getpropertyvalue (list ent "TextString")))
                (t nil)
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
    )
  )

  (defun put-text (ent str / elist typ ok res newElist replaced obj)
    (if (boundp 'jrk:put-text)
      (jrk:put-text ent str)
      (progn
        (setq elist (entget ent) typ (cdr (assoc 0 elist)) ok nil)
        (if (and (not ok) (boundp 'setpropertyvalue))
          (progn
            (setq res
              (cond
                ((= typ "MULTILEADER") (vl-catch-all-apply 'setpropertyvalue (list ent "MText/Contents" str)))
                ((= typ "MTEXT")       (vl-catch-all-apply 'setpropertyvalue (list ent "Contents" str)))
                ((member typ '("TEXT" "ATTRIB" "ATTDEF"))
                 (vl-catch-all-apply 'setpropertyvalue (list ent "TextString" str)))
                (t nil)
              )
            )
            (if (and (not (vl-catch-all-error-p res)) (= (get-text ent) str))
              (setq ok T)
            )
          )
        )
        (if (not ok)
          (progn
            (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
            (if (and obj (not (vl-catch-all-error-p obj)))
              (progn
                (setq res (vl-catch-all-apply 'vlax-put-property (list obj 'TextString str)))
                (if (not (vl-catch-all-error-p res))
                  (progn
                    (vl-catch-all-apply 'vla-update (list obj))
                    (if (= (get-text ent) str) (setq ok T))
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
                 (setq newElist (cons (cons 304 str) newElist) replaced T)
                 (setq newElist (cons item newElist))
               )
             )
             (entmod (reverse newElist)))
            ((= typ "MTEXT")
             (setq newElist nil)
             (foreach item elist
               (if (/= (car item) 3)
                 (if (= (car item) 1)
                   (setq newElist (cons (cons 1 str) newElist))
                   (setq newElist (cons item newElist))
                 )
               )
             )
             (entmod (reverse newElist)))
            ((member typ '("TEXT" "ATTRIB" "ATTDEF"))
             (if (assoc 1 elist)
               (entmod (subst (cons 1 str) (assoc 1 elist) elist))
             ))
          )
        )
        (entupd ent)
      )
    )
  )

  ;; Splits leading MTEXT wrapper "{\fArial;\W0.5;Hello\PWorld}" -> (list "{\fArial;\W0.5;" "Hello\PWorld" "}")
  (defun split-mtext-style (txt / len i braceCnt loopP ch sec semi pre rem endIdx stripped body suf)
    (if (or (null txt) (/= (type txt) 'STR))
      (list "" "" "")
      (progn
        (setq len (strlen txt) i 1 braceCnt 0 loopP T)
        (while (and loopP (<= i len))
          (setq ch  (substr txt i 1)
                sec (if (< i len) (substr txt (1+ i) 1) ""))
          (cond
            ((= ch "{")
             (setq braceCnt (1+ braceCnt) i (1+ i)))
            ((and (= ch "\\") (member sec '("F" "f" "W" "w" "H" "h" "C" "c" "T" "t" "Q" "q" "A" "a" "p")))
             (setq semi (vl-string-search ";" txt (1- i)))
             (if semi (setq i (+ semi 2)) (setq loopP nil)))
            ((and (= ch "\\") (member sec '("L" "l" "O" "o" "K" "k")))
             (setq i (+ i 2)))
            (T (setq loopP nil))
          )
        )
        (setq pre (if (> i 1) (substr txt 1 (1- i)) "")
              rem (substr txt i)
              endIdx (strlen rem)
              stripped 0)
        (while (and (< stripped braceCnt) (> endIdx 0) (= (substr rem endIdx 1) "}"))
          (setq endIdx (1- endIdx) stripped (1+ stripped))
        )
        (setq body (if (> endIdx 0) (substr rem 1 endIdx) "")
              suf  "")
        (repeat braceCnt (setq suf (strcat suf "}")))
        (list pre body suf)
      )
    )
  )

  ;; Strips ALL embedded MTEXT formatting overrides (\f \W \H \C \T \Q \A \p { }) while preserving \P linebreaks!
  (defun strip-inline-fmt (raw / len i ch sec semi out)
    (if (or (null raw) (/= (type raw) 'STR))
      ""
      (progn
        (setq len (strlen raw) i 1 out "")
        (while (<= i len)
          (setq ch  (substr raw i 1)
                sec (if (< i len) (substr raw (1+ i) 1) ""))
          (cond
            ((or (= ch "{") (= ch "}"))
             (setq i (1+ i)))
            ((and (= ch "\\") (= sec "P"))
             (setq out (strcat out "\\P") i (+ i 2)))
            ((and (= ch "\\") (= sec "~"))
             (setq out (strcat out "\\~") i (+ i 2)))
            ((and (= ch "\\") (member sec '("F" "f" "W" "w" "H" "h" "C" "c" "T" "t" "Q" "q" "A" "a" "p")))
             (setq semi (vl-string-search ";" raw (1- i)))
             (if semi (setq i (+ semi 2)) (setq i (+ i 2))))
            ((and (= ch "\\") (member sec '("L" "l" "O" "o" "K" "k")))
             (setq i (+ i 2)))
            ((and (= ch "\\") (member sec '("\\" "{" "}")))
             (setq out (strcat out ch sec) i (+ i 2)))
            (T
             (setq out (strcat out ch) i (1+ i)))
          )
        )
        out
      )
    )
  )

  (defun color-name (c trueCol / )
    (cond
      (trueCol (strcat "RGB(" (itoa (lsh (logand trueCol 16711680) -16)) ","
                              (itoa (lsh (logand trueCol 65280) -8)) ","
                              (itoa (logand trueCol 255)) ")"))
      ((or (null c) (= c 256)) "ByLayer")
      ((= c 0) "ByBlock")
      ((= c 1) "1 (Red)")
      ((= c 2) "2 (Yellow)")
      ((= c 3) "3 (Green)")
      ((= c 4) "4 (Cyan)")
      ((= c 5) "5 (Blue)")
      ((= c 6) "6 (Magenta)")
      ((= c 7) "7 (White)")
      ((= c 8) "8 (Grey)")
      (T (strcat "ACI " (itoa c)))
    )
  )

  ;; =========================================================================
  ;; 3. COMPLETE PROPERTY EXTRACTOR & APPLIER (ULTIMATE MATCHPROP ENGINE)
  ;; =========================================================================
  (defun extract-props (ent / ed typ obj raw parsed cleanBody
                              lay col trueCol colBook ltype lscale lweight transp
                              tStyle tHgt tWid tObl lineSpc rot
                              mlStyle mlArrSz mlDogLen mlLandGap mlJust
                              polyWid dimStyle
                              hPat hType hScale hAng hSolid )
    (setq ed      (entget ent)
          typ     (cdr (assoc 0 ed))
          obj     (vl-catch-all-apply 'vlax-ename->vla-object (list ent))
          raw     (if (member typ '("TEXT" "MTEXT" "MULTILEADER" "ATTRIB" "ATTDEF")) (get-text ent) "")
          parsed  (split-mtext-style raw)
          cleanBody (strip-inline-fmt raw)
          lay     (cdr (assoc 8 ed))
          col     (if (assoc 62 ed) (cdr (assoc 62 ed)) 256)
          trueCol (if (assoc 420 ed) (cdr (assoc 420 ed)) nil)
          colBook (if (assoc 430 ed) (cdr (assoc 430 ed)) nil)
          ltype   (if (assoc 6 ed) (cdr (assoc 6 ed)) "BYLAYER")
          lscale  (if (assoc 48 ed) (cdr (assoc 48 ed)) 1.0)
          lweight (if (assoc 370 ed) (cdr (assoc 370 ed)) -1)
          transp  (if (assoc 440 ed) (cdr (assoc 440 ed)) nil)
          tStyle  (if (assoc 7 ed) (cdr (assoc 7 ed)) nil)
          tHgt    (cond
                    ((= typ "MULTILEADER")
                     (if (and obj (not (vl-catch-all-error-p obj)) (vlax-property-available-p obj 'TextHeight))
                       (vl-catch-all-apply 'vlax-get-property (list obj 'TextHeight))
                       (if (assoc 140 ed) (cdr (assoc 140 ed)) nil)))
                    ((and (member typ '("TEXT" "MTEXT" "ATTRIB" "ATTDEF")) (assoc 40 ed))
                     (cdr (assoc 40 ed)))
                    (T nil))
          tWid    (if (and (member typ '("TEXT" "ATTRIB" "ATTDEF")) (assoc 41 ed)) (cdr (assoc 41 ed)) nil)
          tObl    (if (and (member typ '("TEXT" "ATTRIB" "ATTDEF")) (assoc 51 ed)) (cdr (assoc 51 ed)) nil)
          lineSpc (if (and (= typ "MTEXT") (assoc 44 ed)) (cdr (assoc 44 ed)) nil)
          rot     (cond
                    ((= typ "MTEXT")
                     (if (assoc 11 ed)
                       (angle '(0.0 0.0 0.0) (cdr (assoc 11 ed)))
                       (if (assoc 50 ed) (cdr (assoc 50 ed)) nil)))
                    ((and (member typ '("TEXT" "INSERT" "ATTRIB" "ATTDEF")) (assoc 50 ed))
                     (cdr (assoc 50 ed)))
                    (T nil))
          polyWid  (if (and (= typ "LWPOLYLINE") (assoc 43 ed)) (cdr (assoc 43 ed)) nil)
          dimStyle (if (and (= typ "DIMENSION") (assoc 3 ed)) (cdr (assoc 3 ed)) nil)
          hPat     (if (and (= typ "HATCH") (assoc 2 ed))  (cdr (assoc 2 ed))  nil)
          hType    (if (and (= typ "HATCH") (assoc 76 ed)) (cdr (assoc 76 ed)) nil)
          hScale   (if (and (= typ "HATCH") (assoc 41 ed)) (cdr (assoc 41 ed)) nil)
          hAng     (if (and (= typ "HATCH") (assoc 52 ed)) (cdr (assoc 52 ed)) nil)
          hSolid   (if (and (= typ "HATCH") (assoc 70 ed)) (cdr (assoc 70 ed)) nil)
          mlStyle nil mlArrSz nil mlDogLen nil mlLandGap nil mlJust nil)

    ;; ActiveX MULTILEADER deep property capture
    (if (and (= typ "MULTILEADER") obj (not (vl-catch-all-error-p obj)))
      (progn
        (if (vlax-property-available-p obj 'StyleName)
          (setq mlStyle (vl-catch-all-apply 'vlax-get-property (list obj 'StyleName))))
        (if (vlax-property-available-p obj 'TextStyleName)
          (setq tStyle (vl-catch-all-apply 'vlax-get-property (list obj 'TextStyleName))))
        (if (vlax-property-available-p obj 'ArrowheadSize)
          (setq mlArrSz (vl-catch-all-apply 'vlax-get-property (list obj 'ArrowheadSize))))
        (if (vlax-property-available-p obj 'DoglegLength)
          (setq mlDogLen (vl-catch-all-apply 'vlax-get-property (list obj 'DoglegLength))))
        (if (vlax-property-available-p obj 'LandingGap)
          (setq mlLandGap (vl-catch-all-apply 'vlax-get-property (list obj 'LandingGap))))
        (if (vlax-property-available-p obj 'TextJustify)
          (setq mlJust (vl-catch-all-apply 'vlax-get-property (list obj 'TextJustify))))
      )
    )

    (list
      (cons "TYPE"      typ)
      (cons "LAYER"     lay)
      (cons "COLOR"     col)
      (cons "TRUECOLOR" trueCol)
      (cons "COLBOOK"   colBook)
      (cons "LTYPE"     ltype)
      (cons "LSCALE"    lscale)
      (cons "LWEIGHT"   lweight)
      (cons "TRANSP"    transp)
      (cons "TSTYLE"    (if (and tStyle (= (type tStyle) 'STR)) tStyle nil))
      (cons "THGT"      (if (and tHgt (numberp tHgt) (> tHgt 0.0)) tHgt nil))
      (cons "TWID"      tWid)
      (cons "TOBL"      tObl)
      (cons "LINESP"    lineSpc)
      (cons "ROT"       rot)
      (cons "MLSTYLE"   (if (and mlStyle (= (type mlStyle) 'STR)) mlStyle nil))
      (cons "MLARRSZ"   (if (and mlArrSz (numberp mlArrSz)) mlArrSz nil))
      (cons "MLDOGLEN"  (if (and mlDogLen (numberp mlDogLen)) mlDogLen nil))
      (cons "MLLANDGAP" (if (and mlLandGap (numberp mlLandGap)) mlLandGap nil))
      (cons "MLJUST"    (if (and mlJust (numberp mlJust)) mlJust nil))
      (cons "POLYWID"   polyWid)
      (cons "DIMSTYLE"  dimStyle)
      (cons "HPAT"      hPat)
      (cons "HTYPE"     hType)
      (cons "HSCALE"    hScale)
      (cons "HANG"      hAng)
      (cons "HSOLID"    hSolid)
      (cons "PRE"       (nth 0 parsed))
      (cons "BODY"      cleanBody)
      (cons "SUF"       (nth 2 parsed))
    )
  )

  (defun set-dxf (ed code val)
    (if (assoc code ed)
      (subst (cons code val) (assoc code ed) ed)
      (append ed (list (cons code val)))
    )
  )

  (defun rem-dxf (ed code)
    (vl-remove-if '(lambda (x) (= (car x) code)) ed)
  )

  ;; Apply all checked properties from sData onto destination ent cleanly
  (defun apply-props-to-ent (ent sData / ed typ obj col trueCol colBook ltype lscale lweight transp
                                         tStyle tHgt tWid tObl lineSpc rot
                                         mlStyle mlArrSz mlDogLen mlLandGap mlJust
                                         polyWid dimStyle hPat hScale hAng hSolid
                                         eRaw eClean finalBody finalTxt )
    (setq ed  (entget ent)
          typ (cdr (assoc 0 ed)))

    ;; 1. Layer
    (if (= *ump:layer* "1")
      (setq ed (set-dxf ed 8 (cdr (assoc "LAYER" sData))))
    )

    ;; 2. Color (ACI + TrueColor 420 + ColorBook 430 - never clobbered!)
    (if (= *ump:color* "1")
      (progn
        (setq col     (cdr (assoc "COLOR" sData))
              trueCol (cdr (assoc "TRUECOLOR" sData))
              colBook (cdr (assoc "COLBOOK" sData)))
        (if (= col 256)
          (setq ed (rem-dxf ed 62))
          (setq ed (set-dxf ed 62 col))
        )
        (if trueCol
          (setq ed (set-dxf ed 420 trueCol))
          (setq ed (rem-dxf ed 420))
        )
        (if colBook
          (setq ed (set-dxf ed 430 colBook))
          (setq ed (rem-dxf ed 430))
        )
      )
    )

    ;; 3. Linetype, Linetype Scale, Lineweight & Transparency
    (if (= *ump:ltype* "1")
      (progn
        (setq ltype   (cdr (assoc "LTYPE" sData))
              lscale  (cdr (assoc "LSCALE" sData))
              lweight (cdr (assoc "LWEIGHT" sData))
              transp  (cdr (assoc "TRANSP" sData)))
        (if (= (strcase ltype) "BYLAYER")
          (setq ed (rem-dxf ed 6))
          (setq ed (set-dxf ed 6 ltype))
        )
        (if (= lscale 1.0)
          (setq ed (rem-dxf ed 48))
          (setq ed (set-dxf ed 48 lscale))
        )
        (if (= lweight -1)
          (setq ed (rem-dxf ed 370))
          (setq ed (set-dxf ed 370 lweight))
        )
        (if transp
          (setq ed (set-dxf ed 440 transp))
          (setq ed (rem-dxf ed 440))
        )
      )
    )

    ;; 4. Text Style
    (if (and (= *ump:tstyle* "1") (member typ '("TEXT" "MTEXT" "ATTRIB" "ATTDEF")))
      (progn
        (setq tStyle (cdr (assoc "TSTYLE" sData)))
        (if (and tStyle (tblsearch "STYLE" tStyle))
          (setq ed (set-dxf ed 7 tStyle))
        )
      )
    )

    ;; 5. Text Height & Line Spacing
    (if (= *ump:theight* "1")
      (progn
        (setq tHgt    (cdr (assoc "THGT" sData))
              lineSpc (cdr (assoc "LINESP" sData)))
        (if (and tHgt (member typ '("TEXT" "MTEXT" "ATTRIB" "ATTDEF")))
          (setq ed (set-dxf ed 40 tHgt))
        )
        (if (and lineSpc (= typ "MTEXT"))
          (setq ed (set-dxf ed 44 lineSpc))
        )
      )
    )

    ;; 6. Width Factor & Oblique Angle (TEXT / ATTRIB / ATTDEF)
    (if (and (= *ump:twidth* "1") (member typ '("TEXT" "ATTRIB" "ATTDEF")))
      (progn
        (setq tWid (cdr (assoc "TWID" sData))
              tObl (cdr (assoc "TOBL" sData)))
        (if tWid (setq ed (set-dxf ed 41 tWid)))
        (if tObl (setq ed (set-dxf ed 51 tObl)))
      )
    )

    ;; 7. Rotation (Optional, OFF by default)
    (if (= *ump:rot* "1")
      (progn
        (setq rot (cdr (assoc "ROT" sData)))
        (if rot
          (cond
            ((= typ "MTEXT")
             (setq ed (set-dxf ed 50 rot))
             (setq ed (set-dxf ed 11 (list (cos rot) (sin rot) 0.0))))
            ((member typ '("TEXT" "INSERT" "ATTRIB" "ATTDEF"))
             (setq ed (set-dxf ed 50 rot)))
          )
        )
      )
    )

    ;; 8. Special Entity Properties: Polyline Global Width & Dimension Style
    (if (= *ump:special* "1")
      (progn
        (setq polyWid  (cdr (assoc "POLYWID" sData))
              dimStyle (cdr (assoc "DIMSTYLE" sData)))
        (if (and (= typ "LWPOLYLINE") polyWid)
          (progn
            (setq ed (rem-dxf ed 40))
            (setq ed (rem-dxf ed 41))
            (setq ed (set-dxf ed 43 polyWid))
          )
        )
        (if (and (= typ "DIMENSION") dimStyle (tblsearch "DIMSTYLE" dimStyle))
          (setq ed (set-dxf ed 3 dimStyle))
        )
      )
    )

    (entmod ed)

    ;; 9. ActiveX Sync for MULTILEADER & HATCH (BEFORE text update so StyleName never wipes MText!)
    (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
    (if (and obj (not (vl-catch-all-error-p obj)))
      (progn
        (if (= typ "MULTILEADER")
          (progn
            (setq mlStyle   (cdr (assoc "MLSTYLE" sData))
                  mlArrSz   (cdr (assoc "MLARRSZ" sData))
                  mlDogLen  (cdr (assoc "MLDOGLEN" sData))
                  mlLandGap (cdr (assoc "MLLANDGAP" sData))
                  mlJust    (cdr (assoc "MLJUST" sData))
                  tStyle    (cdr (assoc "TSTYLE" sData))
                  tHgt      (cdr (assoc "THGT" sData)))
            (if (and (= *ump:special* "1") mlStyle)
              (vl-catch-all-apply 'vlax-put-property (list obj 'StyleName mlStyle)))
            (if (and (= *ump:special* "1") mlArrSz)
              (vl-catch-all-apply 'vlax-put-property (list obj 'ArrowheadSize mlArrSz)))
            (if (and (= *ump:special* "1") mlDogLen)
              (vl-catch-all-apply 'vlax-put-property (list obj 'DoglegLength mlDogLen)))
            (if (and (= *ump:special* "1") mlLandGap)
              (vl-catch-all-apply 'vlax-put-property (list obj 'LandingGap mlLandGap)))
            (if (and (= *ump:special* "1") mlJust)
              (vl-catch-all-apply 'vlax-put-property (list obj 'TextJustify mlJust)))
            (if (and (= *ump:tstyle* "1") tStyle (tblsearch "STYLE" tStyle))
              (vl-catch-all-apply 'vlax-put-property (list obj 'TextStyleName tStyle)))
            (if (and (= *ump:theight* "1") tHgt)
              (vl-catch-all-apply 'vlax-put-property (list obj 'TextHeight tHgt)))
          )
        )
        (if (and (= typ "HATCH") (= *ump:special* "1") (cdr (assoc "HPAT" sData)))
          (progn
            (setq hPat   (cdr (assoc "HPAT" sData))
                  hScale (cdr (assoc "HSCALE" sData))
                  hAng   (cdr (assoc "HANG" sData))
                  hSolid (cdr (assoc "HSOLID" sData)))
            (if (= hSolid 1)
              (vl-catch-all-apply 'vla-SetPattern (list obj 1 "SOLID"))
              (progn
                (vl-catch-all-apply 'vla-SetPattern (list obj (if (cdr (assoc "HTYPE" sData)) (cdr (assoc "HTYPE" sData)) 1) hPat))
                (if (and hScale (> hScale 0.0))
                  (vl-catch-all-apply 'vlax-put-property (list obj 'PatternScale hScale)))
                (if hAng
                  (vl-catch-all-apply 'vlax-put-property (list obj 'PatternAngle hAng)))
              )
            )
            (vl-catch-all-apply 'vla-Evaluate (list obj))
          )
        )
        (vl-catch-all-apply 'vla-update (list obj))
      )
    )

    ;; 10. MTEXT/MULTILEADER Inline Overrides & Optional Text Content
    (if (member typ '("TEXT" "MTEXT" "MULTILEADER" "ATTRIB" "ATTDEF"))
      (if (or (= *ump:inline* "1") (= *ump:content* "1"))
        (progn
          (setq eRaw      (get-text ent)
                eClean    (strip-inline-fmt eRaw)
                finalBody (if (and (= *ump:content* "1")
                                   (member (cdr (assoc "TYPE" sData)) '("TEXT" "MTEXT" "MULTILEADER" "ATTRIB" "ATTDEF")))
                            (cdr (assoc "BODY" sData))
                            eClean))
          (if (member typ '("MTEXT" "MULTILEADER"))
            (if (= *ump:inline* "1")
              (setq finalTxt (strcat (cdr (assoc "PRE" sData)) finalBody (cdr (assoc "SUF" sData))))
              (setq finalTxt (if (= *ump:content* "1") finalBody eRaw))
            )
            (setq finalTxt finalBody)
          )
          (if (/= finalTxt eRaw)
            (put-text ent finalTxt)
          )
        )
      )
    )

    (entupd ent)
  )

  ;; Paint an entire selection set inside a single UNDO step
  (defun paint-ss (ss / i cnt e)
    (setq cnt 0)
    (if (and ss (> (sslength ss) 0))
      (progn
        (command "_.UNDO" "_Begin")
        (setq undoStarted T i 0)
        (while (< i (sslength ss))
          (setq e (ssname ss i))
          (if (not (equal e srcEnt))
            (progn
              (apply-props-to-ent e sData)
              (setq cnt (1+ cnt))
            )
          )
          (setq i (1+ i))
        )
        (command "_.UNDO" "_End")
        (setq undoStarted nil)
      )
    )
    cnt
  )

  ;; =========================================================================
  ;; 4. SETTINGS DIALOG (DCL + CLI FALLBACK)
  ;; =========================================================================
  (defun rs:writeDCL (path / fh)
    (if (setq fh (open path "w"))
      (progn
        (write-line "repsim_cfg : dialog {" fh)
        (write-line "  label = \"REPSIM v3.0 - Ultimate MatchProp Settings\";" fh)
        (write-line "  : boxed_column {" fh)
        (write-line "    label = \"Basic CAD Properties\";" fh)
        (write-line "    : toggle { key = \"u_layer\";   label = \"Layer\"; }" fh)
        (write-line "    : toggle { key = \"u_color\";   label = \"Color (ACI, ByLayer & TrueColor)\"; }" fh)
        (write-line "    : toggle { key = \"u_ltype\";   label = \"Linetype, Scale, Lineweight & Transparency\"; }" fh)
        (write-line "  }" fh)
        (write-line "  : boxed_column {" fh)
        (write-line "    label = \"Text, MText, MLeader & Special Properties\";" fh)
        (write-line "    : toggle { key = \"u_tstyle\";  label = \"Text Style (Font)\"; }" fh)
        (write-line "    : toggle { key = \"u_theight\"; label = \"Text Height & Line Spacing\"; }" fh)
        (write-line "    : toggle { key = \"u_twidth\";  label = \"Width Factor & Oblique Angle\"; }" fh)
        (write-line "    : toggle { key = \"u_inline\";  label = \"MTEXT Inline Formatting ({\\\\W...; {\\\\f...; {\\\\C...;)\"; }" fh)
        (write-line "    : toggle { key = \"u_special\"; label = \"Special (Polyline Width, MLeader, DimStyle, Hatch)\"; }" fh)
        (write-line "    : toggle { key = \"u_rot\";     label = \"Rotation Angle (Text / Block)\"; }" fh)
        (write-line "    : toggle { key = \"u_content\"; label = \"Also Replace Text Content (Copy Source Wording)\"; }" fh)
        (write-line "  }" fh)
        (write-line "  spacer;" fh)
        (write-line "  ok_cancel;" fh)
        (write-line "}" fh)
        (close fh)
        T
      )
      nil
    )
  )

  (defun rs:settings-cli ( / kw )
    (initget "All Basic TextOnly Content Rotation Done")
    (while (and (setq kw (getkword "\nMatchProp preset [All/Basic/TextOnly/Content/Rotation/Done] <Done>: "))
                (/= kw "Done"))
      (cond
        ((= kw "All")
         (setq *ump:layer* "1" *ump:color* "1" *ump:ltype* "1" *ump:tstyle* "1"
               *ump:theight* "1" *ump:twidth* "1" *ump:inline* "1" *ump:special* "1")
         (princ "\n>> All visual properties enabled."))
        ((= kw "Basic")
         (setq *ump:layer* "1" *ump:color* "1" *ump:ltype* "1" *ump:tstyle* "0"
               *ump:theight* "0" *ump:twidth* "0" *ump:inline* "0" *ump:special* "0")
         (princ "\n>> Basic properties only (Layer/Color/Linetype)."))
        ((= kw "TextOnly")
         (setq *ump:layer* "0" *ump:color* "0" *ump:ltype* "0" *ump:tstyle* "1"
               *ump:theight* "1" *ump:twidth* "1" *ump:inline* "1" *ump:special* "1")
         (princ "\n>> Text/MLeader formatting only (keeps target Layer/Color)."))
        ((= kw "Content")
         (setq *ump:content* (if (= *ump:content* "1") "0" "1"))
         (princ (strcat "\n>> Match Text Content: " (if (= *ump:content* "1") "ON" "OFF"))))
        ((= kw "Rotation")
         (setq *ump:rot* (if (= *ump:rot* "1") "0" "1"))
         (princ (strcat "\n>> Match Rotation: " (if (= *ump:rot* "1") "ON" "OFF"))))
      )
    )
  )

  (defun rs:show-settings ( / res )
    (if (boundp 'load_dialog)
      (progn
        (setq dclFile (rs:tmpName))
        (if (rs:writeDCL dclFile)
          (progn
            (setq dclId (load_dialog dclFile))
            (if (and dclId (>= dclId 1) (new_dialog "repsim_cfg" dclId))
              (progn
                (set_tile "u_layer"   *ump:layer*)
                (set_tile "u_color"   *ump:color*)
                (set_tile "u_ltype"   *ump:ltype*)
                (set_tile "u_tstyle"  *ump:tstyle*)
                (set_tile "u_theight" *ump:theight*)
                (set_tile "u_twidth"  *ump:twidth*)
                (set_tile "u_inline"  *ump:inline*)
                (set_tile "u_special" *ump:special*)
                (set_tile "u_rot"     *ump:rot*)
                (set_tile "u_content" *ump:content*)
                (action_tile "accept"
                  (strcat
                    "(setq *ump:layer*   (get_tile \"u_layer\") "
                    "      *ump:color*   (get_tile \"u_color\") "
                    "      *ump:ltype*   (get_tile \"u_ltype\") "
                    "      *ump:tstyle*  (get_tile \"u_tstyle\") "
                    "      *ump:theight* (get_tile \"u_theight\") "
                    "      *ump:twidth*  (get_tile \"u_twidth\") "
                    "      *ump:inline*  (get_tile \"u_inline\") "
                    "      *ump:special* (get_tile \"u_special\") "
                    "      *ump:rot*     (get_tile \"u_rot\") "
                    "      *ump:content* (get_tile \"u_content\")) "
                    "(done_dialog 1)"))
                (action_tile "cancel" "(done_dialog 0)")
                (setq res (start_dialog))
              )
            )
          )
        )
        (rs:cleanup)
      )
      (rs:settings-cli)
    )
  )

  ;; =========================================================================
  ;; 5. MAIN WORKFLOW: PICK SOURCE -> CONTINUOUS ULTIMATE MATCHPROP PAINTBRUSH
  ;; =========================================================================
  (princ "\n================================================================")
  (princ "\n  REPSIM v3.0 - Ultimate MatchProp (Format Painter)             ")
  (princ "\n================================================================")

  ;; Step 1: Pick Source Object (just like MATCHPROP!)
  (setq srcEnt nil)
  (while (null srcEnt)
    (initget "Settings Exit")
    (setq srcSel (entsel "\nSelect SOURCE object to copy properties from [Settings/Exit]: "))
    (cond
      ((or (null srcSel) (= srcSel "Exit"))
       (setq srcEnt "CANCEL"))
      ((= srcSel "Settings")
       (rs:show-settings))
      ((listp srcSel)
       (setq srcEnt (car srcSel)))
    )
  )

  (if (and srcEnt (/= srcEnt "CANCEL"))
    (progn
      (setq sData (extract-props srcEnt))
      (princ (strcat "\n>> Source Locked: [" (cdr (assoc "TYPE" sData)) "]"
                     " | Layer: " (cdr (assoc "LAYER" sData))
                     " | Color: " (color-name (cdr (assoc "COLOR" sData)) (cdr (assoc "TRUECOLOR" sData)))
                     (if (cdr (assoc "TSTYLE" sData)) (strcat " | Style: " (cdr (assoc "TSTYLE" sData))) "")
                     (if (cdr (assoc "THGT" sData))   (strcat " | H=" (rtos (cdr (assoc "THGT" sData)) 2 2)) "")
                     (if (= *ump:content* "1") " | +TextContent" "")))

      ;; Step 2: Continuous Destination Paintbrush Loop
      (setq loop T)
      (while loop
        (setvar "ERRNO" 0)
        (initget "Settings SameLayer SimilarText Undo")
        (setq sel (entsel "\nSelect destination object(s) (click object or empty space for window) [Settings/SameLayer/SimilarText/Undo] <Exit>: "))
        (setq errCode (getvar "ERRNO"))

        (cond
          ;; Enter / Spacebar -> Exit cleanly
          ((and (null sel) (= errCode 52))
           (setq loop nil))

          ;; Open Settings dialog mid-session
          ((= sel "Settings")
           (rs:show-settings))

          ;; Undo last paint operation
          ((= sel "Undo")
           (command "_.U")
           (princ "\n>> Last MatchProp step undone."))

          ;; SameLayer: Pick 1 object -> paint ALL objects on that target's layer in active tab
          ((= sel "SameLayer")
           (setq pickEnt (car (entsel "\n>> Click any object on the TARGET layer to match ALL objects on that layer: ")))
           (if pickEnt
             (progn
               (setq pickLay (cdr (assoc 8 (entget pickEnt)))
                     ss      (ssget "_X" (list (cons 8 (esc-filter pickLay)) (cons 410 (getvar "CTAB")))))
               (setq nPainted (paint-ss ss))
               (princ (strcat "\n>> Matched " (itoa nPainted) " object(s) on layer \"" pickLay "\"."))
             )
           ))

          ;; SimilarText: Pick 1 text -> paint ALL text objects with the same wording in active tab
          ((= sel "SimilarText")
           (setq pickEnt (car (entsel "\n>> Click a target TEXT/MTEXT/MLEADER to match ALL identical texts: ")))
           (if (and pickEnt (member (cdr (assoc 0 (entget pickEnt))) '("TEXT" "MTEXT" "MULTILEADER" "ATTRIB" "ATTDEF")))
             (progn
               (setq pickTxt  (get-text pickEnt)
                     pickBody (strip-inline-fmt pickTxt)
                     ss       (ssget "_X" (list '(0 . "TEXT,MTEXT,MULTILEADER,ATTRIB,ATTDEF") (cons 410 (getvar "CTAB")))))
               (if ss
                 (progn
                   (command "_.UNDO" "_Begin")
                   (setq undoStarted T nPainted 0)
                   (setq errCode 0)
                   (while (< errCode (sslength ss))
                     (setq pickEd (ssname ss errCode))
                     (if (and (not (equal pickEd srcEnt))
                              (= (strip-inline-fmt (get-text pickEd)) pickBody))
                       (progn
                         (apply-props-to-ent pickEd sData)
                         (setq nPainted (1+ nPainted))
                       )
                     )
                     (setq errCode (1+ errCode))
                   )
                   (command "_.UNDO" "_End")
                   (setq undoStarted nil)
                   (princ (strcat "\n>> Matched " (itoa nPainted) " identical text object(s) (\"" pickBody "\")."))
                 )
               )
             )
             (princ "\n>> Please click a TEXT, MTEXT, or MULTILEADER.")
           ))

          ;; Clicked empty space (ERRNO = 7) -> Window / Crossing multi-select!
          ((and (null sel) (= errCode 7))
           (princ "\n>> Select destination objects to match: ")
           (if (setq ss (ssget))
             (progn
               (setq nPainted (paint-ss ss))
               (princ (strcat "\n>> Matched " (itoa nPainted) " object(s)."))
             )
           ))

          ;; Clicked directly on a destination object -> Instant 1-click MatchProp!
          ((listp sel)
           (setq pickEnt (car sel))
           (if (not (equal pickEnt srcEnt))
             (progn
               (command "_.UNDO" "_Begin")
               (setq undoStarted T)
               (apply-props-to-ent pickEnt sData)
               (command "_.UNDO" "_End")
               (setq undoStarted nil)
               (princ (strcat "\n>> Matched [" (cdr (assoc 0 (entget pickEnt))) "]."))
             )
           ))

          (T (setq loop nil))
        )
      )
    )
    (princ "\n>> REPSIM cancelled.")
  )

  (if oldCmd (setvar "CMDECHO" oldCmd))
  (princ)
)

;; Quick Aliases
(defun c:cpstyle () (c:REPSIM))
(defun c:ump     () (c:REPSIM))
(princ "\nREPSIM v3.0 (Ultimate MatchProp) loaded. Type REPSIM, CPSTYLE, or UMP to run.")
(princ)
