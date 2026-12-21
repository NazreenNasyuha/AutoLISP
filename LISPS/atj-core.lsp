;;; ==========================================================================
;;; SYSTEM      : Civil & Infrastructure CAD Automation Suite (ATJ 2A/2B v3.0)
;;; MODULE      : LISPS/atj-core.lsp
;;; REQUIRED TTF: LLMNARRO_0.ttf (Family: LLMNARRO) & LLMNORMAL_C.ttf (Family: LLMNORMA)
;;; DESCRIPTION : Official JKR ATJ 2A/85 & ATJ 2B/85 (Pindaan 2019) Appendix 2
;;;               (pp. 92-100) TrueType Road Traffic Sign Engine:
;;;                 - Enforces mandatory Windows/AutoCAD installation of
;;;                   LLMNARRO_0.ttf (LLMNARRO) & LLMNORMAL_C.ttf (LLMNORMA)
;;;                   before any ATJ command executes (plus ATJFONTS helper)
;;;                 - Auto-creates zero-height CAD Text Styles ATJ_LLM_NARROW
;;;                   and ATJ_LLM_NORMAL with live cap-height calibration
;;;                 - Complete 94-char Narrow & Normal JKR 1/165 Mosaic Tables
;;;                   matching ATJ 2A pp. 95-100 (TAMPIN, Sepang, km, 23 exact)
;;;                 - Automatic JKR Mosaic-Tile character spacing (W_i * H),
;;;                   end trimming -(k1 + k2)*H, inter-word spacing (1.0 * H),
;;;                   inter-line gaps, descender clearance, borders & speed H
;;; COMPATIBILITY: AutoCAD 2018-2026, AutoCAD LT 2024+, GstarCAD, ZWCAD, BricsCAD
;;; ==========================================================================

(vl-load-com)

(if (not (tblsearch "APPID" "ACAD"))
  (regapp "ACAD")
)
(if (not (tblsearch "APPID" "JRK_ATJ_SIGN"))
  (regapp "JRK_ATJ_SIGN")
)

;; Style names & font families inside LLMNARRO_0.ttf and LLMNORMAL_C.ttf
(setq *atj:style-narrow*  "ATJ_LLM_NARROW"
      *atj:style-normal*  "ATJ_LLM_NORMAL"
      *atj:family-narrow* "LLMNARRO"
      *atj:family-normal* "LLMNORMA"
      *atj:capscale-cache* nil)

;; ============================================================================
;; 0. MANDATORY TRUETYPE FONT INSTALLATION VERIFIER & AUTO-STYLE BINDER
;;    Requires BOTH LLMNARRO_0.ttf (LLMNARRO) and LLMNORMAL_C.ttf (LLMNORMA)
;;    to be installed in Windows Fonts (or AutoCAD's installed Fonts dir)
;;    before any ATJ command is allowed to run.
;; ============================================================================

;; Locates the bundled FONTS/ directory inside this repository (for user guidance only)
(defun atj:find-repo-fonts-dir ( / p base cand out d )
  (setq out nil
        cand nil)
  (if (setq p (or (findfile "load-all.lsp") (findfile "atj-core.lsp")))
    (progn
      (setq base (vl-filename-directory p))
      (if base
        (setq cand (list (strcat base "\\FONTS")
                         (strcat base "\\..\\FONTS")))
      )
    )
  )
  (if (getenv "USERPROFILE")
    (setq cand
      (append cand
        (list
          (strcat (getenv "USERPROFILE") "\\Documents\\Coding Stuff\\AutoLISP\\FONTS")
          (strcat (getenv "USERPROFILE") "\\Desktop\\AutoLISP 2.0\\FONTS")
          (strcat (getenv "USERPROFILE") "\\Desktop\\AutoLISP\\FONTS")
        )))
  )
  (if (/= (getvar "DWGPREFIX") "")
    (setq cand (append cand (list (strcat (getvar "DWGPREFIX") "FONTS"))))
  )
  (foreach d cand
    (if (and (null out)
             (or (findfile (strcat d "\\LLMNARRO_0.ttf"))
                 (findfile (strcat d "\\LLMNORMAL_C.ttf"))))
      (setq out d)
    )
  )
  out
)

;; Scans Windows System Fonts, Windows 10/11 Per-User Fonts, CAD Program Fonts, and Registry
;; Returns (list bothOkP narrowFileOrNil normalFileOrNil repoFontsDir)
(defun atj:check-llm-fonts ( / winDir localApp sysFonts usrFonts cadExe cadFonts
                               repoFonts installDirs narFound norFound
                               d files fn ufn regKeys rk vals v uv regVal )
  (setq winDir    (getenv "WINDIR")
        localApp  (getenv "LOCALAPPDATA")
        sysFonts  (if winDir   (strcat winDir "\\Fonts") nil)
        usrFonts  (if localApp (strcat localApp "\\Microsoft\\Windows\\Fonts") nil)
        repoFonts (atj:find-repo-fonts-dir)
        cadExe    (or (findfile "acad.exe") (findfile "aclt.exe")
                      (findfile "gcad.exe") (findfile "ZWCAD.exe") (findfile "bricscad.exe"))
        cadFonts  (if (and cadExe (vl-filename-directory cadExe))
                    (strcat (vl-filename-directory cadExe) "\\Fonts")
                    nil)
        installDirs nil)

  (foreach d (list sysFonts usrFonts cadFonts)
    (if (and d
             (or (null repoFonts)
                 (/= (strcase (vl-string-right-trim "\\/" d))
                     (strcase (vl-string-right-trim "\\/" repoFonts)))))
      (setq installDirs (append installDirs (list d)))
    )
  )

  (setq narFound nil
        norFound nil)

  ;; 1. Check installed font directories for LLMNARRO*.ttf and LLMNORMA*.ttf
  (foreach d installDirs
    (setq files (vl-catch-all-apply 'vl-directory-files (list d "*.ttf" 1)))
    (if (and files (not (vl-catch-all-error-p files)))
      (foreach fn files
        (setq ufn (strcase fn))
        (if (and (null narFound) (wcmatch ufn "LLMNARRO*.TTF"))
          (setq narFound (strcat d "\\" fn))
        )
        (if (and (null norFound) (wcmatch ufn "LLMNORMA*.TTF"))
          (setq norFound (strcat d "\\" fn))
        )
      )
    )
  )

  ;; 2. Check Windows NT Fonts Registry (catches Windows 10/11 per-user & shortcut installs)
  (if (and (or (null narFound) (null norFound)) (boundp 'vl-registry-descendents))
    (progn
      (setq regKeys
        '("HKEY_LOCAL_MACHINE\\SOFTWARE\\Microsoft\\Windows NT\\CurrentVersion\\Fonts"
          "HKEY_CURRENT_USER\\Software\\Microsoft\\Windows NT\\CurrentVersion\\Fonts"))
      (foreach rk regKeys
        (setq vals (vl-catch-all-apply 'vl-registry-descendents (list rk T)))
        (if (and vals (not (vl-catch-all-error-p vals)))
          (foreach v vals
            (setq uv     (strcase v)
                  regVal (if (boundp 'vl-registry-read)
                           (vl-catch-all-apply 'vl-registry-read (list rk v))
                           nil))
            (if (or (not (stringp regVal)) (= regVal ""))
              (setq regVal nil)
              (if (and (vl-string-search "\\" regVal) (not (findfile regVal)))
                (setq regVal nil) ; Stale registry entry pointing to deleted path
              )
            )
            (if (and regVal (null narFound) (wcmatch uv "*LLMNARRO*"))
              (setq narFound regVal)
            )
            (if (and regVal (null norFound) (wcmatch uv "*LLMNORMA*"))
              (setq norFound regVal)
            )
          )
        )
      )
    )
  )

  (list (and narFound norFound T) narFound norFound repoFonts)
)

;; Binds an AutoCAD Text Style to an installed LLM TrueType font (Height=0, Width=1)
(defun atj:bind-one-ttf-style (styleName fontFamily fontFileOrPath
                               / prevStyle ttfBase styObj styEd f3 xd ok newEd)
  (setq prevStyle (getvar "TEXTSTYLE")
        ttfBase   (if (and fontFileOrPath (vl-string-search "\\" fontFileOrPath))
                    (strcat (vl-filename-base fontFileOrPath) (vl-filename-extension fontFileOrPath))
                    (if fontFileOrPath fontFileOrPath (strcat fontFamily ".ttf"))))

  ;; Stage 1: Check if style already exists and is properly bound with height 0.0
  (setq styObj (tblobjname "STYLE" styleName)
        ok     nil)
  (if styObj
    (progn
      (setq styEd (entget styObj '("ACAD"))
            f3    (strcase (if (assoc 3 styEd) (cdr (assoc 3 styEd)) ""))
            xd    (cdr (assoc -3 styEd)))
      (if (and (<= (abs (if (assoc 40 styEd) (float (cdr (assoc 40 styEd))) 0.0)) 1e-6)
               (or (wcmatch f3 "*LLM*.TTF")
                   (and xd (assoc "ACAD" xd)
                        (member (cons 1000 fontFamily) (cdr (assoc "ACAD" xd))))))
        (setq ok T)
      )
    )
  )

  ;; Stage 2: Bind via native _.-STYLE command (creates full Windows GDI LOGFONT XDATA)
  (if (not ok)
    (progn
      (vl-catch-all-apply
        '(lambda ()
           (command "_.-STYLE" styleName fontFamily "0.0" "1.0" "0.0" "_N" "_N")))
      (if (and prevStyle (/= (strcase (getvar "TEXTSTYLE")) (strcase prevStyle)))
        (vl-catch-all-apply 'setvar (list "TEXTSTYLE" prevStyle))
      )
      (if (setq styObj (tblobjname "STYLE" styleName))
        (progn
          (setq styEd (entget styObj '("ACAD"))
                f3    (strcase (if (assoc 3 styEd) (cdr (assoc 3 styEd)) ""))
                xd    (cdr (assoc -3 styEd)))
          (if (or (wcmatch f3 "*.TTF")
                  (and xd (assoc "ACAD" xd)))
            (setq ok T)
          )
        )
      )
    )
  )

  ;; Stage 3: Pure DXF entmake/entmod guarantee (works inside any state or CAD clone)
  (if (not ok)
    (if styObj
      (progn
        (setq styEd (entget styObj)
              newEd (vl-remove-if '(lambda (p) (member (car p) '(3 4 40 41 50 71 -3))) styEd)
              newEd (append newEd
                            (list (cons 40 0.0)
                                  (cons 41 1.0)
                                  (cons 50 0.0)
                                  (cons 71 0)
                                  (cons 3 ttfBase)
                                  (cons 4 "")
                                  (list -3 (list "ACAD" (cons 1000 fontFamily) '(1071 . 34))))))
        (entmod newEd)
      )
      (entmake
        (list
          '(0 . "STYLE")
          '(100 . "AcDbSymbolTableRecord")
          '(100 . "AcDbTextStyleTableRecord")
          (cons 2 styleName)
          '(70 . 0)
          '(40 . 0.0)
          '(41 . 1.0)
          '(50 . 0.0)
          '(71 . 0)
          '(42 . 250.0)
          (cons 3 ttfBase)
          '(4 . "")
          (list -3 (list "ACAD" (cons 1000 fontFamily) '(1071 . 34)))
        )
      )
    )
  )
  styleName
)

;; Ensures both ATJ_LLM_NARROW and ATJ_LLM_NORMAL Text Styles exist and are ready
(defun atj:ensure-llm-styles (chkRes)
  (atj:bind-one-ttf-style *atj:style-narrow* *atj:family-narrow* (nth 1 chkRes))
  (atj:bind-one-ttf-style *atj:style-normal* *atj:family-normal* (nth 2 chkRes))
  T
)

;; Mandatory Gatekeeper called at the start of every ATJ command!
;; Returns T if both required TTF fonts are installed (and auto-creates CAD styles);
;; otherwise displays clear installation instructions + alert and returns nil.
(defun atj:require-llm-fonts (cmdName / chk okP narP norP repoDir missStr locHint msg)
  (setq chk     (atj:check-llm-fonts)
        okP     (nth 0 chk)
        narP    (nth 1 chk)
        norP    (nth 2 chk)
        repoDir (nth 3 chk))
  (if okP
    (progn
      (atj:ensure-llm-styles chk)
      T
    )
    (progn
      (setq missStr
        (strcat
          (if (null narP) "\n  [MISSING] LLMNARRO_0.ttf  (Font Family: LLMNARRO - JKR Narrow)" "")
          (if (null norP) "\n  [MISSING] LLMNORMAL_C.ttf (Font Family: LLMNORMA - JKR Normal)" "")
        )
        locHint
        (if repoDir
          (strcat "Bundled Font Folder:\n  " repoDir)
          "Font Files:\n  LLMNARRO_0.ttf & LLMNORMAL_C.ttf (in FONTS/ or Downloads)"
        )
        msg
        (strcat
          "[" (if cmdName cmdName "ATJ") "] REQUIRED JKR/LLM TRUETYPE FONTS NOT INSTALLED!\n"
          missStr
          "\n\n" locHint
          "\n\nHow to Install Before Using ATJ Commands:"
          "\n  1. Run ATJFONTS (or open the FONTS folder above)."
          "\n  2. Select BOTH LLMNARRO_0.ttf and LLMNORMAL_C.ttf."
          "\n  3. Right-click -> Click \"Install for all users\" (or \"Install\")."
          "\n  4. Restart AutoCAD once so Windows fonts register, then re-run "
          (if cmdName cmdName "the command") "."
        )
      )
      (princ "\n================================================================")
      (princ (strcat "\n  " msg))
      (princ "\n================================================================")
      (vl-catch-all-apply 'alert (list msg))
      nil
    )
  )
)

;; Helper Command: ATJFONTS - Checks LLM font installation status & opens FONTS folder
(defun c:atjfonts ( / chk okP narP norP repoDir ans )
  (setq chk     (atj:check-llm-fonts)
        okP     (nth 0 chk)
        narP    (nth 1 chk)
        norP    (nth 2 chk)
        repoDir (nth 3 chk))
  (princ "\n================================================================")
  (princ "\n  ATJFONTS - JKR / LLM TRUETYPE FONT INSTALLATION STATUS        ")
  (princ "\n================================================================")
  (princ (strcat "\n  1. LLMNARRO_0.ttf  (LLMNARRO) : "
                 (if narP (strcat "INSTALLED (" narP ")") "MISSING - NOT INSTALLED")))
  (princ (strcat "\n  2. LLMNORMAL_C.ttf (LLMNORMA) : "
                 (if norP (strcat "INSTALLED (" norP ")") "MISSING - NOT INSTALLED")))
  (if repoDir
    (princ (strcat "\n  Bundled Repo Fonts Folder     : " repoDir))
  )
  (princ "\n================================================================")
  (if okP
    (progn
      (atj:ensure-llm-styles chk)
      (princ "\n  [READY] Both required ATJ fonts are installed! Text styles ATJ_LLM_NARROW & ATJ_LLM_NORMAL verified.")
    )
    (if repoDir
      (progn
        (initget "Yes No")
        (setq ans (getkword "\nOpen bundled FONTS folder in Windows Explorer now to install? [Yes/No] <Yes>: "))
        (if (or (null ans) (= (strcase ans) "YES"))
          (progn
            (vl-catch-all-apply 'startapp (list "explorer.exe" (strcat "\"" repoDir "\"")))
            (princ "\n  Opened FONTS folder. Select LLMNARRO_0.ttf & LLMNORMAL_C.ttf -> Right-click -> Install!")
          )
        )
      )
    )
  )
  (princ)
)

;; ============================================================================
;; 1. OFFICIAL JKR ATJ 2A / LLM TRUETYPE MOSAIC METRIC TABLES (94 CHARS EACH)
;;    Format: (asciiCode k1 k2 w1 W ttfGx0 ttfInkW)
;;    - Narrow: Exact ATJ 2A pp. 95-96 + LLMNARRO_0.ttf (TAMPIN = 962.25 -> say 965 mm)
;;    - Normal: Exact ATJ 2A pp. 98-100 + LLMNORMAL_C.ttf 1/165 grid (Sepang, km, 23 exact)
;; ============================================================================

(setq *atj:narrow-table*
  '(
    ( 65 0.061 0.061 0.594 0.715 0.0610 0.5940) ; A
    ( 66 0.133 0.085 0.521 0.739 0.1330 0.5220) ; B
    ( 67 0.073 0.061 0.582 0.715 0.0630 0.5820) ; C
    ( 68 0.133 0.073 0.564 0.770 0.1330 0.5640) ; D
    ( 69 0.121 0.067 0.442 0.630 0.1210 0.4420) ; E
    ( 70 0.133 0.048 0.394 0.576 0.1330 0.3940) ; F
    ( 71 0.073 0.115 0.576 0.764 0.0730 0.5760) ; G
    ( 72 0.127 0.127 0.533 0.788 0.1270 0.5330) ; H
    ( 73 0.121 0.121 0.200 0.442 0.1210 0.2000) ; I
    ( 74 0.030 0.121 0.321 0.473 0.0300 0.3210) ; J
    ( 75 0.133 0.048 0.545 0.727 0.1330 0.5450) ; K
    ( 76 0.127 0.048 0.370 0.545 0.1270 0.3700) ; L
    ( 77 0.121 0.121 0.642 0.885 0.1210 0.6420) ; M
    ( 78 0.121 0.121 0.539 0.782 0.1210 0.5390) ; N
    ( 79 0.067 0.067 0.600 0.733 0.0670 0.6000) ; O
    ( 80 0.121 0.048 0.515 0.685 0.1210 0.5150) ; P
    ( 81 0.061 0.067 0.600 0.727 0.0610 0.6000) ; Q
    ( 82 0.121 0.048 0.558 0.727 0.1210 0.5580) ; R
    ( 83 0.061 0.073 0.521 0.655 0.0610 0.5210) ; S
    ( 84 0.036 0.036 0.424 0.497 0.0360 0.4240) ; T
    ( 85 0.121 0.121 0.521 0.764 0.1210 0.5210) ; U
    ( 86 0.048 0.061 0.594 0.703 0.0480 0.5940) ; V
    ( 87 0.048 0.061 0.776 0.885 0.0480 0.7760) ; W
    ( 88 0.061 0.061 0.545 0.667 0.0610 0.5940) ; X
    ( 89 0.061 0.061 0.594 0.715 0.0610 0.5940) ; Y
    ( 90 0.061 0.061 0.461 0.582 0.0610 0.4610) ; Z
    ( 97 0.048 0.061 0.509 0.618 0.0480 0.5090) ; a
    ( 98 0.091 0.061 0.455 0.606 0.0910 0.4550) ; b
    ( 99 0.055 0.055 0.448 0.558 0.0550 0.4480) ; c
    (100 0.048 0.109 0.448 0.606 0.0480 0.4480) ; d
    (101 0.048 0.061 0.473 0.582 0.0480 0.4730) ; e
    (102 0.042 0.024 0.418 0.485 0.0420 0.4180) ; f
    (103 0.061 0.103 0.455 0.618 0.0610 0.4550) ; g
    (104 0.085 0.085 0.485 0.655 0.0850 0.4850) ; h
    (105 0.085 0.085 0.194 0.364 0.0850 0.1940) ; i
    (106 0.024 0.097 0.339 0.461 0.0240 0.3390) ; j
    (107 0.097 0.024 0.473 0.594 0.0970 0.4730) ; k
    (108 0.097 0.024 0.303 0.424 0.0970 0.3030) ; l
    (109 0.091 0.091 0.776 0.958 0.0910 0.7760) ; m
    (110 0.097 0.097 0.461 0.655 0.0970 0.4610) ; n
    (111 0.048 0.048 0.485 0.582 0.0480 0.4850) ; o
    (112 0.091 0.048 0.467 0.606 0.0910 0.4670) ; p
    (113 0.048 0.103 0.455 0.606 0.0480 0.4550) ; q
    (114 0.091 0.042 0.339 0.473 0.0910 0.3390) ; r
    (115 0.048 0.048 0.448 0.545 0.0480 0.4480) ; s
    (116 0.033 0.024 0.430 0.487 0.0330 0.4300) ; t
    (117 0.097 0.091 0.467 0.655 0.0970 0.4670) ; u
    (118 0.048 0.048 0.509 0.606 0.0480 0.5090) ; v
    (119 0.048 0.048 0.667 0.764 0.0480 0.6670) ; w
    (120 0.048 0.048 0.467 0.564 0.0480 0.4670) ; x
    (121 0.048 0.042 0.503 0.594 0.0480 0.5030) ; y
    (122 0.048 0.048 0.412 0.509 0.0480 0.4120) ; z
    ( 49 0.061 0.133 0.303 0.497 0.0610 0.3030) ; 1
    ( 50 0.091 0.091 0.515 0.657 0.0910 0.5150) ; 2
    ( 51 0.061 0.109 0.545 0.715 0.0610 0.5460) ; 3
    ( 52 0.042 0.091 0.594 0.727 0.0420 0.5940) ; 4
    ( 53 0.079 0.091 0.570 0.739 0.0790 0.5700) ; 5
    ( 54 0.073 0.103 0.552 0.727 0.0730 0.5230) ; 6
    ( 55 0.061 0.073 0.455 0.588 0.0610 0.4550) ; 7
    ( 56 0.079 0.079 0.545 0.703 0.0790 0.5450) ; 8
    ( 57 0.073 0.085 0.558 0.715 0.0730 0.5580) ; 9
    ( 48 0.073 0.073 0.594 0.739 0.0730 0.5940) ; 0
    ( 33 0.127 0.127 0.176 0.436 0.1290 0.1780) ; !
    ( 34 0.097 0.097 0.539 0.727 0.0940 0.5370) ; "
    ( 35 0.097 0.097 1.055 1.255 0.1000 1.0520) ; #
    ( 36 0.109 0.109 0.824 1.042 0.1100 0.8250) ; $
    ( 37 0.097 0.097 1.491 1.691 0.1000 1.4880) ; %
    ( 38 0.097 0.097 1.188 1.388 0.1000 1.1850) ; &
    ( 39 0.091 0.097 0.206 0.394 0.0900 0.2050) ; '
    ( 40 0.103 0.206 0.479 0.788 0.1030 0.4790) ; (
    ( 41 0.206 0.103 0.479 0.788 0.2060 0.4790) ; )
    ( 42 0.067 0.067 0.661 0.794 0.0650 0.6610) ; *
    ( 43 0.097 0.097 0.679 0.879 0.1000 0.6780) ; +
    ( 44 0.036 0.133 0.218 0.388 0.0360 0.2180) ; ,
    ( 45 0.097 0.097 0.552 0.752 0.1000 0.5530) ; -
    ( 46 0.073 0.121 0.182 0.376 0.0730 0.1820) ; .
    ( 47 0.152 0.152 0.570 0.867 0.1500 0.5690) ; /
    ( 58 0.073 0.121 0.188 0.382 0.0730 0.1850) ; :
    ( 59 0.073 0.121 0.188 0.382 0.0730 0.1850) ; ASCII 59
    ( 60 0.097 0.097 0.679 0.879 0.1000 0.6800) ; <
    ( 61 0.097 0.097 0.679 0.879 0.1000 0.6780) ; =
    ( 62 0.097 0.097 0.679 0.879 0.1000 0.6800) ; >
    ( 63 0.097 0.097 0.661 0.861 0.1000 0.6620) ; ?
    ( 64 0.061 0.061 1.327 1.448 0.0440 1.3280) ; @
    ( 91 0.139 0.030 0.400 0.570 0.1390 0.3970) ; [
    ( 92 0.152 0.152 0.436 0.733 0.1500 0.4350) ; ASCII 92
    ( 93 0.036 0.133 0.400 0.570 0.0390 0.3970) ; ]
    ( 94 0.042 0.042 0.648 0.733 0.0440 0.6460) ; ^
    ( 95 0.000 0.000 0.752 0.752 0.0000 0.7500) ; _
    ( 96 0.091 0.218 0.376 0.685 0.0890 0.3760) ; `
    (123 0.103 0.206 0.430 0.739 0.1030 0.4290) ; {
    (124 0.248 0.248 0.145 0.648 0.2500 0.1460) ; |
    (125 0.206 0.103 0.430 0.739 0.2060 0.4290) ; }
    (126 0.042 0.042 0.685 0.776 0.0440 0.6860) ; ~
  )
)

(setq *atj:normal-table*
  '(
    ( 65 0.048 0.048 0.921 1.018 0.0480 0.9210) ; A
    ( 66 0.164 0.097 0.782 1.042 0.1640 0.7820) ; B
    ( 67 0.091 0.073 0.909 1.073 0.0910 0.9090) ; C
    ( 68 0.164 0.079 0.824 1.067 0.1640 0.8240) ; D
    ( 69 0.164 0.115 0.691 0.970 0.1640 0.6910) ; E
    ( 70 0.170 0.036 0.655 0.861 0.1700 0.6550) ; F
    ( 71 0.085 0.133 0.885 1.103 0.0850 0.8850) ; G
    ( 72 0.164 0.164 0.800 1.127 0.1640 0.8000) ; H
    ( 73 0.164 0.164 0.200 0.527 0.1640 0.2000) ; I
    ( 74 0.018 0.139 0.515 0.673 0.0180 0.5150) ; J
    ( 75 0.164 0.018 0.806 0.988 0.1640 0.8060) ; K
    ( 76 0.170 0.030 0.648 0.848 0.1700 0.6480) ; L
    ( 77 0.200 0.133 1.006 1.333 0.1970 1.0060) ; M
    ( 78 0.121 0.206 0.879 1.206 0.1240 0.8790) ; N
    ( 79 0.091 0.152 0.879 1.121 0.0910 0.8780) ; O
    ( 80 0.164 0.061 0.733 0.958 0.1640 0.7330) ; P
    ( 81 0.091 0.176 0.879 1.145 0.0910 0.8810) ; Q
    ( 82 0.158 0.097 0.788 1.042 0.1580 0.7880) ; R
    ( 83 0.073 0.115 0.855 1.042 0.0730 0.8550) ; S
    ( 84 0.024 0.024 0.782 0.836 0.0270 0.7820) ; T
    ( 85 0.139 0.139 0.824 1.103 0.1390 0.8240) ; U
    ( 86 0.061 0.061 0.836 0.952 0.0580 0.8360) ; V
    ( 87 0.079 0.079 1.236 1.394 0.0790 1.2360) ; W
    ( 88 0.030 0.030 0.861 0.921 0.0300 0.8610) ; X
    ( 89 0.024 0.024 0.848 0.903 0.0270 0.8480) ; Y
    ( 90 0.061 0.079 0.709 0.848 0.0610 0.7090) ; Z
    ( 97 0.061 0.061 0.673 0.794 0.0610 0.6730) ; a
    ( 98 0.097 0.073 0.685 0.855 0.0970 0.6850) ; b
    ( 99 0.055 0.061 0.655 0.770 0.0550 0.6550) ; c
    (100 0.048 0.121 0.685 0.855 0.0480 0.6850) ; d
    (101 0.061 0.085 0.655 0.800 0.0610 0.6550) ; e
    (102 0.036 0.036 0.485 0.558 0.0360 0.4850) ; f
    (103 0.048 0.115 0.667 0.830 0.0480 0.6670) ; g
    (104 0.091 0.121 0.636 0.848 0.0910 0.6360) ; h
    (105 0.085 0.103 0.200 0.388 0.0820 0.2000) ; i
    (106 0.030 0.115 0.358 0.503 0.0300 0.3580) ; j
    (107 0.097 0.042 0.667 0.806 0.0970 0.6670) ; k
    (108 0.079 0.036 0.339 0.455 0.0790 0.3390) ; l
    (109 0.091 0.115 1.024 1.230 0.0910 1.0240) ; m
    (110 0.091 0.121 0.630 0.842 0.0910 0.6300) ; n
    (111 0.048 0.079 0.691 0.818 0.0480 0.6910) ; o
    (112 0.097 0.073 0.691 0.861 0.0970 0.6910) ; p
    (113 0.055 0.115 0.679 0.848 0.0550 0.6790) ; q
    (114 0.109 0.055 0.418 0.582 0.1090 0.4180) ; r
    (115 0.036 0.067 0.618 0.721 0.0360 0.6180) ; s
    (116 0.055 0.055 0.497 0.606 0.0550 0.4970) ; t
    (117 0.091 0.121 0.636 0.848 0.0910 0.6360) ; u
    (118 0.036 0.042 0.679 0.758 0.0360 0.6790) ; v
    (119 0.055 0.055 1.030 1.139 0.0550 1.0300) ; w
    (120 0.036 0.036 0.709 0.782 0.0360 0.7090) ; x
    (121 0.030 0.055 0.667 0.752 0.0300 0.6670) ; y
    (122 0.055 0.061 0.552 0.667 0.0550 0.5520) ; z
    ( 49 0.061 0.158 0.364 0.582 0.0610 0.3640) ; 1
    ( 50 0.036 0.091 0.721 0.848 0.0360 0.7210) ; 2
    ( 51 0.061 0.121 0.752 0.933 0.0610 0.7520) ; 3
    ( 52 0.012 0.085 0.861 0.958 0.0120 0.8610) ; 4
    ( 53 0.103 0.073 0.733 0.909 0.1030 0.7330) ; 5
    ( 54 0.073 0.073 0.739 0.885 0.0730 0.7390) ; 6
    ( 55 0.012 0.036 0.691 0.739 0.0120 0.6910) ; 7
    ( 56 0.109 0.109 0.739 0.958 0.1090 0.7390) ; 8
    ( 57 0.073 0.085 0.752 0.909 0.0730 0.7520) ; 9
    ( 48 0.085 0.085 0.824 0.994 0.0850 0.8240) ; 0
    ( 33 0.127 0.127 0.176 0.436 0.1290 0.1780) ; !
    ( 34 0.139 0.085 0.497 0.727 0.1420 0.4980) ; "
    ( 35 0.097 0.097 1.055 1.255 0.1000 1.0520) ; #
    ( 36 0.109 0.109 0.824 1.042 0.1100 0.8250) ; $
    ( 37 0.097 0.097 1.491 1.691 0.1000 1.4880) ; %
    ( 38 0.097 0.097 1.188 1.388 0.1000 1.1850) ; &
    ( 39 0.139 0.030 0.218 0.394 0.1420 0.2180) ; '
    ( 40 0.103 0.267 0.418 0.788 0.1030 0.4200) ; (
    ( 41 0.267 0.103 0.418 0.788 0.1030 0.4200) ; )
    ( 42 0.067 0.067 0.661 0.794 0.0650 0.6610) ; *
    ( 43 0.097 0.097 0.679 0.879 0.1000 0.6780) ; +
    ( 44 0.036 0.133 0.218 0.388 0.0360 0.2180) ; ,
    ( 45 0.097 0.097 0.400 0.594 0.1000 0.4000) ; -
    ( 46 0.073 0.121 0.182 0.376 0.0730 0.1820) ; .
    ( 47 0.152 0.152 0.570 0.867 0.1500 0.5690) ; /
    ( 58 0.073 0.121 0.188 0.382 0.0730 0.1850) ; :
    ( 59 0.073 0.121 0.188 0.382 0.0730 0.1850) ; ASCII 59
    ( 60 0.097 0.097 0.679 0.879 0.1000 0.6800) ; <
    ( 61 0.097 0.097 0.679 0.879 0.1000 0.6780) ; =
    ( 62 0.097 0.097 0.679 0.879 0.1000 0.6800) ; >
    ( 63 0.097 0.097 0.661 0.861 0.1000 0.6620) ; ?
    ( 64 0.061 0.061 1.327 1.448 0.0440 1.3280) ; @
    ( 91 0.139 0.030 0.400 0.570 0.1390 0.3970) ; [
    ( 92 0.152 0.152 0.436 0.733 0.1500 0.4350) ; ASCII 92
    ( 93 0.036 0.133 0.400 0.570 0.0390 0.3970) ; ]
    ( 94 0.042 0.042 0.648 0.733 0.0440 0.6460) ; ^
    ( 95 0.000 0.000 0.752 0.752 0.0000 0.7500) ; _
    ( 96 0.139 0.321 0.218 0.685 0.1420 0.2180) ; `
    (123 0.103 0.206 0.430 0.739 0.1030 0.4290) ; {
    (124 0.248 0.248 0.145 0.648 0.2500 0.1460) ; |
    (125 0.206 0.103 0.430 0.739 0.2060 0.4290) ; }
    (126 0.042 0.042 0.685 0.776 0.0440 0.6860) ; ~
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
    ("GUIDE_BLUE"   "JKR Guide / Destination (White on Blue - Normal)"     "NORMAL" "BLUE"   "WHITE"  "WHITE"  "TITLE" 0.75 "AUTO8"   "ATJ 2B Guide | LLMNORMA | HIP")
    ("STREET_NAME"  "Local Street Name (Yellow on Blue - Normal)"          "NORMAL" "BLUE"   "YELLOW" "WHITE"  "UPPER" 0.75 "AUTO8"   "ATJ 2B 1C.3.1 | LLMNORMA | HIP")
    ("LLM_GREEN"    "LLM Expressway Guide (White on Green - Normal)"       "NORMAL" "GREEN"  "WHITE"  "WHITE"  "TITLE" 0.75 "AUTO8"   "LLM T1/07 | LLMNORMA | HIP")
    ("RM5_MAND"     "RM 5-7 Mandatory Board (White on Blue - Narrow)"      "NARROW" "BLUE"   "WHITE"  "WHITE"  "UPPER" 0.75 "FIXED40" "ATJ 2A RM 5-7 | LLMNARRO | HIP")
    ("WD46_AWAS"    "WD 46 AWAS Hazard Board (White on Red - Narrow)"      "NARROW" "RED"    "WHITE"  "WHITE"  "UPPER" 0.80 "AUTO8"   "ATJ 2A WD 46 | LLMNARRO | HIP")
    ("WD49_WARN"    "WD 49-50 Peringatan Warning (Black on Yellow - Nar)"  "NARROW" "YELLOW" "BLACK"  "BLACK"  "UPPER" 0.75 "AUTO8"   "ATJ 2A WD 49-50 | LLMNARRO | HIP")
    ("WD51_CAM"     "WD 51 Camera Zone (Black on Yellow - Narrow)"         "NARROW" "YELLOW" "BLACK"  "BLACK"  "UPPER" 1.00 "PCT2"    "ATJ 2A WD 51 | LLMNARRO | HIP")
    ("INFO_1_SVC"   "Info 1: General Services (White on Blue - Normal)"    "NORMAL" "BLUE"   "WHITE"  "WHITE"  "TITLE" 0.75 "AUTO8"   "ATJ 2B T2.4 #1 | LLMNORMA | HIP")
    ("INFO_2_REC"   "Info 2: Recreational/Heritage (White on Brown)"       "NORMAL" "BROWN"  "WHITE"  "WHITE"  "TITLE" 0.75 "AUTO8"   "ATJ 2B T2.4 #2 | LLMNORMA | HIP")
    ("INFO_3_HSG"   "Info 3: Housing Estate / Taman (Blue on White)"       "NORMAL" "WHITE"  "BLUE"   "BLUE"   "TITLE" 0.75 "AUTO8"   "ATJ 2B T2.4 #3 | LLMNORMA | HIP")
    ("INFO_4_RIV"   "Info 4: River Name / Sungai (Green on White)"         "NORMAL" "WHITE"  "GREEN"  "GREEN"  "TITLE" 0.75 "AUTO8"   "ATJ 2B T2.4 #4 | LLMNORMA | HIP")
    ("INFO_5_TWN"   "Info 5: Town / Village Name (Black on White)"         "NORMAL" "WHITE"  "BLACK"  "BLACK"  "TITLE" 0.75 "AUTO8"   "ATJ 2B T2.4 #5 | LLMNORMA | HIP")
    ("INFO_6_GOV"   "Info 6: Government Building (Yellow on Green)"        "NORMAL" "GREEN"  "YELLOW" "YELLOW" "UPPER" 0.75 "AUTO8"   "ATJ 2B T2.4 #6 | LLMNORMA | HIP")
    ("INFO_7_PRM"   "Info 7: Govt Related / KLIA (Green on White)"         "NORMAL" "WHITE"  "GREEN"  "GREEN"  "UPPER" 0.75 "AUTO8"   "ATJ 2B T2.4 #7 | LLMNORMA | HIP")
    ("INFO_8_MSG"   "Info 8: Advice Message (Black on Yellow - Normal)"    "NORMAL" "YELLOW" "BLACK"  "BLACK"  "UPPER" 0.75 "AUTO8"   "ATJ 2B T2.4 #8 | LLMNORMA | HIP")
    ("INFO_9_WRN"   "Info 9: Extreme Hazard Warning (White on Red)"        "NORMAL" "RED"    "WHITE"  "WHITE"  "UPPER" 0.75 "AUTO8"   "ATJ 2B T2.4 #9 | LLMNORMA | HIP")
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

;; Returns (k1 k2 w1 W ttfGx0 ttfInkW) for ASCII code in fontMode ("NARROW" or "NORMAL")
(defun atj:char-metrics (code fontMode / rec)
  (if (= (strcase (if fontMode fontMode "NARROW")) "NORMAL")
    (progn
      (setq rec (assoc code *atj:normal-table*))
      (if rec (cdr rec) '(0.073 0.073 0.654 0.800 0.0730 0.6540))
    )
    (progn
      (setq rec (assoc code *atj:narrow-table*))
      (if rec (cdr rec) '(0.061 0.061 0.500 0.622 0.0610 0.5000))
    )
  )
)

;; Resolves active ATJ TrueType TextStyle name for fontMode
(defun atj:style-for-mode (fontMode)
  (if (= (strcase (if fontMode fontMode "NARROW")) "NORMAL")
    *atj:style-normal*
    *atj:style-narrow*
  )
)

;; Calibrates live TEXT height multiplier via (textbox) so uppercase 'H' renders at exact H mm
(defun atj:style-cap-scale (styleName / cached tb liveH scl)
  (if (setq cached (assoc styleName *atj:capscale-cache*))
    (cdr cached)
    (progn
      (setq tb (vl-catch-all-apply
                 'textbox
                 (list (list '(0 . "TEXT") (cons 7 styleName) '(40 . 1000.0) '(1 . "H")))))
      (setq scl
        (if (and tb (not (vl-catch-all-error-p tb)) (listp tb) (car tb) (cadr tb))
          (progn
            (setq liveH (- (float (cadadr tb)) (float (cadar tb))))
            (if (and (> liveH 400.0) (< liveH 1600.0))
              (/ 1000.0 liveH)
              1.0
            )
          )
          1.0
        )
      )
      (setq *atj:capscale-cache* (cons (cons styleName scl) *atj:capscale-cache*))
      scl
    )
  )
)

;; Checks whether a string contains descender characters (g, j, p, q, y, etc.)
(defun atj:has-descender-p (str / n i code hit)
  (setq n (if str (strlen str) 0) i 1 hit nil)
  (while (and (not hit) (<= i n))
    (setq code (ascii (substr str i 1)))
    (if (member code '(103 106 112 113 121 40 41 44 59))
      (setq hit T)
    )
    (setq i (1+ i))
  )
  hit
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

;; Multi-word line length (automatic ATJ 2A inter-word gap = 1.0 * H)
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

;; Official JKR "say ___ mm" 5mm rounding (Pages 97-100)
(defun atj:say-5mm (val)
  (atj:ceil-to val 5.0)
)

;; ============================================================================
;; 5. LAYER, XDATA & MOSAIC TILE HELPERS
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

;; Draws a single JKR Mosaic Tile [tx0..tx1] x [ty0..ty1]
(defun atj:draw-mosaic-tile (tx0 ty0 tx1 ty1 mode tagId / bCol sEnt bEnt out)
  (setq out nil)
  (atj:ensure-layer "ATJ-MOSAIC" 8)
  (if (= mode "BLUE")
    (progn
      (setq bCol (atj:color-def "BLUE"))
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
;; 6. AUTOMATIC ATJ TRUETYPE CHARACTER & LINE PLACER (LLMNARRO / LLMNORMA)
;;    Places native AutoCAD TEXT entities using ATJ_LLM_NARROW / ATJ_LLM_NORMAL,
;;    stepping every character automatically by its exact ATJ mosaic width W_i*H
;;    and centering its ink inside [tileX + k1_i*H .. tileX + (k1_i + w1_i)*H]!
;; ============================================================================

;; Places a single TrueType character inside its JKR Mosaic Tile starting at (tileX, baseY)
(defun atj:place-ttf-char (code tileX baseY H fontMode colPair layName tagId
                           / ch styleName capScl dxfH m k1 w1 ttfGx0 ttfInkW
                             targetCenterX tb tbMidX insX tEnt)
  (setq ch            (chr code)
        styleName     (atj:style-for-mode fontMode)
        capScl        (atj:style-cap-scale styleName)
        dxfH          (* (float H) capScl)
        m             (atj:char-metrics code fontMode)
        k1            (float (nth 0 m))
        w1            (float (nth 2 m))
        ttfGx0        (float (if (nth 4 m) (nth 4 m) k1))
        ttfInkW       (float (if (nth 5 m) (nth 5 m) w1))
        targetCenterX (+ (float tileX) (* (+ k1 (* 0.5 w1)) (float H)))
        tb            (vl-catch-all-apply
                        'textbox
                        (list (list '(0 . "TEXT") (cons 7 styleName) (cons 40 dxfH) (cons 1 ch)))))
  (if (and tb (not (vl-catch-all-error-p tb)) (listp tb) (car tb) (cadr tb)
           (> (- (float (caadr tb)) (float (caar tb))) 1e-4))
    (setq tbMidX (* 0.5 (+ (float (caar tb)) (float (caadr tb))))
          insX   (- targetCenterX tbMidX))
    (setq insX   (- targetCenterX (* (+ ttfGx0 (* 0.5 ttfInkW)) (float H))))
  )
  (if (entmake
        (list
          '(0 . "TEXT")
          '(100 . "AcDbEntity")
          (cons 8 layName)
          (cons 62 (car colPair))
          (cons 420 (cdr colPair))
          '(100 . "AcDbText")
          (list 10 (float insX) (float baseY) 0.0)
          (cons 40 (float dxfH))
          (cons 1 ch)
          '(50 . 0.0)
          '(41 . 1.0)
          '(51 . 0.0)
          (cons 7 styleName)
          '(71 . 0)
          '(72 . 0)
          '(100 . "AcDbText")
          '(73 . 0)
        )
      )
    (progn
      (setq tEnt (entlast))
      (if tagId (atj:attach-xdata tEnt (list tagId "GLYPH")))
      tEnt
    )
    nil
  )
)

;; Places an entire single- or multi-word line using LLMNARRO / LLMNORMA TrueType TEXT
;; with 100% automatic JKR ATJ 2A mosaic spacing and 1.0*H inter-word spacing!
(defun atj:place-ttf-line (line basePt H fontMode colorKey layName drawMosaic tagId
                           / clean words totalLen curX baseY w n i code m1 m
                             tileX tx0 tx1 mBoxY1 mBoxY2 colPair tEnt ents tEnts fullTiles)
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
              (setq code (ascii (substr w i 1))
                    m    (atj:char-metrics code fontMode))

              ;; Optional per-character JKR Mosaic Tile (drawn BEFORE TEXT so SOLID tile sits behind!)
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

              ;; Place LLM TrueType character TEXT aligned precisely to its JKR mosaic slot
              (if (setq tEnt (atj:place-ttf-char code tileX baseY H fontMode colPair layName tagId))
                (setq ents (cons tEnt ents))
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

;; Backwards-compatible alias so any external caller using atj:place-vector-line uses the TTF engine
(defun atj:place-vector-line (line basePt H fontMode colorKey layName drawMosaic tagId)
  (atj:place-ttf-line line basePt H fontMode colorKey layName drawMosaic tagId)
)

;; ============================================================================
;; 7. OFFICIAL JKR PAGES 97-100 STEP-BY-STEP CALCULATION & DETAIL SHEET DRAFTER
;; ============================================================================

(defun atj:format-jkr-calc (word H fontMode / clean n i ch code m wTerms tStr sumW k1 k2 cFirst cLast
                                              netFactor exactL sayL Hu Hb exactHm sayHm fLabel fontFile swJoin lines)
  (setq clean (atj:clean-str word))
  (if (= clean "") (setq clean "TAMPIN"))
  (setq fLabel   (if (= (strcase fontMode) "NORMAL") "NORMAL (LLMNORMAL_C.ttf)" "NARROW (LLMNARRO_0.ttf)")
        fontFile (if (= (strcase fontMode) "NORMAL") "ATJ_LLM_NORMAL" "ATJ_LLM_NARROW")
        n        (strlen clean)
        wTerms   nil
        sumW     0.0
        i        1)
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

  (setq swJoin "")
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
      (strcat "LETTER TYPE - " fLabel " [Style: " fontFile "]")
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
                                                      lx0 lx1 ly0 ly1 mtStr mkDim)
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
  (atj:place-ttf-line clean (list x0 y0) H fontMode "WHITE" "ATJ-SIGN-TEXT" "BLUE" nil)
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

  ;; 2. Right Side: Single-Character JKR Dimensioned Mosaic Diagram (W, W1, k1, k2, H, Hu, Hb)
  (setq tileX (+ x0 (max (* 4.0 H) (+ (cdr (assoc "L" calc)) (* 1.8 H))))
        tileY y0
        tx0   tileX
        tx1   (+ tileX (* W H))
        ty0   (- tileY (* 0.364 H))
        ty1   (+ tileY (* 1.085 H))
        lx0   (+ tileX (* k1 H))
        lx1   (+ lx0   (* w1 H))
        ly0   tileY
        ly1   (+ tileY H))

  (atj:draw-mosaic-tile tx0 ty0 tx1 ty1 "BLUE" nil)
  (atj:place-ttf-char code1 tx0 tileY H fontMode (atj:color-def "WHITE") "ATJ-SIGN-TEXT" nil)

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
          '(71 . 1)
          (cons 1 mtStr)))
  calc
)

;; ============================================================================
;; 8. ROUNDED RECTANGLE, ARROW & AUTOMATIC ATJ SIGNBOARD BUILDER
;; ============================================================================

(defun atj:calc-sign-dims (presetId rawLines H autoCase arrowDir
                           / preset fontMode caseMode gapF lines l cleanL
                             nLines idx lineH lastLineH botDesc lw maxLineW totalTxtH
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

  (setq nLines (length lines) maxLineW 0.0 totalTxtH 0.0 lastLineH (float H) idx 0)
  (foreach l lines
    (setq lineH     (if (and (= (strcase presetId) "WD46_AWAS") (> idx 0))
                      (* 0.75 (float H))
                      (float H))
          lastLineH lineH
          lw        (atj:say-5mm (atj:calc-line-len l lineH fontMode))
          maxLineW  (max maxLineW lw)
          totalTxtH (+ totalTxtH lineH)
          idx       (1+ idx))
  )
  (setq botDesc  (if (atj:has-descender-p (last lines)) (* 0.292 lastLineH) 0.0)
        marginX  (* 0.75 (float H))
        marginY  (* 0.75 (float H))
        lineGap  (* gapF (float H))
        arrowDir (strcase (if arrowDir arrowDir "NONE"))
        arrowPad (if (member arrowDir '("LEFT" "RIGHT")) (* 1.65 (float H)) 0.0)
        innerW   (+ maxLineW arrowPad (* 2.0 marginX))
        innerH   (+ totalTxtH botDesc (* (max 0 (1- nLines)) lineGap) (* 2.0 marginY)))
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
     lines l cleanL maxLineW lineWidths lw nLines idx lineH lastLineH botDesc lineHs totalTxtH
     marginX marginY lineGap arrowPad innerW innerH Lmax B C R panW panH
     x0 y0 bgCol txtCol brdCol outerEnt borderEnt hatchEnt tagId
     blockH curY lStartX areaM2 specText specEnt oldOs oldCmd)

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
        lastLineH  (float H)
        idx        0)
  (foreach l lines
    (setq lineH     (if (and (= (strcase presetId) "WD46_AWAS") (> idx 0))
                      (* 0.75 (float H))
                      (float H))
          lastLineH lineH
          lw        (atj:calc-line-len l lineH fontMode))
    (setq lineHs     (append lineHs (list lineH))
          lineWidths (append lineWidths (list lw))
          maxLineW   (max maxLineW (atj:say-5mm lw))
          totalTxtH  (+ totalTxtH lineH)
          idx        (1+ idx))
  )

  (setq botDesc  (if (atj:has-descender-p (last lines)) (* 0.292 lastLineH) 0.0)
        marginX  (* 0.75 (float H))
        marginY  (* 0.75 (float H))
        lineGap  (* gapF (float H))
        arrowDir (strcase (if arrowDir arrowDir "NONE"))
        arrowPad (if (member arrowDir '("LEFT" "RIGHT")) (* 1.65 (float H)) 0.0)
        innerW   (+ maxLineW arrowPad (* 2.0 marginX))
        innerH   (+ totalTxtH botDesc (* (max 0 (1- nLines)) lineGap) (* 2.0 marginY)))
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

  ;; 4. Place All LLM TrueType Lettering Lines (centered vertically including descender balance!)
  (setq blockH (+ totalTxtH botDesc (* (max 0 (1- nLines)) lineGap))
        curY   (+ y0 (* 0.5 (+ panH blockH))))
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
    (atj:place-ttf-line (nth idx lines) (list lStartX curY) lineH fontMode txtKey "ATJ-SIGN-TEXT" nil tagId)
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
