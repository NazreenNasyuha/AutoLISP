;;; ==========================================================================
;;; SYSTEM      : Civil & Infrastructure CAD Automation Suite
;;; MODULE      : load-all.lsp
;;; COMMAND     : LOADALL
;;; DESCRIPTION : Dynamic Folder-Scanning Master Loader & Command Directory
;;;               (Auto-loads jrk-core.lsp, atj-glyphs.lsp, atj-core.lsp + ALL 35 Command Modules)
;;; AUTHOR      : Professional Infrastructure CAD Automation
;;; COMPATIBILITY: Universal (AutoCAD, AutoCAD LT 2024+, GstarCAD, ZWCAD, BricsCAD)
;;; ==========================================================================

(vl-load-com)

(defun c:loadall ( / *error* oldCmd dir userProfile candidateDirs d p
                     rawFiles files loaded failed f fullPath )
  (setq oldCmd (getvar "CMDECHO"))
  (setvar "CMDECHO" 0)

  (defun *error* (msg)
    (if oldCmd (setvar "CMDECHO" oldCmd))
    (if (and msg (not (member (strcase msg) '("CONSOLE BREAK" "FUNCTION CANCELLED" "QUIT / EXIT ABORT"))))
      (princ (strcat "\n[AutoLISP Suite] Load error: " msg)))
    (princ))

  ;; =========================================================================
  ;; 1. TEAM-PROOF DIRECTORY RESOLUTION
  ;; =========================================================================
  (setq dir "")
  (setq userProfile (getenv "USERPROFILE"))

  ;; Check all standard Desktop & local folder structures automatically
  (setq candidateDirs
    (append
      (if userProfile
        (list
          (strcat userProfile "\\Desktop\\AutoLISP 2.0\\AutoLISP 2.0\\LISPS\\")
          (strcat userProfile "\\Desktop\\AutoLISP 2.0\\LISPS\\")
          (strcat userProfile "\\Desktop\\AutoLISP 2.0\\AutoLISP 2.0\\LISP\\")
          (strcat userProfile "\\Desktop\\AutoLISP 2.0\\LISP\\")
          (strcat userProfile "\\Desktop\\AutoLISP 2.0\\AutoLISP 2.0\\")
          (strcat userProfile "\\Desktop\\AutoLISP 2.0\\")
          (strcat userProfile "\\Desktop\\AutoLISP\\LISPS\\")
          (strcat userProfile "\\Desktop\\AutoLISP\\")
          (strcat userProfile "\\Desktop\\AutoLISP 1.0\\LISPS\\")
          (strcat userProfile "\\Desktop\\AutoLISP 1.0\\")
        )
        nil
      )
      (if (setq p (findfile "load-all.lsp"))
        (if (vl-filename-directory p)
          (list
            (strcat (vl-filename-directory p) "\\LISPS\\")
            (strcat (vl-filename-directory p) "\\LISP\\")
            (strcat (vl-filename-directory p) "\\")
          )
          nil
        )
        nil
      )
      (if (/= (getvar "DWGPREFIX") "")
        (list
          (strcat (getvar "DWGPREFIX") "LISPS\\")
          (strcat (getvar "DWGPREFIX") "LISP\\")
          (getvar "DWGPREFIX")
        )
        nil
      )
    )
  )

  ;; Pick the first directory that contains pipec.lsp (or any .lsp scripts)
  (foreach d candidateDirs
    (if (and (= dir "")
             (or (findfile (strcat d "pipec.lsp"))
                 (> (length (vl-remove-if
                              '(lambda (x) (= (strcase x) "LOAD-ALL.LSP"))
                              (vl-directory-files d "*.lsp" 1)))
                    0)))
      (setq dir d)
    )
  )

  ;; =========================================================================
  ;; 2. DYNAMIC FOLDER SCANNER (Loads EVERY *.lsp file in the folder!)
  ;; =========================================================================
  (setq rawFiles (if (/= dir "") (vl-directory-files dir "*.lsp" 1) nil))

  ;; Exclude load-all.lsp itself and ensure core kernels load FIRST
  (if rawFiles
    (progn
      (setq files
        (vl-sort
          (vl-remove-if
            '(lambda (x)
               (or (= (strcase x) "LOAD-ALL.LSP")
                   (= (strcase x) "JRK-CORE.LSP")
                   (= (strcase x) "ATJ-GLYPHS.LSP")
                   (= (strcase x) "ATJ-CORE.LSP")))
            rawFiles)
          '<
        )
      )
      (if (member "ATJ-CORE.LSP" (mapcar 'strcase rawFiles))
        (setq files (cons "atj-core.lsp" files))
      )
      (if (member "ATJ-GLYPHS.LSP" (mapcar 'strcase rawFiles))
        (setq files (cons "atj-glyphs.lsp" files))
      )
      (if (member "JRK-CORE.LSP" (mapcar 'strcase rawFiles))
        (setq files (cons "jrk-core.lsp" files))
      )
    )
  )

  ;; Fallback list (Core Kernels + All 35 Command Modules) if CAD Support Path is used without dir
  (if (null files)
    (setq files '(
      "jrk-core.lsp"
      "atj-glyphs.lsp"
      "atj-core.lsp"
      "atjbatch.lsp"
      "atjfill.lsp"
      "atjsign.lsp"
      "atjword.lsp"
      "catchmentarea.lsp"
      "csvextract.lsp"
      "csvupdate.lsp"
      "epalink.lsp"
      "epanode.lsp"
      "ewfill.lsp"
      "getallaream.lsp"
      "getarea.lsp"
      "getareaacre.lsp"
      "getareaha.lsp"
      "getaream.lsp"
      "getlength.lsp"
      "guidemiddle.lsp"
      "guideoffset.lsp"
      "mathsim.lsp"
      "mitsplat.lsp"
      "pipec.lsp"
      "pipechouse.lsp"
      "r180.lsp"
      "rebardim.lsp"
      "repsim.lsp"
      "roadsec.lsp"
      "setout.lsp"
      "sewpipec.lsp"
      "sewsection.lsp"
      "slp.lsp"
      "stairbar.lsp"
      "tbox.lsp"
      "tmerge.lsp"
      "torient.lsp"
      "tseq.lsp"
    ))
  )

  ;; =========================================================================
  ;; 3. BATCH LOADING ENGINE
  ;; =========================================================================
  (setq loaded 0 failed 0)
  (foreach f files
    (setq fullPath (if (/= dir "") (strcat dir f) f))
    (if (not (findfile fullPath))
      (setq fullPath (findfile f)))
    (if (and fullPath (findfile fullPath))
      (if (vl-catch-all-error-p (vl-catch-all-apply 'load (list fullPath)))
        (progn
          (princ (strcat "\n  [FAILED] " f))
          (setq failed (1+ failed)))
        (progn
          (setq loaded (1+ loaded))))
      (progn
        (princ (strcat "\n  [NOT FOUND] " f))
        (setq failed (1+ failed)))))

  (setvar "CMDECHO" (if oldCmd oldCmd 1))

  ;; =========================================================================
  ;; 4. SUMMARY BANNER & COMPLETE COMMAND DIRECTORY
  ;; =========================================================================
  (princ "\n================================================================")
  (princ "\n   CIVIL & INFRASTRUCTURE AUTOLISP AUTOMATION SUITE LOADED      ")
  (princ "\n================================================================")
  (if (/= dir "")
    (princ (strcat "\n  Folder: " dir))
  )
  (princ (strcat "\n  Status: " (itoa loaded) " scripts loaded automatically"))
  (if (> failed 0) (princ (strcat " (" (itoa failed) " failed)")))
  (princ "\n----------------------------------------------------------------")
  (princ "\n  COMMAND        DESCRIPTION")
  (princ "\n  ------------   -----------------------------------------------")
  (princ "\n  ATJBATCH       Batch CSV signage schedule to ATJ 2A/2B CAD grid")
  (princ "\n  ATJCALC        ATJ 2A mosaic length & ATJ 2B App C QA/QC audit")
  (princ "\n  ATJFILL        Edit & auto-resize ATJ signs or fill legacy box")
  (princ "\n  ATJGLYPHS      Dump full zero-TTF ATJ vector alphabet specimen")
  (princ "\n  ATJSIGN        Interactive DCL JKR ATJ 2A/2B vector sign maker")
  (princ "\n  ATJWORD        Zero-TTF ATJ 2A vector letter-block word placer")
  (princ "\n  CATCHMENTAREA  4-corner house/road catchment divider with ridge")
  (princ "\n  CSVEXTRACT     Round-trip CAD callout to Web Bridge CSV exporter")
  (princ "\n  CSVUPDATE      Smart Excel CSV injector (Red Missing / Blue Dup)")
  (princ "\n  EPALINK        Auto-label & update EPANET pipes (Hex + L/Q/Vs/HL)")
  (princ "\n  EPANODE        Auto-label & update EPANET nodes (HSL, Q, RP)")
  (princ "\n  EWFILL         Earthwork & road proposed level gap interpolator")
  (princ "\n  GETALLAREAM    Batch sum multiple polylines into total m2 + label")
  (princ "\n  GETAREA        Extract polyline area (mm2 / m2 / ha / acres)")
  (princ "\n  GETAREAACRE    Extract polyline area in acres (ac) + centroid text")
  (princ "\n  GETAREAHA      Extract polyline area in hectares (ha) + centroid text")
  (princ "\n  GETAREAM       Extract polyline area in square meters (m2) + text")
  (princ "\n  GETLENGTH      Cumulative path distance measurement to clipboard")
  (princ "\n  GUIDEMIDDLE    4-corner road centerline generator with extension")
  (princ "\n  GUIDEOFFSET    Trace closed boundary and generate offset guide")
  (princ "\n  MATHSIM        In-place numerical math & level delta adjuster")
  (princ "\n  MITSPLAT       MiTS earthwork platform generator (batch pockets)")
  (princ "\n  PIPEC          Road drain generator with sumps & SIL00.00 MLeader")
  (princ "\n  PIPECHOUSE     Residential drain generator with live 30m ruler")
  (princ "\n  R180           Universal 180-deg true-middle flipper (1-click/multi)")
  (princ "\n  REBARDIM       4-circle rebar X-spider detail callout (T10-300)")
  (princ "\n  REPSIM         Replace similar text + Canva/Word Style Painter")
  (princ "\n  ROADSEC        Automated road longitudinal section from polyline")
  (princ "\n  SETOUT         Auto grid-to-column center setting-out dimensions")
  (princ "\n  SEWPIPEC       Sewer network generator with manholes & MH MLeader")
  (princ "\n  SEWSECTION     Sewer longitudinal profile & schedule generator")
  (princ "\n  SLP            Slope semicircle layout generator (open & closed)")
  (princ "\n  STAIRBAR       Auto staircase rebar Rectangular Array along line")
  (princ "\n  TBOX           Block counter with true size & circled numbering")
  (princ "\n  TMERGE         High-speed split survey level text merger")
  (princ "\n  TORIENT        Universal orientation tool (Blocks/MText/Text/Lines)")
  (princ "\n  TSEQ           Smart discipline-aware ID sequencer (Drains & MHs)")
  (princ "\n================================================================")
  (princ "\n  Type any command above to run. Run LOADALL to reload suite.")
  (princ "\n================================================================\n")
  (princ)
)

;; Auto-run on file load
(c:loadall)