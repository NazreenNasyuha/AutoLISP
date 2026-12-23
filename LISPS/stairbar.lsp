;;; ==========================================================================
;;; SYSTEM      : Civil & Structural CAD Automation Suite
;;; MODULE      : LISPS/stairbar.lsp
;;; COMMAND     : STAIRBAR (Aliases: SREBAR, REBARARR, ARRBAR)
;;; DESCRIPTION : Automated Staircase & Slab Transverse Distribution Rebar
;;;               Generator using True Rotated AutoCAD Rectangular Arrays
;;;               - Click any segment of a rebar LINE or multi-segment
;;;                 LWPOLYLINE (e.g. inclined stair waist, 500mm U-bar lap,
;;;                 or horizontal landing bar on "JRK-REBAR")
;;;               - Click concrete side -> places solid rebar section dots
;;;                 tangent to the selected bar face
;;;               - Generates a true associative AutoCAD "Array (Rectangular)"
;;;                 rotated along the exact bar slope (Rows = 1, Row spacing = 1,
;;;                 Columns = auto-calculated, Column spacing = 300 / custom)
;;;               - Continuous multi-segment loop to detail an entire staircase
;;;                 flight & landings in seconds
;;; COMPATIBILITY: AutoCAD 2018-2026, AutoCAD LT 2024+, GstarCAD, ZWCAD, BricsCAD
;;; ==========================================================================

(vl-load-com)

;; Persistent session settings (defaults tuned to JRK Staircase Detail Template)
(if (null *sbar:spacing*)   (setq *sbar:spacing*   300.0))    ; e.g. T10-300 (300mm c/c)
(if (null *sbar:dotDia*)    (setq *sbar:dotDia*    20.0))     ; rebar dot OD in mm (radius 10 default; asked at start)
(if (null *sbar:edgeClear*) (setq *sbar:edgeClear* 50.0))     ; min end clearance from bends
(if (null *sbar:alignMode*) (setq *sbar:alignMode* "Center")) ; "Center" or "Start"
(if (null *sbar:layerMode*) (setq *sbar:layerMode* "MATCH"))  ; "MATCH" picked bar layer or custom

(defun c:stairbar ( / *error* oldCmd oldOs oldAssoc ucsChanged undoOpen
                      ;; --- helpers ---
                      sb:get-poly-verts sb:closest-segment sb:measure-dot-dia
                      sb:make-rebar-donut sb:create-rect-array
                      ;; --- loop state ---
                      keepGoing sel ent ed pickUcs pickWcs segInfo
                      p1 p2 segLen barHalfW targetLay sidePt
                      dx dy ux uy sideSign nx ny perpOff
                      usableLen numSpaces numCols startAlong
                      dot1X dot1Y dot1Wcs lastCreated
                      rVal kw dotSel dotEnt inStr e )

  (setq oldCmd      (getvar "CMDECHO")
        oldOs       (getvar "OSMODE")
        oldAssoc    (vl-catch-all-apply 'getvar '("ARRAYASSOCIATIVITY"))
        ucsChanged  nil
        undoOpen    nil
        lastCreated nil)
  (if (vl-catch-all-error-p oldAssoc) (setq oldAssoc nil))
  (setvar "CMDECHO" 0)

  (defun *error* (msg)
    (if ucsChanged
      (progn
        (if (boundp 'command-s)
          (vl-catch-all-apply '(lambda () (command-s "_.UCS" "_Previous")))
          (vl-catch-all-apply '(lambda () (command "_.UCS" "_Previous")))
        )
        (setq ucsChanged nil)
      )
    )
    (if undoOpen
      (progn
        (if (boundp 'command-s)
          (vl-catch-all-apply '(lambda () (command-s "_.UNDO" "_End")))
          (vl-catch-all-apply '(lambda () (command "_.UNDO" "_End")))
        )
        (setq undoOpen nil)
      )
    )
    (if oldAssoc (vl-catch-all-apply 'setvar (list "ARRAYASSOCIATIVITY" oldAssoc)))
    (if oldOs    (setvar "OSMODE" oldOs))
    (if oldCmd   (setvar "CMDECHO" oldCmd))
    (if (and msg (not (member (strcase msg) '("CONSOLE BREAK" "FUNCTION CANCELLED" "QUIT / EXIT ABORT"))))
      (princ (strcat "\n[STAIRBAR Error]: " msg))
    )
    (princ)
  )

  ;; =========================================================================
  ;; 1. GEOMETRIC & ENTITY EXTRACTION HELPERS
  ;; =========================================================================

  ;; Extracts 2D WCS vertex list + global half-width from LINE, LWPOLYLINE, or POLYLINE
  ;; Returns (list vertsWcs barHalfWidth isClosed) or nil
  (defun sb:get-poly-verts (ent / ed typ elev pts pair gWidth closed sub subEd vPt)
    (setq ed  (entget ent)
          typ (cdr (assoc 0 ed)))
    (cond
      ((= typ "LINE")
       (list (list (list (car (cdr (assoc 10 ed))) (cadr (cdr (assoc 10 ed))))
                   (list (car (cdr (assoc 11 ed))) (cadr (cdr (assoc 11 ed)))))
             0.0
             nil))

      ((= typ "LWPOLYLINE")
       (setq elev   (if (assoc 38 ed) (cdr (assoc 38 ed)) 0.0)
             gWidth (if (assoc 43 ed) (float (cdr (assoc 43 ed))) 0.0)
             closed (= (logand 1 (if (assoc 70 ed) (cdr (assoc 70 ed)) 0)) 1)
             pts    nil)
       (foreach pair ed
         (if (= (car pair) 10)
           (progn
             (setq vPt (trans (list (cadr pair) (caddr pair) elev) ent 0))
             (setq pts (cons (list (car vPt) (cadr vPt)) pts))
           )
         )
       )
       (setq pts (reverse pts))
       (if (>= (length pts) 2)
         (list pts (* 0.5 gWidth) closed)
         nil
       ))

      ((= typ "POLYLINE")
       (setq gWidth (if (assoc 40 ed) (float (cdr (assoc 40 ed))) 0.0)
             closed (= (logand 1 (if (assoc 70 ed) (cdr (assoc 70 ed)) 0)) 1)
             pts    nil
             sub    (entnext ent))
       (while (and sub (setq subEd (entget sub)) (/= (cdr (assoc 0 subEd)) "SEQEND"))
         (if (= (cdr (assoc 0 subEd)) "VERTEX")
           (progn
             (setq vPt (trans (cdr (assoc 10 subEd)) ent 0))
             (setq pts (cons (list (car vPt) (cadr vPt)) pts))
           )
         )
         (setq sub (entnext sub))
       )
       (setq pts (reverse pts))
       (if (>= (length pts) 2)
         (list pts (* 0.5 gWidth) closed)
         nil
       ))

      (t nil)
    )
  )

  ;; Finds the exact segment (p1 p2 segLen barHalfW) on ent closest to pickWcs
  ;; Also orients p1 -> p2 so p1 is the endpoint closer to pickWcs (helpful for Start mode!)
  (defun sb:closest-segment (ent pickWcs / data pts halfW closed n maxIdx i
                                           a b dx dy len2 tProj cx cy dist
                                           bestDist bestA bestB segLen)
    (setq data (sb:get-poly-verts ent))
    (if (null data)
      nil
      (progn
        (setq pts      (nth 0 data)
              halfW    (nth 1 data)
              closed   (nth 2 data)
              n        (length pts)
              maxIdx   (if closed n (1- n))
              bestDist 1e99
              i        0)
        (while (< i maxIdx)
          (setq a    (nth i pts)
                b    (nth (rem (1+ i) n) pts)
                dx   (- (car b) (car a))
                dy   (- (cadr b) (cadr a))
                len2 (+ (* dx dx) (* dy dy)))
          (if (> len2 1e-8)
            (progn
              (setq tProj (/ (+ (* (- (car pickWcs) (car a)) dx)
                                (* (- (cadr pickWcs) (cadr a)) dy))
                             len2)
                    tProj (max 0.0 (min 1.0 tProj))
                    cx    (+ (car a) (* tProj dx))
                    cy    (+ (cadr a) (* tProj dy))
                    dist  (distance (list (car pickWcs) (cadr pickWcs)) (list cx cy)))
              (if (< dist bestDist)
                (setq bestDist dist
                      bestA    a
                      bestB    b)
              )
            )
          )
          (setq i (1+ i))
        )
        (if (and bestA bestB)
          (progn
            (setq segLen (distance bestA bestB))
            ;; Orient p1 -> p2 from lower-left to upper-right (or from clicked end in Start mode)
            (if (= (strcase *sbar:alignMode*) "START")
              (if (> (distance pickWcs bestA) (distance pickWcs bestB))
                (setq a bestA bestA bestB bestB a)
              )
              (if (or (> (car bestA) (+ (car bestB) 1e-4))
                      (and (<= (abs (- (car bestA) (car bestB))) 1e-4)
                           (> (cadr bestA) (cadr bestB))))
                (setq a bestA bestA bestB bestB a)
              )
            )
            (list bestA bestB segLen halfW)
          )
          nil
        )
      )
    )
  )

  ;; Measures outer diameter of an existing rebar dot (DONUT LWPOLYLINE or CIRCLE)
  (defun sb:measure-dot-dia (ent / ed typ gw xs ys p span)
    (setq ed  (entget ent)
          typ (cdr (assoc 0 ed)))
    (cond
      ((= typ "CIRCLE")
       (* 2.0 (float (cdr (assoc 40 ed)))))
      ((= typ "LWPOLYLINE")
       (setq gw (if (assoc 43 ed) (float (cdr (assoc 43 ed)))
                  (if (assoc 40 ed) (float (cdr (assoc 40 ed))) 0.0))
             xs nil ys nil)
       (foreach p ed
         (if (= (car p) 10)
           (setq xs (cons (cadr p) xs)
                 ys (cons (caddr p) ys))
         )
       )
       (if (and xs ys)
         (progn
           (setq span (max (- (apply 'max xs) (apply 'min xs))
                           (- (apply 'max ys) (apply 'min ys))))
           (+ span gw)
         )
         nil
       ))
      (t nil)
    )
  )

  ;; Creates a solid-filled Rebar Donut (ID=0, OD=dia) at WCS (cx, cy) on layName
  (defun sb:make-rebar-donut (cx cy dia layName / rc gw)
    (setq rc (/ (float dia) 4.0)
          gw (/ (float dia) 2.0))
    (if (entmake
          (list
            '(0 . "LWPOLYLINE")
            '(100 . "AcDbEntity")
            (cons 8 layName)
            '(62 . 256) ; ByLayer (Red on JRK-REBAR)
            '(100 . "AcDbPolyline")
            '(90 . 2)
            '(70 . 1)
            (cons 43 gw)
            '(210 0.0 0.0 1.0)
            (list 10 (- (float cx) rc) (float cy)) '(42 . 1.0)
            (list 10 (+ (float cx) rc) (float cy)) '(42 . 1.0)
          )
        )
      (entlast)
      nil
    )
  )

  ;; Creates a true rotated AutoCAD Associative "Array (Rectangular)" along (ux, uy)
  ;; Matching JRK Staircase properties: Columns=numCols, Column spacing=spacing, Rows=1, Row spacing=1
  (defun sb:create-rect-array (dot1Wcs ux uy numCols spacing dia layName
                               / donutEnt ptX ptY ucsO ucsX ucsY afterEnt k px py fallbackList)
    (setq donutEnt (sb:make-rebar-donut (car dot1Wcs) (cadr dot1Wcs) dia layName))
    (cond
      ((null donutEnt) nil)
      ((<= numCols 1)  (list donutEnt)) ; Single bar on short stub
      (t
       ;; Ensure Associative Array mode is ON so AutoCAD creates "Array (Rectangular)"
       (if oldAssoc (vl-catch-all-apply 'setvar (list "ARRAYASSOCIATIVITY" 1)))

       ;; Build right-handed rotated UCS at dot1Wcs with +X along (ux, uy) and +Y at (-uy, ux)
       ;; Transform WCS -> active UCS before passing points to _.UCS _3 so non-World UCS never shifts!
       (setq ptX  (list (+ (car dot1Wcs) (* 1000.0 ux))
                        (+ (cadr dot1Wcs) (* 1000.0 uy))
                        0.0)
             ptY  (list (+ (car dot1Wcs) (* 1000.0 (- uy)))
                        (+ (cadr dot1Wcs) (* 1000.0 ux))
                        0.0)
             ucsO (trans dot1Wcs 0 1)
             ucsX (trans ptX 0 1)
             ucsY (trans ptY 0 1))

       (vl-catch-all-apply
         '(lambda ()
            (command "_.UCS" "_3" "_non" ucsO "_non" ucsX "_non" ucsY)
            (setq ucsChanged T)
          )
       )

       ;; Execute native Rectangular Array: Base=(0,0,0), Columns=numCols @ spacing, Rows=1 @ 1
       (vl-catch-all-apply
         '(lambda ()
            (command "_.ARRAYRECT" donutEnt ""
                     "_B" "_non" '(0.0 0.0 0.0)
                     "_COL" numCols spacing
                     "_R" 1 1.0 0.0
                     "_X")
            (while (> (getvar "CMDACTIVE") 0) (command ""))
          )
       )

       ;; Immediately restore user's original UCS
       (if ucsChanged
         (progn
           (vl-catch-all-apply '(lambda () (command "_.UCS" "_Previous")))
           (setq ucsChanged nil)
         )
       )

       (setq afterEnt (entlast))
       ;; Verify associative Array entity was created; if running on a CAD clone without ARRAYRECT,
       ;; automatically fall back to clean individual rebar donuts along the slope!
       (if (and afterEnt (/= afterEnt donutEnt))
         (progn
           ;; Ensure the Array entity sits on the exact rebar layer (e.g. JRK-REBAR)
           (entmod (subst (cons 8 layName) (assoc 8 (entget afterEnt)) (entget afterEnt)))
           (list afterEnt)
         )
         (progn
           (setq fallbackList (list donutEnt) k 1)
           (while (< k numCols)
             (setq px (+ (car dot1Wcs) (* k spacing ux))
                   py (+ (cadr dot1Wcs) (* k spacing uy)))
             (setq afterEnt (sb:make-rebar-donut px py dia layName))
             (if afterEnt (setq fallbackList (cons afterEnt fallbackList)))
             (setq k (1+ k))
           )
           fallbackList
         )
       )
      )
    )
  )

  ;; =========================================================================
  ;; 2. CONTINUOUS INTERACTIVE STAIRCASE REBAR LOOP
  ;; =========================================================================
  (princ "\n================================================================")
  (princ "\n  STAIRBAR - Staircase Rebar Rectangular Array Generator        ")
  (princ "\n================================================================")

  ;; Ask the rebar dot (circle) radius up front; Enter keeps the last value (default 10)
  (setq rVal (getreal (strcat "\n  Rebar circle radius in mm <" (rtos (* 0.5 *sbar:dotDia*) 2 1) ">: ")))
  (if (and rVal (> rVal 0.0)) (setq *sbar:dotDia* (* 2.0 (float rVal))))

  (setq keepGoing T)
  (while keepGoing
    (princ (strcat "\n  [Active] Spacing = " (rtos *sbar:spacing* 2 0) " mm"
                   " | Radius = " (rtos (* 0.5 *sbar:dotDia*) 2 1) " mm"
                   " | End Clear = " (rtos *sbar:edgeClear* 2 0) " mm"
                   " | Align = " *sbar:alignMode*
                   " | Layer = " *sbar:layerMode*))

    (initget "Spacing Radius PickDot Offset Align Layer Undo")
    (setq sel
      (entsel
        "\nSelect staircase rebar line/segment [Spacing/Radius/PickDot/Offset/Align/Layer/Undo] <Exit>: "))

    (cond
      ;; Press Enter / Space / Right-click -> Exit cleanly
      ((null sel)
       (setq keepGoing nil))

      ;; --- Option: Spacing (e.g. 300, 250, 200, 150, 125) ---
      ((= sel "Spacing")
       (setq rVal (getreal (strcat "\n  Enter rebar c/c spacing in mm (e.g. 300 for T10-300) <"
                                   (rtos *sbar:spacing* 2 0) ">: ")))
       (if (and rVal (> rVal 0.0)) (setq *sbar:spacing* (float rVal))))

      ;; --- Option: Dot Diameter ---
      ((= sel "Radius")
       (setq rVal (getreal (strcat "\n  Enter rebar circle radius in mm <"
                                   (rtos (* 0.5 *sbar:dotDia*) 2 1) ">: ")))
       (if (and rVal (> rVal 0.0)) (setq *sbar:dotDia* (* 2.0 (float rVal)))))

      ;; --- Option: PickDot (Measure existing dot from template!) ---
      ((= sel "PickDot")
       (setq dotSel (entsel "\n  Click an existing rebar dot (donut/circle) to match its size: "))
       (if (and dotSel (setq dotEnt (car dotSel)) (setq rVal (sb:measure-dot-dia dotEnt)))
         (progn
           (setq *sbar:dotDia* rVal)
           (princ (strcat "\n  -> Matched Rebar Dot Diameter = " (rtos *sbar:dotDia* 2 1) " mm.")))
         (princ "\n  Could not measure dot diameter from selected object (try a donut/circle).")
       ))

      ;; --- Option: End Clearance Offset ---
      ((= sel "Offset")
       (setq rVal (getreal (strcat "\n  Minimum end clearance from bends/ends in mm <"
                                   (rtos *sbar:edgeClear* 2 0) ">: ")))
       (if (and rVal (>= rVal 0.0)) (setq *sbar:edgeClear* (float rVal))))

      ;; --- Option: Align (Center symmetrically vs Start at fixed offset from clicked end) ---
      ((= sel "Align")
       (initget "Center Start")
       (setq kw (getkword (strcat "\n  Array distribution alignment [Center/Start] <" *sbar:alignMode* ">: ")))
       (if kw (setq *sbar:alignMode* kw)))

      ;; --- Option: Target Layer ---
      ((= sel "Layer")
       (setq inStr (getstring (strcat "\n  Target layer (or MATCH to use picked rebar's layer) <"
                                      *sbar:layerMode* ">: ")))
       (if (/= inStr "") (setq *sbar:layerMode* inStr)))

      ;; --- Option: Undo last placed array ---
      ((= sel "Undo")
       (if lastCreated
         (progn
           (foreach e lastCreated
             (if (and e (entget e)) (entdel e))
           )
           (setq lastCreated nil)
           (princ "\n  -> Removed last generated rebar array."))
         (princ "\n  Nothing to undo in current session.")
       ))

      ;; --- Picked a Rebar Entity! ---
      ((listp sel)
       (setq ent     (car sel)
             ed      (entget ent)
             pickUcs (cadr sel)
             pickWcs (trans pickUcs 1 0)
             segInfo (sb:closest-segment ent pickWcs))

       (if (null segInfo)
         (princ "\n  Selected object is not a valid LINE or POLYLINE segment. Try again.")
         (progn
           (setq p1       (nth 0 segInfo)
                 p2       (nth 1 segInfo)
                 segLen   (nth 2 segInfo)
                 barHalfW (nth 3 segInfo))

           (if (<= segLen 1e-3)
             (princ "\n  Selected segment has zero length.")
             (progn
               ;; Ask user which side of the rebar line the dots should sit (inside concrete!)
               (setq sidePt (getpoint pickUcs "\n  Click concrete side for distribution rebar dots: "))
               (if sidePt
                 (progn
                   (setq sidePt (trans sidePt 1 0)
                         dx     (- (car p2) (car p1))
                         dy     (- (cadr p2) (cadr p1))
                         ux     (/ dx segLen)
                         uy     (/ dy segLen))

                   ;; Determine unit normal (nx, ny) pointing toward clicked sidePt
                   (setq nx       (- uy)
                         ny       ux
                         sideSign (+ (* (- (car sidePt) (car p1)) nx)
                                     (* (- (cadr sidePt) (cadr p1)) ny)))
                   (if (< sideSign 0.0)
                     (setq nx (- nx)
                           ny (- ny))
                   )

                   ;; Tangent offset from longitudinal bar centerline to dot center
                   (setq perpOff (+ barHalfW (* 0.5 *sbar:dotDia*)))

                   ;; Calculate exact number of columns & first dot base position along (p1 -> p2)
                   (setq usableLen (- segLen (* 2.0 *sbar:edgeClear*)))
                   (if (< usableLen 0.0)
                     (setq numSpaces  0
                           numCols    1
                           startAlong (* 0.5 segLen))
                     (progn
                       (setq numSpaces (fix (+ (/ usableLen *sbar:spacing*) 1e-7))
                             numCols   (1+ numSpaces))
                       (if (= (strcase *sbar:alignMode*) "START")
                         (setq startAlong *sbar:edgeClear*)
                         (setq startAlong (* 0.5 (- segLen (* numSpaces *sbar:spacing*))))
                       )
                     )
                   )

                   (setq dot1X   (+ (car p1)  (* startAlong ux) (* perpOff nx))
                         dot1Y   (+ (cadr p1) (* startAlong uy) (* perpOff ny))
                         dot1Wcs (list dot1X dot1Y 0.0))

                   (setq targetLay
                     (if (= (strcase *sbar:layerMode*) "MATCH")
                       (cdr (assoc 8 ed))
                       *sbar:layerMode*
                     )
                   )
                   (if (not (tblsearch "LAYER" targetLay))
                     (entmake
                       (list '(0 . "LAYER")
                             '(100 . "AcDbSymbolTableRecord")
                             '(100 . "AcDbLayerTableRecord")
                             (cons 2 targetLay) '(70 . 0) '(62 . 1) '(6 . "Continuous")))
                   )

                   (vl-catch-all-apply '(lambda () (command "_.UNDO" "_Begin")))
                   (setq undoOpen T)
                   (setvar "OSMODE" 0)

                   (setq lastCreated
                     (sb:create-rect-array
                       dot1Wcs ux uy numCols *sbar:spacing* *sbar:dotDia* targetLay))

                   (setvar "OSMODE" oldOs)
                   (if oldAssoc (vl-catch-all-apply 'setvar (list "ARRAYASSOCIATIVITY" oldAssoc)))
                   (vl-catch-all-apply '(lambda () (command "_.UNDO" "_End")))
                   (setq undoOpen nil)

                   (princ (strcat "\n  -> Created Rectangular Array: "
                                  (itoa numCols) " bar(s) @ " (rtos *sbar:spacing* 2 0)
                                  " mm c/c on \"" targetLay "\" (Segment L = "
                                  (rtos segLen 2 0) " mm)."))
                 )
               )
             )
           )
         )
       ))
    )
  )

  (if oldAssoc (vl-catch-all-apply 'setvar (list "ARRAYASSOCIATIVITY" oldAssoc)))
  (setvar "OSMODE" oldOs)
  (setvar "CMDECHO" oldCmd)
  (princ)
)

;; Quick structural drafting aliases
(defun c:srebar   () (c:stairbar))
(defun c:rebararr () (c:stairbar))
(defun c:arrbar   () (c:stairbar))

(princ)
