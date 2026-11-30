;;; Load Smart Road.lsp first. Run each smoke command in a new blank test drawing.
;;; Use the fixture with the AutoCAD 2016 checks in README.md.

(defun srsmoke:line (x1 y1 x2 y2 scale layer)
  (if (entmake (list '(0 . "LINE") (cons 8 (sr:layer layer 4))
                     (cons 10 (list (* x1 scale) (* y1 scale) 0.0))
                     (cons 11 (list (* x2 scale) (* y2 scale) 0.0))))
    (entlast))
)

(defun c:SRSMOKE (/ units scale axis branch narrow profile thin suite corner)
  (cond
    ((/= "Model" (getvar "CTAB"))
     (princ "\nRun in the Model tab of a blank test drawing."))
    ((ssget "_X" '((410 . "Model")))
     (princ "\nUse a blank test drawing. SRSMOKE leaves fixture geometry for inspection."))
    ((not (and (sr:modelspace-p) (= 0 (logand 2 (getvar "UNDOCTL")))))
     (princ "\nEnable UNDO (All) before preparing fixtures."))
    (T
     (initget "Meters Millimeters")
     (setq units (getkword "\nFixture units [Meters/Millimeters] <Meters>: "))
     (sr:write-drawing-units (if (equal units "Millimeters") "mm" "m") "m")
     (setvar "FILLMODE" 1)
     (setq scale (sr:unit-scale)
           profile (sr:scale-default-profile '((("Lane" 3.5)) (("Lane" 3.5))))
           thin (sr:scale-default-profile '((("Lane" 0.1)) (("Lane" 0.1))))
           axis (srsmoke:line 0.0 0.0 100.0 0.0 scale "SR-TEST-MAIN")
           branch (srsmoke:line 90.0 -35.0 90.0 35.0 scale "SR-TEST-BRANCH")
           narrow (srsmoke:line 0.0 30.0 40.0 30.0 scale "SR-TEST-NARROW")
           corner (* pi (/ 160.0 180.0)))
     (if (and axis branch narrow
              (entmake (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity")
                             (cons 8 (sr:layer "SR-TEST-SHARP" 6))
                             '(100 . "AcDbPolyline") '(90 . 3) '(70 . 0)
                             (cons 10 (list 0.0 (* 80.0 scale)))
                             (cons 10 (list (* 150.0 scale) (* 80.0 scale)))
                             (cons 10 (list (* (+ 150.0 (* 150.0 (cos corner))) scale)
                                            (* (+ 80.0 (* 150.0 (sin corner))) scale))))))
       (progn
         (setq suite (list axis branch))
         (if (and (sr:quick-build suite profile "YellowDash" (sr:style-dimensions nil))
                  (sr:quick-build (list narrow) thin "DoubleYellow" (sr:style-dimensions nil)))
           (progn
             (vl-cmdf "_.ZOOM" "_Extents")
             (princ "\nFixtures ready: MAIN, BRANCH, NARROW and SHARP layers. Follow the README checks."))
           (princ "\nFixture build did not finish. Inspect the AutoCAD command history.")))
       (princ "\nFixture geometry could not be created."))))
  (princ)
)

;;; SRSMOKECHECK verifies that plugin units are independent of INSUNITS.
;;; It writes Smart Road settings into the blank test drawing.
;;; The Windows profile setting is restored when the checks finish.

(defun srsmoke:check (label actual expected)
  (if (equal actual expected 1e-9)
    (progn (setq srsmoke:passed (1+ srsmoke:passed)) T)
    (progn
      (setq srsmoke:failed (1+ srsmoke:failed))
      (princ (strcat "\nFAIL " label ": got " (vl-prin1-to-string actual)
                     ", expected " (vl-prin1-to-string expected)))
      nil))
)

(defun srsmoke:settings-units (/ unit item key metres expected text actual)
  (foreach unit sr:units
    (foreach item sr:setting-items
      (setq key (car item) metres (sr:builtin-m key)
            expected (if (eq key 'plot-scale) metres (* metres (caddr unit)))
            text (sr:setting-text key metres (car unit))
            actual (sr:read-number text))
      (srsmoke:check (strcat "display " (vl-symbol-name key) " in " (car unit))
        (and actual (if (= expected 0.0) (= actual 0.0) (equal (/ actual expected) 1.0 1e-4))) T)
      (srsmoke:check (strcat "unedited value " (vl-symbol-name key) " in " (car unit))
        (equal (sr:setting-input key text (car unit) metres) metres) T)))
  (foreach item '((marking-width "120") (marking-dash "3000") (marking-gap "6000")
                  (marking-double-gap "120") (plot-scale "1000"))
    (srsmoke:check (strcat "millimetre settings text for " (vl-symbol-name (car item)))
      (sr:setting-text (car item) (sr:builtin-m (car item)) "mm") (cadr item)))
  (srsmoke:check "typed metre setting carried into millimetres"
    (sr:setting-text 'marking-width (sr:setting-input 'marking-width "0.175" "m" 0.12) "mm") "175")
  (srsmoke:check "typed millimetre setting carried into metres"
    (sr:setting-text 'marking-gap (sr:setting-input 'marking-gap "4500" "mm" 6.0) "m") "4.5")
  (srsmoke:check "zero allowed for corner radius"
    (sr:setting-valid-p 'junction-radius (sr:setting-input 'junction-radius "0" "mm" 2.0)) T)
  (srsmoke:check "non-numeric length rejected"
    (sr:setting-input 'marking-width "bad" "mm" 0.12) nil)
  (srsmoke:check "scientific notation accepted for small lengths"
    (equal (* 1e12 (sr:setting-input 'marking-width "5E-12" "m" 0.12)) 5.0 1e-9) T)
)

(defun srsmoke:units (geometry scale / lane insunits *droad-unit-scale* *droad-width* *droad-fillet*)
  (sr:write-drawing-units geometry "m")
  (srsmoke:check "drawing units round trip" (sr:read-drawing-units) (list geometry "m"))
  (foreach insunits '(0 2 4 6)
    (setvar "INSUNITS" insunits)
    (srsmoke:check "unit scale independent of INSUNITS" (sr:unit-scale) scale)
    (srsmoke:check "road width independent of INSUNITS" (sr:default 'road-width) (* 7.0 scale)))
  (srsmoke:check "junction radius" (sr:default 'junction-radius) (* 2.0 scale))
  (srsmoke:check "chord tolerance" (sr:default 'chord-tolerance) (* 0.005 scale))
  (srsmoke:check "1 mm tolerance" (sr:tol 1e-3) (* 1e-3 scale))
  (setq lane (list (list "Lane" (* 3.5 scale))))
  (srsmoke:check "default profile" (sr:default-profile) (list lane lane))
  (srsmoke:check "marking dimensions in meters" (sr:style-dimensions nil) '(0.12 3.0 6.0 0.12))
  (setvar "LTSCALE" 1.0)
  (srsmoke:check "center linetype scale"
    (droad:center-ltscale) (/ (* 50.8 scale) (cdr (assoc 40 (tblsearch "LTYPE" "CENTER")))))
  (setvar "LTSCALE" 1000.0)
  (srsmoke:check "center linetype scale compensates for LTSCALE"
    (* 1000.0 (droad:center-ltscale)) (/ (* 50.8 scale) (cdr (assoc 40 (tblsearch "LTYPE" "CENTER")))))
  (srsmoke:check "drawn length displayed in meters" (sr:display-length (* 3.5 scale)) 3.5)
  (droad:sync-units)
  (setq *droad-width* (* 6.75 scale) *droad-fillet* (* 1.75 scale))
  (sr:write-drawing-units geometry "mm")
  (droad:sync-units)
  (srsmoke:check "one metre displayed in millimetres" (sr:length-summary scale) "1000 mm")
  (srsmoke:check "DROAD width survives a display change" (sr:display-text *droad-width*) "6750")
  (srsmoke:check "DROAD radius survives a display change" (sr:display-text *droad-fillet*) "1750")
  (srsmoke:check "display unit in millimeters" (sr:display-unit) "mm")
  (srsmoke:check "display length in millimeters" (sr:display-length (* 3.5 scale)) 3500.0)
  (srsmoke:check "display to meters" (sr:display-to-m 3500.0) 3.5)
  (srsmoke:check "dialog input in millimeters" (sr:tile-length "3500" nil) (* 3.5 scale))
  (srsmoke:check "unchanged dialog text preserves stored precision"
    (sr:tile-length (sr:display-text (/ scale 3.0)) (/ scale 3.0)) (/ scale 3.0))
  (srsmoke:check "display change preserves drawing width" (sr:default 'road-width) (* 7.0 scale))
  (sr:write-drawing-units geometry "pc")
  (srsmoke:check "nonzero road dimensions display in parsecs"
    (equal (/ (sr:tile-length (sr:display-text scale) nil) scale) 1.0 1e-8) T)
  (sr:write-drawing-units geometry "m")
  (srsmoke:check "switching back restores the original display" (sr:length-summary scale) "1 m")
)

(defun c:SRSMOKECHECK (/ *error* doc insunits ltscale saved section user user-checked active-profile active-profile-checked undo sr:settings-cache)
  (defun *error* (message)
    (if undo (vla-EndUndoMark doc))
    (if user-checked (setenv "SmartRoad_Settings" (if user user "")))
    (if active-profile-checked
      (setenv "SmartRoad_QuickProfile" (if active-profile active-profile "")))
    (if insunits (setvar "INSUNITS" insunits))
    (if ltscale (setvar "LTSCALE" ltscale))
    (if message (princ (strcat "\nSRSMOKECHECK stopped: " message)))
    (princ))
  (cond
    ((or (/= "Model" (getvar "CTAB")) (ssget "_X" '((410 . "Model"))))
     (princ "\nRun in the Model tab of a new blank test drawing."))
    ((or (= 0 (logand 1 (getvar "UNDOCTL"))) (/= 0 (logand 10 (getvar "UNDOCTL"))))
     (princ "\nEnable UNDO (All) and close any open undo group before testing."))
    (T
     (setq sr:settings-cache '(nil nil)
           srsmoke:passed 0 srsmoke:failed 0
           doc (vla-get-ActiveDocument (vlax-get-acad-object))
           insunits (getvar "INSUNITS") ltscale (getvar "LTSCALE"))
     (droad:ensure-layers doc)
     (if (not (tblsearch "LTYPE" "CENTER"))
       (princ "\nCENTER linetype could not be loaded; linetype checks will fail."))
     (srsmoke:check "all legacy physical unit choices retained" (length sr:units) 21)
     (srsmoke:check "mile unit factor" (sr:unit-factor "mi") (/ 1.0 1609.344))
     (srsmoke:settings-units)
     (srsmoke:units "m" 1.0)
     (srsmoke:units "mm" 1000.0)
     (srsmoke:units "ft" (/ 1.0 0.3048))
     (sr:write-drawing-units "m" "m")
     (setq saved (sr:pack-profile (sr:default-profile))
           section (sr:pack-cross-section (sr:default-profile) '("WhiteDash" (0.175 4.0 7.0 0.23))))
     (sr:write-drawing-units "mm" "ft")
     (setvar "INSUNITS" 0)
     (srsmoke:check "portable template loads in different plugin units"
       (sr:unpack-profile saved nil) '((("Lane" 3500.0)) (("Lane" 3500.0))))
     (srsmoke:check "appearance and marking dimensions survive a change of drawing/display units"
       (sr:unpack-cross-section section nil)
       '(((("Lane" 3500.0)) (("Lane" 3500.0))) ("WhiteDash" (0.175 4.0 7.0 0.23))))
     (setq active-profile (getenv "SmartRoad_QuickProfile") active-profile-checked T)
     (setenv "SmartRoad_QuickProfile" section)
     (srsmoke:check "road commands reopen the saved active section"
       (sr:current-cross-section)
       '(((("Lane" 3500.0)) (("Lane" 3500.0))) ("WhiteDash" (0.175 4.0 7.0 0.23))))
     (srsmoke:check "custom marking dimensions are retained"
       (sr:selected-marking-dimensions '("WhiteDash" (0.175 4.0 7.0 0.23)))
       '(0.175 4.0 7.0 0.23))
     (setenv "SmartRoad_QuickProfile" saved)
     (srsmoke:check "legacy active section defaults to edges"
       (sr:active-cross-section)
       '(((("Lane" 3500.0)) (("Lane" 3500.0))) ("Edges" nil)))
     (setenv "SmartRoad_QuickProfile" "")
     (srsmoke:check "first-run road commands use a valid default section"
       (sr:current-cross-section) (list (sr:default-profile) '("Edges" nil)))
     (srsmoke:check "geometry-only templates have no appearance" (cadr (sr:unpack-cross-section saved nil)) nil)
     (srsmoke:check "invalid marking dimensions do not invalidate template widths"
       (sr:unpack-cross-section
         "(\"SR-PROFILE-3\" (((\"Lane\" 3.5)) ((\"Lane\" 3.5))) (\"WhiteDash\" (0 3 6 0.12)))" nil)
       '(((("Lane" 3500.0)) (("Lane" 3500.0))) nil))
     (srsmoke:check "inherited marking dimensions resolve to drawing settings"
       (sr:selected-marking-dimensions '("WhiteDash" nil)) (sr:style-dimensions nil))
     (srsmoke:check "edges-only templates skip styling" (sr:selected-style '("Edges" nil)) nil)
     (srsmoke:check "legacy tagged template uses stored source scale"
       (sr:unpack-profile
         (vl-prin1-to-string '("SR-PROFILE-1" 2 3.280839895 ((("Lane" 11.4829396325)) (("Lane" 11.4829396325)))))
         nil)
       '((("Lane" 3500.0)) (("Lane" 3500.0))))
     (setq saved (vl-prin1-to-string '((("Lane" 3.5)) (("Lane" 3.5)))))
     (srsmoke:check "unlabelled quick template has no assumed units"
       (sr:unpack-profile saved nil) nil)
     (srsmoke:check "unlabelled template accepts explicit source units"
       (sr:unpack-profile saved "m") '((("Lane" 3500.0)) (("Lane" 3500.0))))
     (setq undo (sr:begin-undo doc))
     (srsmoke:check "opens undo group" undo T)
     (srsmoke:check "no nested undo group" (sr:begin-undo doc) nil)
     (if undo (vla-EndUndoMark doc))
     (setq undo nil)
     (setq sr:settings-cache (list '((road-width . 8.0)) '((road-width . 9.0) (lane-width . 3.25))))
     (srsmoke:check "drawing setting wins" (sr:default-m 'road-width) 8.0)
     (srsmoke:check "user default next" (sr:default-m 'lane-width) 3.25)
     (srsmoke:check "built-in last" (sr:default-m 'turn-width) 3.25)
     (srsmoke:check "inherited ignores drawing" (sr:inherited-m 'road-width) 9.0)
     (srsmoke:check "source names" (mapcar 'sr:setting-source '(road-width lane-width turn-width))
       '("drawing" "my default" "built-in"))
     (srsmoke:check "invalid settings dropped"
       (sr:clean-settings '((road-width . -1.0) (junction-radius . 0) (no-such . 1.0) (lane-width . 3.0)))
       '((junction-radius . 0.0) (lane-width . 3.0)))
     (setq saved (sr:read-drawing-settings))
     (sr:write-drawing-settings '((turn-taper . 12.5) (plot-scale . 500.0)))
     (srsmoke:check "drawing defaults round trip" (sr:read-drawing-settings)
       '((turn-taper . 12.5) (plot-scale . 500.0)))
     (srsmoke:check "editing defaults retains units" (sr:read-drawing-units) '("mm" "ft"))
     (sr:write-drawing-settings saved)
     (setq user (getenv "SmartRoad_Settings") user-checked T)
     (sr:write-user-settings '((marking-dash . 4.0)))
     (srsmoke:check "user defaults round trip" (sr:read-user-settings) '((marking-dash . 4.0)))
     (*error* nil)
     (princ (strcat "\nSRSMOKECHECK: " (itoa srsmoke:passed) " passed, " (itoa srsmoke:failed) " failed."))))
  (princ)
)

;;; SRSMOKEPLAN draws every plan feature with the default dimensions through
;;; the sr:draw-* builders, without prompts, and checks the entity count per
;;; layer. Run it in a new blank drawing; it leaves the geometry for review.
;;; Expected counts follow from the builders: one entity per shape, box,
;;; circle, arc or solid.

(defun srsmoke:count (layer / found)
  (if (setq found (ssget "_X" (list (cons 8 layer) '(410 . "Model")))) (sslength found) 0)
)

(defun c:SRSMOKEPLAN (/ sr:new sr:collect-plan sr:previewing east at kind radius sr:settings-cache)
  (setq sr:settings-cache '(nil nil))
  (cond
    ((/= "Model" (getvar "CTAB")) (princ "\nRun in the Model tab of a blank test drawing."))
    ((ssget "_X" '((410 . "Model"))) (princ "\nUse a blank test drawing."))
    (T
     (setq srsmoke:passed 0 srsmoke:failed 0 east '(1.0 0.0 0.0))
     (if (null (sr:read-drawing-units)) (sr:write-drawing-units "m" "m"))
     (setvar "FILLMODE" 1)
     (defun at (column) (list (* column 60.0 (sr:unit-scale)) 0.0 0.0))
     (sr:draw-crosswalk (at 0) east (sr:default 'crossing-span) (sr:default 'crossing-depth)
       (fix (/ (sr:default 'crossing-span) (sr:default 'crossing-pitch))))
     (foreach kind '("Island" "Ramp" "Stop" "Platform")
       (sr:draw-pad kind (at (1+ (vl-position kind '("Island" "Ramp" "Stop" "Platform")))) east
         (sr:default (cdr (assoc kind '(("Island" . island-length) ("Ramp" . island-length)
                                         ("Stop" . stop-length) ("Platform" . platform-length)))))
         (sr:default (cdr (assoc kind '(("Island" . island-width) ("Ramp" . island-width)
                                         ("Stop" . stop-width) ("Platform" . platform-width)))))))
     (sr:draw-turn-lane (at 6) east (- (sr:default 'turn-width)) (sr:default 'turn-length) (sr:default 'turn-taper))
     (sr:draw-junction "Cross" (at 8) east (sr:default 'approach-width) (sr:default 'approach-length)
       (sr:default 'junction-radius))
     (sr:draw-junction "Tee" (at 10) east (sr:default 'approach-width) (sr:default 'approach-length)
       (sr:default 'junction-radius))
     (setq radius (sr:default 'roundabout-radius))
     (srsmoke:check "roundabout fits with defaults"
       (sr:roundabout-fits-p radius (* radius 0.45) (sr:default 'approach-width)) T)
     (sr:draw-roundabout (at 12) east radius (* radius 0.45) (sr:default 'approach-width)
       (sr:default 'roundabout-approach))
     ;; 7.0 / 0.75 gives 9 stripes, each a box and a solid.
     (srsmoke:check "crosswalk boxes" (srsmoke:count "SR-CROSSWALK") 9)
     (srsmoke:check "crosswalk solids" (srsmoke:count "SR-MARK-CROSSWALK") 9)
     (srsmoke:check "island" (srsmoke:count "SR-ISLAND") 1)
     (srsmoke:check "ramp box and diagonals" (srsmoke:count "SR-RAMP") 3)
     (srsmoke:check "stop box and pole" (srsmoke:count "SR-STOP") 2)
     (srsmoke:check "platform" (srsmoke:count "SR-PLATFORM") 1)
     (srsmoke:check "turn lane" (srsmoke:count "SR-TURN-LANE") 2)
     (srsmoke:junction-short-arms (sr:unit-scale))
     (srsmoke:junction-finish-check (at 14) east (sr:unit-scale))
     (srsmoke:junction-connections (sr:unit-scale))
     ;; Cross: 4 corners x (2 edges + 1 arc) = 12. Tee: 2 corners x 3 + far edge = 7.
     (srsmoke:check "cross and tee" (srsmoke:count "SR-JUNCTION") 19)
     ;; Island circle + 4 x (arc + 2 approach edges).
     (srsmoke:check "roundabout" (srsmoke:count "SR-ROUNDABOUT") 13)
     (vl-cmdf "_.ZOOM" "_Extents")
     (princ (strcat "\nSRSMOKEPLAN: " (itoa srsmoke:passed) " passed, " (itoa srsmoke:failed) " failed."))))
  (princ)
)

(defun srsmoke:junction-short-arms (scale / half reach east north rounded square)
  (setq half (* 3.5 scale) reach (* 12.0 scale)
        east (list 0.0 '(1.0 0.0 0.0) half half reach scale)
        north (list (/ pi 2.0) '(0.0 1.0 0.0) half half reach scale)
        rounded (srj:arm-corner '(0.0 0.0 0.0) east north (* 2.0 scale))
        square (srj:arm-corner '(0.0 0.0 0.0) east north 0.0))
  (srsmoke:check "short picks leave two nonzero tangent segments"
    (and (cdar rounded) (cdadr rounded)
         (> (distance (caar rounded) (cadar rounded)) (sr:tol 1e-6))
         (> (distance (caadr rounded) (cadadr rounded)) (sr:tol 1e-6))) T)
  (srsmoke:check "short square corner has distinct vertices"
    (= (length (droad:dedupe-pts (car square) (sr:tol 1e-6))) 3) T)
)

(defun srsmoke:junction-finish-check (origin direction scale / plan hatch poly data record hatch-list marks)
  (setq plan (srj:roundabout-finish origin direction (* 16.0 scale) (* 6.0 scale)
               (* 7.0 scale) (* 12.0 scale) (* 0.12 scale)))
  (if plan (srj:finish-write plan (* 0.12 scale)))
  (setq hatch-list (ssget "_X" '((0 . "HATCH") (8 . "SR-FILL-ASPHALT") (410 . "Model")))
        marks (ssget "_X" '((0 . "LWPOLYLINE") (8 . "SR-JUNCTION-MARK") (410 . "Model"))))
  (if (srsmoke:check "standalone roundabout creates its pavement" (if hatch-list (sslength hatch-list) 0) 1)
    (progn
      (setq hatch (ssname hatch-list 0) data (entget hatch))
      (srsmoke:check "roundabout hatch has an island hole" (cdr (assoc 91 data)) 2)
      (srsmoke:check "standalone hatch is normal island style" (cdr (assoc 75 data)) 0)))
  (if (srsmoke:check "four open stripes and one island stripe" (if marks (sslength marks) 0) 5)
    (progn
      (setq record 0 poly 0)
      (repeat (sslength marks)
        (setq data (entget (ssname marks record)) record (1+ record))
        (if (/= 0 (logand 1 (cdr (assoc 70 data)))) (setq poly (1+ poly))))
      (srsmoke:check "only the island marking is closed" poly 1)))
)

(defun srsmoke:junction-connections (scale / first second corner)
  (setq first (mapcar '(lambda (point) (srj:scaled point scale))
                '((0.0 0.0 0.0) (10.0 0.0 0.0) (10.0 10.0 0.0) (5.0 10.0 0.0) (5.0 -2.0 0.0)))
        second (mapcar '(lambda (point) (srj:scaled point scale)) '((5.0 -2.0 0.0) (10.0 -2.0 0.0)))
        corner (car second))
  (srsmoke:check "connection rejects a boundary crossing its own retained edge"
    (srj:connection-valid-p first second nil corner) nil)
  (srsmoke:check "connection accepts the intended square corner"
    (srj:connection-valid-p (cdddr first) second nil corner) T)
)

;;; SRSMOKESTYLE checks the actual entities drawn for dashed road markings.
;;; Run in a blank drawing. It leaves a road with a deliberate gap for inspection.

(defun srsmoke:dashed-markings (owner layer / result entity data linetype)
  (foreach entity (sr:style-owned owner)
    (setq data (entget entity) linetype (cdr (assoc 6 data)))
    (if (and (equal (cdr (assoc 8 data)) layer)
             linetype (not (member (strcase linetype) '("CONTINUOUS" "BYLAYER" "BYBLOCK"))))
      (setq result (cons entity result))))
  result
)

(defun srsmoke:check-dashed-entity (entity dimensions scale / data record pattern factor item)
  (if (srsmoke:check "dashed entity exists" (not (null entity)) T)
    (progn
      (setq data (entget entity)
            record (tblsearch "LTYPE" (cdr (assoc 6 data)))
            factor (* (getvar "LTSCALE") (cond ((cdr (assoc 48 data))) (1.0))))
      (foreach item record
        (if (= 49 (car item)) (setq pattern (cons (* factor (cdr item)) pattern))))
      (srsmoke:check "marking is one lightweight polyline" (cdr (assoc 0 data)) "LWPOLYLINE")
      (srsmoke:check "linetype generation across vertices" (logand 128 (cdr (assoc 70 data))) 128)
      (srsmoke:check "marking width" (cdr (assoc 43 data)) (* (car dimensions) scale))
      (srsmoke:check "dash and gap from Linetype"
        (reverse pattern) (list (* (cadr dimensions) scale) (* (- (caddr dimensions)) scale)))))
)

(defun c:SRSMOKESTYLE (/ axis owner scale profile widened model dimensions previous center divider entity extent
                        units double data offsets arc record sr:new sr:settings-cache)
  (cond
    ((or (/= "Model" (getvar "CTAB")) (ssget "_X" '((410 . "Model"))))
     (princ "\nRun in the Model tab of a new blank test drawing."))
    ((not (and (sr:modelspace-p) (= 0 (logand 10 (getvar "UNDOCTL")))))
     (princ "\nEnable UNDO (All) and close any open undo group before testing."))
    (T
     (if (null (sr:read-drawing-units)) (sr:write-drawing-units "m" "m"))
     (setvar "FILLMODE" 1)
     (setq sr:settings-cache '(nil nil)
           srsmoke:passed 0 srsmoke:failed 0
           scale (sr:unit-scale)
           dimensions '(0.15 2.25 4.75 0.12)
           profile (sr:scale-default-profile '((("Lane" 3.5) ("Lane" 3.5)) (("Lane" 3.5))))
           widened (sr:scale-default-profile '((("Lane" 4.0) ("Lane" 3.5)) (("Lane" 3.5))))
           axis (srsmoke:line 0.0 0.0 100.0 0.0 scale "SR-TEST-MARKINGS")
           owner (cdr (assoc 5 (entget axis)))
           model (list profile (list (list (* 20.0 scale) (* 50.0 scale) widened (* 5.0 scale)))))
     (if (srsmoke:check "build base corridor" (sr:quick-build (list axis) profile "YellowDash" dimensions) T)
       (progn
         (setq center (srsmoke:dashed-markings owner "SR-MARK-YELLOW")
               divider (srsmoke:dashed-markings owner "SR-MARK-WHITE"))
         (srsmoke:check "one center marking on base corridor" (length center) 1)
         (srsmoke:check "one divider on base corridor" (length divider) 1)
         (srsmoke:check-dashed-entity (car center) dimensions scale)
         (srsmoke:check-dashed-entity (car divider) dimensions scale)
         (setq previous (append center divider) units (sr:read-drawing-units))
         (sr:write-drawing-units (car units) (if (equal (cadr units) "mm") "m" "mm"))
         (srsmoke:check "stripe dimensions survive a display change" (sr:style-dimensions (car center)) dimensions)
         (srsmoke:check-dashed-entity (car center) dimensions scale)
         (if (srsmoke:check "rebuild corridor with tapers after changing display units" (sr:build axis model) T)
           (progn
             (setq center (srsmoke:dashed-markings owner "SR-MARK-YELLOW")
                   divider (srsmoke:dashed-markings owner "SR-MARK-WHITE"))
             (srsmoke:check "one center marking across contiguous spans" (length center) 1)
             (srsmoke:check "one divider across taper spans" (length divider) 1)
             (srsmoke:check "rebuild removes previous dashed entities" (vl-some 'entget previous) nil)
             (if (car divider)
               (srsmoke:check "divider still follows moving lane boundary"
                 (> (cdr (assoc 90 (entget (car divider)))) 2) T))))
         (sr:style-change axis model nil nil)
         (srsmoke:check "clearing removes all owned appearance" (sr:style-owned owner) nil)
         (sr:style-render axis
           (sr:span-without-ranges (list 0.0 (* 100.0 scale) profile nil)
                                  (list (list (* 45.0 scale) (* 55.0 scale))))
           owner "YellowDash" dimensions)
         (setq center (srsmoke:dashed-markings owner "SR-MARK-YELLOW")
               divider (srsmoke:dashed-markings owner "SR-MARK-WHITE"))
         (srsmoke:check "center marking stops at excluded stations" (length center) 2)
         (srsmoke:check "divider stops at excluded stations" (length divider) 2)
         (foreach entity (append center divider)
           (setq extent (sr:extent (cdadr (assoc -3 (entget entity '("SR-ROAD-STYLE"))))))
           (srsmoke:check "marking does not bridge the excluded interval"
             (or (<= (cadr extent) (* 45.0 scale)) (>= (car extent) (* 55.0 scale))) T))))
     (setq double (srsmoke:line 0.0 30.0 100.0 30.0 scale "SR-TEST-MARKINGS"))
     (if (srsmoke:check "build double-stripe corridor" (sr:quick-build (list double) profile "DoubleYellow" dimensions) T)
       (progn
         (setq owner (cdr (assoc 5 (entget double))))
         (foreach entity (sr:style-owned owner)
           (setq data (entget entity))
           (if (equal (cdr (assoc 8 data)) "SR-MARK-YELLOW")
             (progn
               (setq offsets (cons (caddr (assoc 10 data)) offsets))
               (srsmoke:check "double-stripe width" (cdr (assoc 43 data)) (* (car dimensions) scale)))))
         (if (srsmoke:check "two solid yellow stripes" (length offsets) 2)
           (srsmoke:check "clear gap between double stripes"
             (- (abs (- (car offsets) (cadr offsets))) (* (car dimensions) scale))
             (* (cadddr dimensions) scale)))))
     (if units (sr:write-drawing-units (car units) (cadr units)))
     (setq arc (sr:arc (list 0.0 (* -100.0 scale) 0.0) (* 40.0 scale)
                       0.0 (/ pi 2.0) (sr:layer "SR-TEST-MARKINGS-ARC" 4)))
     (if (srsmoke:check "build ARC corridor" (sr:quick-build (list arc) profile "YellowDash" dimensions) T)
       (progn
         (setq owner (cdr (assoc 5 (entget arc)))
               center (srsmoke:dashed-markings owner "SR-MARK-YELLOW")
               record (if (car center) (entget (car center))))
         (srsmoke:check "one center marking on the ARC" (length center) 1)
         (srsmoke:check "center marking preserves an arc segment"
           (and (assoc 42 record) (> (cdr (assoc 42 record)) 0.0)) T)))
     (vl-cmdf "_.ZOOM" "_Extents")
     (princ (strcat "\nSRSMOKESTYLE: " (itoa srsmoke:passed) " passed, " (itoa srsmoke:failed) " failed."))))
  (princ)
)

;;; SRSMOKEDRAW checks the draft geometry and the corridor written from it.
(defun c:SRSMOKEDRAW (/ scale profile p0 p1 p2 p3 first bend draft geometry tight sharp dimensions
                       fixed right axis data owner srsmoke:passed srsmoke:failed)
  (cond
    ((or (/= "Model" (getvar "CTAB")) (ssget "_X" '((410 . "Model"))))
     (princ "\nRun in the Model tab of a new blank test drawing."))
    ((not (and (sr:modelspace-p) (= 0 (logand 10 (getvar "UNDOCTL")))))
     (princ "\nEnable UNDO (All) and close any open undo group before testing."))
    (T
     (if (null (sr:read-drawing-units)) (sr:write-drawing-units "m" "m"))
     (setq srsmoke:passed 0 srsmoke:failed 0
           scale (sr:unit-scale)
           profile (sr:scale-default-profile '((("Lane" 3.5)) (("Lane" 3.5))))
           p0 '(0.0 0.0 0.0)
           p1 (list (* 20.0 scale) 0.0 0.0)
           p2 (list (* 40.0 scale) (* 20.0 scale) 0.0)
           p3 (list (* 40.0 scale) (* 50.0 scale) 0.0)
           first (sr:draft-segment p0 p1 nil)
           bend (sr:draft-segment p1 p2 (cadddr first))
           fixed (sr:draft-radius-segment p1 (list (* 22.0 scale) (* 2.0 scale) 0.0)
                   (cadddr first) (* 20.0 scale))
           right (sr:draft-radius-segment p1 (list (* 23.0 scale) (* -3.0 scale) 0.0)
                   (cadddr first) (* 20.0 scale))
           draft (list first fixed (sr:draft-segment (cadr fixed) p3 nil))
           geometry (sr:draft-geometry draft profile 128)
           tight (sr:draft-radius-segment p1 p2 (cadddr first) scale)
           sharp (sr:draft-segment p1 (list (* 10.0 scale) scale 0.0) nil)
           dimensions (sr:style-dimensions nil))
     (srsmoke:check "endpoint and intersection snap modes" (sr:draft-snap-modes 33) "_end,_int")
     (srsmoke:check "suppressed object snap" (sr:draft-snap-modes (+ 16384 33)) nil)
     (srsmoke:check "quarter arc bulge" (nth 4 bend) (- (sqrt 2.0) 1.0))
     (srsmoke:check "quarter arc radius in metres" (/ (sr:draft-radius bend) scale) 20.0)
     (srsmoke:check "fixed radius in metres" (/ (sr:draft-radius fixed) scale) 20.0)
     (srsmoke:check "fixed left arc endpoint" (mapcar '(lambda (x) (/ x scale)) (cadr fixed)) '(40.0 20.0 0.0))
     (srsmoke:check "fixed right arc endpoint" (mapcar '(lambda (x) (/ x scale)) (cadr right)) '(40.0 -20.0 0.0))
     (srsmoke:check "fixed right arc has a negative bulge" (< (nth 4 right) 0.0) T)
     (srsmoke:check "arc endpoint tangent" (cadddr bend) '(0.0 1.0 0.0))
     (srsmoke:check "endpoint behind tangent"
       (sr:draft-segment p1 (list (* 10.0 scale) scale 0.0) (cadddr first)) nil)
     (srsmoke:check "valid draft geometry" (cadr geometry) nil)
     (srsmoke:check "valid draft boundaries" (sr:draft-strip-problem (car geometry) profile) nil)
     (srsmoke:check "tight arc rejected" (not (null (cadr (sr:draft-geometry (list first tight) profile 128)))) T)
     (srsmoke:check "sharp bend rejected" (not (null (cadr (sr:draft-geometry (list first sharp) profile 128)))) T)
     (if (srsmoke:check "build drawn corridor" (sr:build-roads nil draft profile "YellowDash" dimensions) T)
       (progn
         (setq axis (ssname (ssget "_X" '((410 . "Model") (-3 ("SR-CORRIDOR")))) 0)
               data (entget axis) owner (cdr (assoc 5 data)))
         (srsmoke:check "drawn alignment type" (cdr (assoc 0 data)) "LWPOLYLINE")
         (srsmoke:check "saved arc bulge" (vl-some '(lambda (item) (if (and (= 42 (car item)) (/= 0.0 (cdr item))) (cdr item))) data)
           (nth 4 bend))
         (srsmoke:check "centerline length in metres" (/ (sr:length axis) scale) (+ 50.0 (* 10.0 pi)))
         (srsmoke:check "saved fixed arc radius in metres"
           (/ (- (vlax-curve-getDistAtParam axis 2.0) (vlax-curve-getDistAtParam axis 1.0))
              (* scale 0.5 pi))
           20.0)
         (srsmoke:check "saved road profile" (sr:model axis) (list profile nil))
         (srsmoke:check "drawn road owns a center marking" (length (srsmoke:dashed-markings owner "SR-MARK-YELLOW")) 1)))
     (princ (strcat "\nSRSMOKEDRAW: " (itoa srsmoke:passed) " passed, " (itoa srsmoke:failed) " failed."))))
  (princ)
)

;;; SRSMOKERAMP tests one lane, a painted gore and the outside stripe opening.
(defun srsmoke:ramp-stripes (axis / entity results)
  (foreach entity (sr:style-owned (cdr (assoc 5 (entget axis))))
    (if (equal "SR-MARK-WHITE" (cdr (assoc 8 (entget entity))))
      (setq results (cons entity results))))
  results
)

(defun srsmoke:ramp-stripe-ranges (axis / item data values ranges)
  (foreach item (srsmoke:ramp-stripes axis)
    (setq data (cdadr (assoc -3 (entget item '("SR-ROAD-STYLE"))))
          values (sr:extent data)
          ranges (cons (list (car values) (cadr values)) ranges)))
  (vl-sort ranges '(lambda (a b) (if (= (car a) (car b)) (< (cadr a) (cadr b)) (< (car a) (car b)))))
)

(defun srsmoke:restored-trim-range (axis scale / tag data first last restored expected)
  (setq tag (list (cons 1005 (cdr (assoc 5 (entget axis)))) '(1040 . 0.0) (cons 1040 (* 100.0 scale)))
        data (list '(0 . "LWPOLYLINE")
               (list -3 (list "SR-JUNCTION-EDIT" '(1070 . 2)
                          (cons 1040 (* 70.0 scale)) (cons 1040 (* 100.0 scale)))))
        first (list 0.0 (* 3.5 scale) 0.0)
        last (list (* 70.0 scale) (* 3.5 scale) 0.0)
        restored (list (* 90.0 scale) (* 3.5 scale) 0.0)
        expected (list (list (* 90.0 scale) (* 100.0 scale))))
  (srsmoke:check "re-extending the edge restores paint from station 70 to 90"
    (srj:edge-trim-ranges (list nil data (list first last) nil tag) (list first restored)) expected)
  (srsmoke:check "reverse edge restores the same interval"
    (srj:edge-trim-ranges (list nil data (list last first) nil tag) (list restored first)) expected)
)

(defun srsmoke:taper-entity (axis stations / record)
  (setq record (vl-some '(lambda (item) (if (srj:ramp-taper-mark-p (car item) axis stations) item))
                 (srj:ramp-records)))
  (car record)
)

(defun c:SRSMOKERAMP (/ scale main ramp owner pair profile lane direction plan merge width dims
                        tag old count stripe ramp-anchor expected-ranges old-taper new-taper stations
                        srsmoke:passed srsmoke:failed)
  (cond
    ((or (/= "Model" (getvar "CTAB")) (ssget "_X" '((410 . "Model"))))
     (princ "\nRun in the Model tab of a new blank test drawing."))
    ((not (and (sr:modelspace-p) (= 0 (logand 10 (getvar "UNDOCTL")))))
     (princ "\nEnable UNDO (All) and close any open undo group before testing."))
    (T
     (if (null (sr:read-drawing-units)) (sr:write-drawing-units "m" "m"))
     (setvar "FILLMODE" 1)
     (setq srsmoke:passed 0 srsmoke:failed 0
           scale (sr:unit-scale)
           main (srsmoke:line 0.0 0.0 200.0 0.0 scale "SR-TEST-MAIN")
           ramp (srsmoke:line 80.0 3.5 120.0 13.5 scale "SR-TEST-RAMP")
           owner (cdr (assoc 5 (entget main)))
           pair (list owner (cdr (assoc 5 (entget ramp))))
           lane (list (list "Lane" (* 3.5 scale)))
           profile (list lane lane)
           dims '(0.12 3.0 6.0 0.12)
           width (* (car dims) scale)
           direction (droad:unit-vec '(4.0 1.0 0.0))
           plan (srj:ramp-layout '(0.0 0.0 0.0) '(1.0 0.0 0.0) (* 200.0 scale) profile
                  (* 35.0 scale) (list (* 80.0 scale) (* 3.5 scale) 0.0)
                  direction (list (* 3.5 scale) 0.0) (* 30.0 scale) (* 0.05 scale))
           merge (srj:ramp-layout '(0.0 0.0 0.0) '(1.0 0.0 0.0) (* 200.0 scale) profile
                   (* 125.0 scale) (list (* 80.0 scale) (* 3.5 scale) 0.0)
                   (droad:unit-vec '(-4.0 1.0 0.0)) (list 0.0 (* 3.5 scale)) (* 30.0 scale) (* 0.05 scale)))
     (srsmoke:check "exit taper and gore" (not (null plan)) T)
     (srsmoke:check "reverse taper for merge" (not (null merge)) T)
     (srsmoke:restored-trim-range main scale)
     (if (and plan (sr:quick-build (list main) profile "NoCenter" dims)
                   (sr:quick-build (list ramp) (list lane nil) "NoCenter" dims))
       (progn
         (setq plan (srj:ramp-markings plan width width (* 4.0 scale))
               stripe (cadr (assoc 'markings plan))
               ramp-anchor (mapcar '- (caddr (assoc 'edge plan))
                             (srj:scaled (cdr (assoc 'ramp-outward plan)) (* 0.5 width)))
               expected-ranges (list (list 0.0 (* 35.0 scale)) (list 0.0 (* 200.0 scale))
                                     (list (* 80.0 scale) (* 200.0 scale)))
               tag (srj:ramp-tag "Diverge" main ramp (cdr (assoc 'side plan)) (cdr (assoc 'stations plan))))
         (srsmoke:check "taper stripe joins the main edge stripe"
           (car stripe) (list (* 35.0 scale) (- (* 3.5 scale) (* 0.5 width)) 0.0))
         (srsmoke:check "taper stripe reaches the ramp edge stripe"
           (and (last stripe)
                (equal 0.0 (/ (srj:cross (mapcar '- (last stripe) ramp-anchor) direction) scale) 1e-9)
                (>= (srj:dot (mapcar '- (last stripe) ramp-anchor) direction) (- (sr:tol 1e-8)))) T)
         (if (srsmoke:check "build ramp overlay" (srj:ramp-commit pair nil plan width tag) T)
           (progn
             (setq old (srj:ramp-records) count (length old))
             (srsmoke:check "two owned hatch faces"
               (length (vl-remove-if-not '(lambda (item) (equal "HATCH" (cdr (assoc 0 (entget (car item)))))) old)) 2)
             (srsmoke:check "outside stripe stops and resumes at expected stations"
               (srsmoke:ramp-stripe-ranges main) expected-ranges)
             (sr:style-change main (list profile nil) "NoCenter" dims)
             (srsmoke:check "SRSTYLE retains the stripe opening"
               (srsmoke:ramp-stripe-ranges main) expected-ranges)
             (srsmoke:check "unchanged corridor Rebuild" (sr:build main (list profile nil)) T)
             (srsmoke:check "Rebuild retains one layout" (length (srj:ramp-records)) count)
             (srsmoke:check "reapplying replaces overlay" (srj:ramp-commit pair old plan width tag) T)
             (srsmoke:check "reapply retains entity count" (length (srj:ramp-records)) count)
             (srsmoke:check "old ramp entities erased" (vl-some 'entget (mapcar 'car old)) nil)
             (setq stations (cdr (assoc 'stations plan))
                   old-taper (srsmoke:taper-entity main stations))
             (sr:style-change main (list profile nil) "NoCenter" (cons 0.25 (cdr dims)))
             (setq new-taper (srsmoke:taper-entity main stations))
             (if (srsmoke:check "changing stripe width replaces the linked taper"
                   (and old-taper new-taper (not (eq old-taper new-taper)) (null (entget old-taper))) T)
               (progn
                 (srsmoke:check "new taper fits the narrower ramp stripe"
                   (cdr (assoc 43 (entget new-taper))) width)
                 (srsmoke:check "taper joins the resized main stripe"
                   (/ (cadr (vlax-curve-getStartPoint new-taper)) scale) 3.375)))
             (srsmoke:check "width change does not duplicate the junction" (length (srj:ramp-records)) count)
             (srsmoke:check "remove ramp layout" (srj:ramp-commit pair (srj:ramp-records) nil nil nil) T)
             (srsmoke:check "both original outside stripes restored" (length (srsmoke:ramp-stripes main)) 2))))
       (srsmoke:check "prepare ramp fixture" nil T))
     (princ (strcat "\nSRSMOKERAMP: " (itoa srsmoke:passed) " passed, " (itoa srsmoke:failed) " failed."))))
  (princ)
)

;;; Creates two painted, asymmetric roads for the live FromRoads check.
(defun c:SRSMOKETEE (/ scale main branch first second)
  (cond
    ((not (sr:ready-p)) nil)
    ((ssget "_X" '((410 . "Model")))
     (princ "\nUse a blank Model Space drawing. SRSMOKETEE leaves fixture geometry."))
    (T
     (setq scale (sr:unit-scale)
           main (srsmoke:line -60.0 0.0 40.0 0.0 scale "SR-TEST-MAIN")
           branch (srsmoke:line 0.0 0.015 12.0 42.0 scale "SR-TEST-BRANCH")
           first (sr:scale-default-profile '((("Lane" 3.0)) (("Lane" 4.0))))
           second (sr:scale-default-profile '((("Lane" 2.0)) (("Lane" 2.0)))))
     (if (and main branch
              (sr:quick-build (list main) first "YellowDash" (sr:style-dimensions nil))
              (sr:quick-build (list branch) second "WhiteDash" (sr:style-dimensions nil)))
       (progn
         (vl-cmdf "_.ZOOM" "_Extents")
         (princ "\nFixture ready. Use Junction Layout > FromRoads and select both corridors.")))))
  (princ)
)

;;; Reference fixture for an S-shaped Draw Lane connector.
(defun c:SRSMOKELANE (/ scale first second road section profile road-profile)
  (cond
    ((not (sr:ready-p)) nil)
    ((ssget "_X" '((410 . "Model")))
     (princ "\nUse a blank Model Space drawing. SRSMOKELANE leaves fixture geometry."))
    (T
     (setq scale (sr:unit-scale)
           first (srsmoke:line 0.0 0.0 25.0 0.0 scale "SR-TEST-MAIN")
           second (srsmoke:line 45.0 8.0 75.0 8.0 scale "SR-TEST-BRANCH")
           road (srsmoke:line 45.0 -10.0 75.0 -10.0 scale "SR-TEST-ROAD")
           road-profile (sr:scale-default-profile '((("Lane" 3.5)) (("Lane" 3.5))))
           section (sr:lane-section (* 3.5 scale) '("NoCenter" nil))
           profile (car section))
     (if (and first second road
              (sr:build-road-batch (list first) nil profile "NoCenter" (sr:style-dimensions nil)
                '("SR-LANE" (1000 . "Link")) nil)
              (sr:build-road-batch (list second) nil profile "NoCenter" (sr:style-dimensions nil)
                '("SR-LANE" (1000 . "Link")) nil)
              (sr:quick-build (list road) road-profile "WhiteDash" (sr:style-dimensions nil)))
       (progn
         (vl-cmdf "_.ZOOM" "_Extents")
         (princ "\nFixture ready. Connect the first link to the second or pick a travel lane on SR-TEST-ROAD.")))))
  (princ)
)
