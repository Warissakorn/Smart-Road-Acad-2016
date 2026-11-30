;;; ==========================================================================
;;; AutoLISP: Smart Road & Auto-Junction Generator (ASCII Safe Version)
;;; Commands:
;;;   SMARTROADTOOLBAR - Show the Smart Road toolbar
;;;   SMARTROAD - Open the road settings dialog
;;;   DROAD - Draw new road (Line & Arc) with auto-junction & fillet
;;;   RNET  - Convert multiple centerlines (Line/Arc/Polyline) to road network
;;;   SRROAD, SRWALK, SRTRANSIT, SRJUNCTION, SREDIT - 2D corridor and plan tools
;;;   SRQUICK, SRPROFILE, SRSECTION - Quick corridor build, profile and section edit
;;;   SRDRAWROAD, SRBUILDROAD - Sketch or build roads from existing alignments
;;;   SRCONNECT, SRSTYLE - Join existing edges and finish road surfaces
;;;   SRSETTINGS - Plugin units and default dimensions, per drawing or user
;;; ==========================================================================

(vl-load-com)

(defun droad:sync-units (/ scale ratio)
  (setq scale (sr:unit-scale))
  (cond
    ((null *droad-unit-scale*)
     (setq *droad-width* (sr:default 'road-width) *droad-fillet* (sr:default 'junction-radius)))
    ((/= scale *droad-unit-scale*)
     (setq ratio (/ scale *droad-unit-scale*)
           *droad-width* (* *droad-width* ratio)
           *droad-fillet* (* *droad-fillet* ratio))))
  (setq *droad-unit-scale* scale)
)

;; --------------------------------------------------------------------------
;; 1. Layer Setup (ROAD-CENTER and ROAD-EDGE)
;; --------------------------------------------------------------------------
(defun sr:drop (count items)
  (repeat count (setq items (cdr items)))
  items
)

(defun droad:ensure-layers (doc / lyrs lyr-c lyr-e)
  (setq lyrs (vla-get-Layers doc))
  (if (not (tblsearch "LTYPE" "CENTER"))
    (progn
      (vl-catch-all-apply 'vla-Load (list (vla-get-Linetypes doc) "CENTER" "acadiso.lin"))
      (if (not (tblsearch "LTYPE" "CENTER"))
        (vl-catch-all-apply 'vla-Load (list (vla-get-Linetypes doc) "CENTER" "acad.lin"))
      )
    )
  )
  (if (not (tblsearch "LAYER" "ROAD-CENTER"))
    (progn
      (setq lyr-c (vla-Add lyrs "ROAD-CENTER"))
      (vla-put-Color lyr-c 1)
      (if (tblsearch "LTYPE" "CENTER") (vla-put-Linetype lyr-c "CENTER"))
    )
  )
  (if (not (tblsearch "LAYER" "ROAD-EDGE"))
    (progn
      (setq lyr-e (vla-Add lyrs "ROAD-EDGE"))
      (vla-put-Color lyr-e 3)
    )
  )
  (princ)
)

;; Size the CENTER pattern as 50.8 mm on paper (the acadiso.lin length) at the
;; default plot scale, whichever .lin defined it and whatever LTSCALE is.
(defun droad:center-ltscale (/ pattern)
  (setq pattern (cdr (assoc 40 (tblsearch "LTYPE" "CENTER"))))
  (if (and pattern (> pattern 0.0) (> (getvar "LTSCALE") 0.0))
    (/ (* 50.8 0.001 (sr:default-m 'plot-scale) (sr:unit-scale)) pattern (getvar "LTSCALE"))
    1.0)
)

;; --------------------------------------------------------------------------
;; 2. Store & Read Road Width via XData
;; --------------------------------------------------------------------------
(defun droad:set-width-xdata (en w / ed)
  (regapp "DROAD_APP")
  (setq ed (entget en))
  (setq ed (append ed (list (list -3 (list "DROAD_APP" (cons 1040 (float w)))))))
  (entmod ed)
)

(defun droad:get-width-xdata (en def-w / xd app val)
  (setq xd (assoc -3 (entget en '("DROAD_APP"))))
  (if (and xd
           (setq app (cdr (assoc "DROAD_APP" (cdr xd))))
           (setq val (cdr (assoc 1040 app))))
    val
    def-w
  )
)

;; --------------------------------------------------------------------------
;; 3. Geometry & Corridor Helper Functions
;; --------------------------------------------------------------------------
(defun droad:flat-to-pts (lst / pts)
  (while lst
    (setq pts (cons (list (car lst) (cadr lst) (caddr lst)) pts)
          lst (cdddr lst))
  )
  (reverse pts)
)

(defun droad:wcs-angle (p1 p2 / dx dy)
  (setq dx (- (car p2) (car p1))
        dy (- (cadr p2) (cadr p1)))
  (if (and (= dx 0.0) (= dy 0.0))
    0.0
    (atan dy dx)
  )
)

(defun droad:ccw-diff (a1 a2 / d)
  (setq d (rem (- a2 a1) (* 2.0 pi)))
  (if (< d 0.0) (+ d (* 2.0 pi)) d)
)

(defun droad:unit-vec (v / len)
  (setq len (distance '(0.0 0.0 0.0) v))
  (if (> len 0.0)
    (mapcar '(lambda (x) (/ x len)) v)
    '(1.0 0.0 0.0)
  )
)

(defun droad:dedupe-pts (pts tol / res p)
  (foreach p pts
    (if (not (vl-some '(lambda (q) (<= (distance p q) tol)) res))
      (setq res (cons p res))
    )
  )
  (reverse res)
)

(defun droad:point-in-corridor-p (pt cl-en half-w / p-close d prm s-prm e-prm deriv vec)
  (if (and cl-en (entget cl-en))
    (progn
      (setq p-close (vlax-curve-getClosestPointTo cl-en pt)
            d       (distance pt p-close))
      (if (< d (- half-w (sr:tol 1e-3)))
        (if (vlax-curve-isClosed cl-en)
          T
          (progn
            (setq prm   (vlax-curve-getParamAtPoint cl-en p-close)
                  s-prm (vlax-curve-getStartParam cl-en)
                  e-prm (vlax-curve-getEndParam cl-en))
            (cond
              ((<= (abs (- prm s-prm)) 1e-4)
               (setq deriv (vlax-curve-getFirstDeriv cl-en s-prm)
                     vec   (mapcar '- pt (vlax-curve-getStartPoint cl-en)))
               (>= (apply '+ (mapcar '* vec deriv)) (- (sr:area-tol 1e-3))))
              ((<= (abs (- prm e-prm)) 1e-4)
               (setq deriv (vlax-curve-getFirstDeriv cl-en e-prm)
                     vec   (mapcar '- pt (vlax-curve-getEndPoint cl-en)))
               (<= (apply '+ (mapcar '* vec deriv)) (sr:area-tol 1e-3)))
              (T T)
            )
          )
        )
        nil
      )
    )
    nil
  )
)

(defun droad:explode-to-simple (vla-obj / nm exp-res lyr o)
  (setq nm (vla-get-ObjectName vla-obj))
  (cond
    ((or (= nm "AcDbLine") (= nm "AcDbArc"))
     (list vla-obj))
    ((wcmatch nm "*Polyline*")
     (setq lyr     (vla-get-Layer vla-obj)
           exp-res (vl-catch-all-apply 'vlax-invoke (list vla-obj 'Explode)))
     (if (not (vl-catch-all-error-p exp-res))
       (progn
         (foreach o exp-res (vla-put-Layer o lyr))
         (vla-Delete vla-obj)
         exp-res
       )
       (list vla-obj)
     ))
    (T (list vla-obj))
  )
)

(defun droad:split-simple-curve (vla-obj pts spc / en p-start p-end prms pt pt-on prm clean-prms all-prms res u1 u2 pt1 pt2 pt-m lyr obj-name cen rad a1 am a2 new-o)
  (if (or (not vla-obj) (vlax-erased-p vla-obj))
    nil
    (progn
      (setq en      (vlax-vla-object->ename vla-obj)
            p-start (vlax-curve-getStartParam en)
            p-end   (vlax-curve-getEndParam en))
      (foreach pt pts
        (setq pt-on (vlax-curve-getClosestPointTo en pt))
        (if (<= (distance pt pt-on) (sr:tol 1e-3))
          (progn
            (setq prm (vlax-curve-getParamAtPoint en pt-on))
            (if (and prm
                     (> (- prm p-start) 1e-4)
                     (> (- p-end prm) 1e-4))
              (setq prms (cons prm prms))
            )
          )
        )
      )
      (if (null prms)
        (list vla-obj)
        (progn
          (setq prms (vl-sort prms '<))
          (foreach prm prms
            (if (or (null clean-prms) (> (abs (- prm (car clean-prms))) 1e-4))
              (setq clean-prms (cons prm clean-prms))
            )
          )
          (setq clean-prms (reverse clean-prms)
                all-prms   (append (list p-start) clean-prms (list p-end))
                lyr        (vla-get-Layer vla-obj)
                obj-name   (vla-get-ObjectName vla-obj))
          (while (cdr all-prms)
            (setq u1       (car all-prms)
                  u2       (cadr all-prms)
                  all-prms (cdr all-prms)
                  pt1      (vlax-curve-getPointAtParam en u1)
                  pt2      (vlax-curve-getPointAtParam en u2))
            (cond
              ((= obj-name "AcDbLine")
               (setq new-o (vla-AddLine spc (vlax-3d-point pt1) (vlax-3d-point pt2)))
               (vla-put-Layer new-o lyr)
               (setq res (cons new-o res)))
              ((= obj-name "AcDbArc")
               (setq pt-m (vlax-curve-getPointAtParam en (* 0.5 (+ u1 u2)))
                     cen  (vlax-get vla-obj 'Center)
                     rad  (vla-get-Radius vla-obj)
                     a1   (droad:wcs-angle cen pt1)
                     am   (droad:wcs-angle cen pt-m)
                     a2   (droad:wcs-angle cen pt2))
               (if (< (droad:ccw-diff a1 am) (droad:ccw-diff a1 a2))
                 (setq new-o (vla-AddArc spc (vlax-3d-point cen) rad a1 a2))
                 (setq new-o (vla-AddArc spc (vlax-3d-point cen) rad a2 a1))
               )
               (vla-put-Layer new-o lyr)
               (setq res (cons new-o res)))
            )
          )
          (vla-Delete vla-obj)
          (reverse res)
        )
      )
    )
  )
)

;; --------------------------------------------------------------------------
;; 4. Auto-Extend Centerline Ends When Snapped to Existing Road Edge
;; --------------------------------------------------------------------------
(defun droad:extend-cl-to-junctions (cl-en def-w spc / ss-cl i ocl old-cls p-s p-e near-s near-e old-w d u-dir p-far tmp-ln raw-int hits p-hit ext-ln was-lw reach tolerance)
  (if (not (vlax-curve-isClosed cl-en))
    (progn
      (setq ss-cl (ssget "_X" (list '(0 . "LINE,ARC,LWPOLYLINE") '(8 . "ROAD-CENTER") (cons 410 "Model"))))
      (if ss-cl
        (progn
          (setq i 0)
          (repeat (sslength ss-cl)
            (setq ocl (ssname ss-cl i)
                  i   (1+ i))
            (if (not (equal ocl cl-en))
              (setq old-cls (cons ocl old-cls))
            )
          )
        )
      )
      (if old-cls
        (progn
          (setq reach (sr:tol 0.35) tolerance (sr:tol 1e-3))
          ;; Check Start Point
          (setq p-s (vlax-curve-getStartPoint cl-en))
          (if (not (vl-some '(lambda (c) (<= (distance p-s (vlax-curve-getClosestPointTo c p-s)) tolerance)) old-cls))
            (progn
              (foreach ocl old-cls
                (setq old-w (droad:get-width-xdata ocl def-w)
                      d     (distance p-s (vlax-curve-getClosestPointTo ocl p-s)))
                (if (and (null near-s) (<= d (+ (* 0.5 old-w) reach)))
                  (setq near-s (cons ocl old-w))
                )
              )
              (if near-s
                (progn
                  (setq u-dir   (droad:unit-vec (vlax-curve-getFirstDeriv cl-en (vlax-curve-getStartParam cl-en)))
                        p-far   (mapcar '- p-s (mapcar '(lambda (x) (* x (* 1.5 (cdr near-s)))) u-dir))
                        tmp-ln  (vla-AddLine spc (vlax-3d-point p-s) (vlax-3d-point p-far))
                        raw-int (vl-catch-all-apply 'vlax-invoke (list tmp-ln 'IntersectWith (vlax-ename->vla-object (car near-s)) acExtendNone)))
                  (vla-Delete tmp-ln)
                  (if (and (not (vl-catch-all-error-p raw-int)) raw-int)
                    (progn
                      (setq hits  (vl-sort (droad:flat-to-pts raw-int) '(lambda (a b) (< (distance p-s a) (distance p-s b))))
                            p-hit (car hits))
                      (if (> (distance p-s p-hit) tolerance)
                        (progn
                          (setq ext-ln (vla-AddLine spc (vlax-3d-point p-hit) (vlax-3d-point p-s))
                                was-lw (= (cdr (assoc 0 (entget cl-en))) "LWPOLYLINE"))
                          (vla-put-Layer ext-ln "ROAD-CENTER")
                          (setvar "PEDITACCEPT" 1)
                          (vl-cmdf "_.PEDIT" cl-en "_Join" (ssadd (vlax-vla-object->ename ext-ln)) "" "")
                          (if (= 1 (logand 1 (getvar "CMDACTIVE"))) (command))
                          (if (and (not was-lw) (null (entget cl-en))) (setq cl-en (entlast)))
                        )
                      )
                    )
                  )
                )
              )
            )
          )
          ;; Check End Point
          (setq p-e (vlax-curve-getEndPoint cl-en))
          (if (not (vl-some '(lambda (c) (<= (distance p-e (vlax-curve-getClosestPointTo c p-e)) tolerance)) old-cls))
            (progn
              (foreach ocl old-cls
                (setq old-w (droad:get-width-xdata ocl def-w)
                      d     (distance p-e (vlax-curve-getClosestPointTo ocl p-e)))
                (if (and (null near-e) (<= d (+ (* 0.5 old-w) reach)))
                  (setq near-e (cons ocl old-w))
                )
              )
              (if near-e
                (progn
                  (setq u-dir   (droad:unit-vec (vlax-curve-getFirstDeriv cl-en (vlax-curve-getEndParam cl-en)))
                        p-far   (mapcar '+ p-e (mapcar '(lambda (x) (* x (* 1.5 (cdr near-e)))) u-dir))
                        tmp-ln  (vla-AddLine spc (vlax-3d-point p-e) (vlax-3d-point p-far))
                        raw-int (vl-catch-all-apply 'vlax-invoke (list tmp-ln 'IntersectWith (vlax-ename->vla-object (car near-e)) acExtendNone)))
                  (vla-Delete tmp-ln)
                  (if (and (not (vl-catch-all-error-p raw-int)) raw-int)
                    (progn
                      (setq hits  (vl-sort (droad:flat-to-pts raw-int) '(lambda (a b) (< (distance p-e a) (distance p-e b))))
                            p-hit (car hits))
                      (if (> (distance p-e p-hit) tolerance)
                        (progn
                          (setq ext-ln (vla-AddLine spc (vlax-3d-point p-e) (vlax-3d-point p-hit))
                                was-lw (= (cdr (assoc 0 (entget cl-en))) "LWPOLYLINE"))
                          (vla-put-Layer ext-ln "ROAD-CENTER")
                          (setvar "PEDITACCEPT" 1)
                          (vl-cmdf "_.PEDIT" cl-en "_Join" (ssadd (vlax-vla-object->ename ext-ln)) "" "")
                          (if (= 1 (logand 1 (getvar "CMDACTIVE"))) (command))
                          (if (and (not was-lw) (null (entget cl-en))) (setq cl-en (entlast)))
                        )
                      )
                    )
                  )
                )
              )
            )
          )
        )
      )
    )
  )
  cl-en
)

;; --------------------------------------------------------------------------
;; 5. Offset Edges, Trim Junctions & Apply Curb Fillets
;; --------------------------------------------------------------------------
(defun droad:process-road (cl-en width fillet-rad spc / half-w vla-cl off1 off2 new-off new-simple new-enames o no oo ss-cl ss-ed i en old-cls old-edge-vlas hit-p raw active-old-simple all-int-pts split-new split-old kept-old kept-new p-mid)
  (setq half-w (* 0.5 width)
        cl-en  (droad:extend-cl-to-junctions cl-en width spc)
        vla-cl (vlax-ename->vla-object cl-en))

  ;; Offset Left & Right Road Edges
  (setq off1 (vl-catch-all-apply 'vlax-invoke (list vla-cl 'Offset half-w))
        off2 (vl-catch-all-apply 'vlax-invoke (list vla-cl 'Offset (- half-w))))

  (if (or (vl-catch-all-error-p off1) (vl-catch-all-error-p off2) (null off1) (null off2))
    (progn
      (if (listp off1) (foreach o off1 (vla-Delete o)))
      (if (listp off2) (foreach o off2 (vla-Delete o)))
      (princ "\nCannot offset both sides of the centerline at this width.")
      (exit)
    )
  )
  (vla-put-Layer vla-cl "ROAD-CENTER")
  (vla-put-LinetypeScale vla-cl (droad:center-ltscale))
  (droad:set-width-xdata cl-en width)
  (setq new-off (append off1 off2))

  (foreach o new-off
    (vla-put-Layer o "ROAD-EDGE")
    (setq new-simple (append new-simple (droad:explode-to-simple o)))
  )
  (setq new-enames (mapcar 'vlax-vla-object->ename new-simple))

  ;; Collect Existing Centerlines
  (setq ss-cl (ssget "_X" (list '(0 . "LINE,ARC,LWPOLYLINE") '(8 . "ROAD-CENTER") (cons 410 "Model"))))
  (if ss-cl
    (progn
      (setq i 0)
      (repeat (sslength ss-cl)
        (setq en (ssname ss-cl i)
              i  (1+ i))
        (if (not (equal en cl-en))
          (setq old-cls (cons en old-cls))
        )
      )
    )
  )

  ;; Collect Existing Road Edges
  (setq ss-ed (ssget "_X" (list '(0 . "LINE,ARC,LWPOLYLINE") '(8 . "ROAD-EDGE") (cons 410 "Model"))))
  (if ss-ed
    (progn
      (setq i 0)
      (repeat (sslength ss-ed)
        (setq en (ssname ss-ed i)
              i  (1+ i))
        (if (not (member en new-enames))
          (setq old-edge-vlas (cons (vlax-ename->vla-object en) old-edge-vlas))
        )
      )
    )
  )

  ;; Filter Intersecting Old Edges
  (foreach o old-edge-vlas
    (setq hit-p nil)
    (foreach no new-simple
      (setq raw (vl-catch-all-apply 'vlax-invoke (list o 'IntersectWith no acExtendNone)))
      (if (and (not (vl-catch-all-error-p raw)) raw)
        (setq hit-p T)
      )
    )
    (if hit-p
      (setq active-old-simple (append active-old-simple (droad:explode-to-simple o)))
      (progn
        (setq en    (vlax-vla-object->ename o)
              p-mid (vlax-curve-getPointAtParam en (* 0.5 (+ (vlax-curve-getStartParam en) (vlax-curve-getEndParam en)))))
        (if (and (droad:point-in-corridor-p (vlax-curve-getStartPoint en) cl-en half-w)
                 (droad:point-in-corridor-p p-mid cl-en half-w)
                 (droad:point-in-corridor-p (vlax-curve-getEndPoint en) cl-en half-w))
          (vla-Delete o)
        )
      )
    )
  )

  ;; Split & Trim Overlapping Segments at Junctions
  (if active-old-simple
    (progn
      (foreach no new-simple
        (foreach oo active-old-simple
          (setq raw (vl-catch-all-apply 'vlax-invoke (list no 'IntersectWith oo acExtendNone)))
          (if (and (not (vl-catch-all-error-p raw)) raw)
            (setq all-int-pts (append all-int-pts (droad:flat-to-pts raw)))
          )
        )
      )
      (setq all-int-pts (droad:dedupe-pts all-int-pts (sr:tol 1e-3)))

      (foreach no new-simple
        (setq split-new (append split-new (droad:split-simple-curve no all-int-pts spc)))
      )
      (foreach oo active-old-simple
        (setq split-old (append split-old (droad:split-simple-curve oo all-int-pts spc)))
      )

    )
    (setq split-new new-simple)
  )

  (foreach o split-old
    (if (droad:edge-in-road-p o (list cl-en) width)
      (vla-Delete o)
      (setq kept-old (cons o kept-old))
    )
  )
  (foreach o split-new
    (if (droad:edge-in-road-p o old-cls width)
      (vla-Delete o)
      (setq kept-new (cons o kept-new))
    )
  )
  (if (> fillet-rad 0.0)
    (droad:fillet-junctions kept-new kept-old fillet-rad)
  )
  cl-en
)

(defun droad:edge-in-road-p (obj centers default-width / en mid)
  (setq en (vlax-vla-object->ename obj)
        mid (vlax-curve-getPointAtParam en
              (* 0.5 (+ (vlax-curve-getStartParam en)
                        (vlax-curve-getEndParam en)))))
  (vl-some
    '(lambda (center)
       (droad:point-in-corridor-p mid center
         (* 0.5 (droad:get-width-xdata center default-width))))
    centers)
)

(defun droad:matching-ends (first second / p q match)
  (foreach p (list (vlax-curve-getStartPoint first) (vlax-curve-getEndPoint first))
    (foreach q (list (vlax-curve-getStartPoint second) (vlax-curve-getEndPoint second))
      (if (equal p q (sr:tol 1e-3)) (setq match p))
    )
  )
  match
)

(defun droad:fillet-junctions (new-edges old-edges radius / new old a b corner other-a other-b pick-a pick-b last-entity vec-a vec-b cosine tangent)
  (setvar "FILLETRAD" radius)
  (setvar "TRIMMODE" 1)
  (foreach new new-edges
    (foreach old old-edges
      (if (and (not (vlax-erased-p new)) (not (vlax-erased-p old))
               (= "AcDbLine" (vla-get-ObjectName new))
               (= "AcDbLine" (vla-get-ObjectName old))
               (setq a (vlax-vla-object->ename new)
                     b (vlax-vla-object->ename old)
                     corner (droad:matching-ends a b)))
        (progn
          (setq other-a (droad:opposite-end a corner)
                other-b (droad:opposite-end b corner)
                pick-a (mapcar '(lambda (x y) (* 0.5 (+ x y))) corner other-a)
                pick-b (mapcar '(lambda (x y) (* 0.5 (+ x y))) corner other-b)
                vec-a (droad:unit-vec (mapcar '- other-a corner))
                vec-b (droad:unit-vec (mapcar '- other-b corner))
                cosine (apply '+ (mapcar '* vec-a vec-b)))
          (if (and (equal (caddr other-a) (caddr other-b) (sr:tol 1e-8))
                   (< (abs cosine) 0.999999)
                   (setq tangent (* radius (sqrt (/ (+ 1.0 cosine) (- 1.0 cosine)))))
                   (< tangent (- (min (distance corner other-a) (distance corner other-b)) (sr:tol 1e-3))))
            (progn
              (setq last-entity (entlast))
              (vl-cmdf "_.FILLET" (list a (trans pick-a 0 1)) (list b (trans pick-b 0 1)))
              (if (and (not (equal last-entity (entlast)))
                       (= "ARC" (cdr (assoc 0 (entget (entlast))))))
                (vla-put-Layer (vlax-ename->vla-object (entlast)) "ROAD-EDGE")
              )
            )
          )
        )
      )
    )
  )
)

(defun droad:opposite-end (en pt / start)
  (setq start (vlax-curve-getStartPoint en))
  (if (equal start pt (sr:tol 1e-3)) (vlax-curve-getEndPoint en) start)
)

(defun droad:settings (/ width radius)
  (setq *droad-width* (sr:number "Road width" *droad-width* nil)
        *droad-fillet* (sr:number "Junction fillet radius, 0 for square corners" *droad-fillet* T))
)

(defun droad:restore (doc vars undo-open / item)
  (foreach item vars (setvar (car item) (cdr item)))
  (if undo-open (vla-EndUndoMark doc))
)

(defun sr:junction-layout-p (data / layer)
  (if (setq layer (cdr (assoc 8 data)))
    (member (strcase layer) '("SR-JUNCTION" "SR-ROUNDABOUT" "SR-TURN-LANE" "SR-JUNCTION-MARK")))
)

(defun droad:run (draw prompt-settings / *error* doc spc vars undo-open ss before en index processed skipped)
  (defun *error* (msg)
    (droad:restore doc vars undo-open)
    (if (and msg (not (wcmatch (strcase msg) "*CANCEL*,*QUIT*,*BREAK*")))
      (princ (strcat "\nSmart Road: " msg))
    )
    (if undo-open (princ "\nUse U to undo drawing changes from this run."))
    (princ)
  )
  (cond
    ((= 1 (getvar "CVPORT"))
     (princ "\nSwitch to Model space or activate a model viewport."))
    ((= 0 (logand 1 (getvar "UNDOCTL")))
     (princ "\nEnable UNDO (All) before running Smart Road."))
    ((not (sr:ensure-units)) nil)
    (T
     (droad:sync-units)
     (setq doc (vla-get-ActiveDocument (vlax-get-acad-object))
           spc (vla-get-ModelSpace doc)
           vars (mapcar '(lambda (name) (cons name (getvar name)))
                  '("PEDITACCEPT" "FILLETRAD" "TRIMMODE" "PLINEWID" "PLINETYPE"))
           processed 0
           skipped 0)
     (if prompt-settings (droad:settings))
     (if draw
       (progn
         (vla-StartUndoMark doc)
         (setq undo-open T before (entlast))
         (setvar "PLINEWID" 0.0)
         (setvar "PLINETYPE" 2)
         (princ "\nDraw the centerline with PLINE. Use Arc for curved sections.")
         (command "_.PLINE")
         (while (= 1 (logand 1 (getvar "CMDACTIVE"))) (command pause))
         (setq en (entlast))
         (if (and en (not (equal before en))
                  (= "LWPOLYLINE" (cdr (assoc 0 (entget en)))))
           (setq ss (ssadd en))
         )
       )
       (progn
         (princ "\nSelect centerlines (LINE, ARC or LWPOLYLINE): ")
         (setq ss (ssget "_:L" '((0 . "LINE,ARC,LWPOLYLINE") (410 . "Model"))))
       )
     )
     (if ss
       (progn
         (if (not undo-open)
           (progn (vla-StartUndoMark doc) (setq undo-open T))
         )
         (setq index 0)
         (repeat (sslength ss)
           (setq en (ssname ss index) index (1+ index))
           (if (and (not (assoc -3 (entget en '("SR-CORRIDOR" "SR-CORRIDOR-EDGE" "SR-ROAD-STYLE" "SR-TRANSIT-ANCHOR" "SR-RAMP"))))
                    (not (sr:junction-layout-p (entget en)))
                    (droad:planar-center-p en)
                    (not (droad:get-width-xdata en nil)))
             (progn
               (if (= 0 processed) (droad:ensure-layers doc))
               (droad:process-road en *droad-width* *droad-fillet* spc)
               (setq processed (1+ processed))
             )
             (setq skipped (1+ skipped))
           )
         )
         (princ (strcat "\nRoads created: " (itoa processed)
                        ". Centerlines skipped: " (itoa skipped) "."))
       )
     )
     (droad:restore doc vars undo-open)
    )
  )
  (princ)
)

(defun droad:planar-center-p (en / data kind start end)
  (setq data (entget en) kind (cdr (assoc 0 data))
        start (vlax-curve-getStartPoint en)
        end (vlax-curve-getEndPoint en))
  (and (> (vlax-curve-getDistAtParam en (vlax-curve-getEndParam en)) (sr:tol 1e-6))
       (if (= kind "LINE")
         (equal (caddr start) (caddr end) (sr:tol 1e-8))
         (equal (cdr (assoc 210 data)) '(0.0 0.0 1.0) 1e-8)))
)

(defun droad:write-dialog (file / line)
  (foreach line
    '("smart_road : dialog {"
      "  label = \"Smart Road\";"
      "  : boxed_column {"
      "    label = \"Road settings\";"
      "    : text { key = \"units\"; width = 40; }"
      "    : edit_box { key = \"width\"; label = \"Full road width\"; edit_width = 14; }"
      "    : edit_box { key = \"radius\"; label = \"Junction fillet radius\"; edit_width = 14; }"
      "    : text { label = \"Set the radius to 0 for square corners.\"; }"
      "  }"
      "  : text { key = \"message\"; width = 51; }"
      "  : row {"
      "    : button { key = \"draw\"; label = \"&Draw centerline\"; is_default = true; }"
      "    : button { key = \"select\"; label = \"&Select centerlines\"; }"
      "    : button { key = \"quick_profile\"; label = \"Quick Profile\"; }"
      "    : button { key = \"cancel\"; label = \"Cancel\"; is_cancel = true; }"
      "  }"
      "}")
    (write-line line file)
  )
)

(defun droad:accept-dialog (choice / width-text radius-text width radius)
  (setq width-text (vl-string-trim " " (get_tile "width"))
        radius-text (vl-string-trim " " (get_tile "radius"))
        width (sr:tile-length width-text *droad-width*)
        radius (sr:tile-length radius-text *droad-fillet*))
  (cond
    ((or (null width) (<= width 0.0))
     (set_tile "message" "Enter a road width greater than 0.")
     (mode_tile "width" 2)
     (mode_tile "width" 3))
    ((or (null radius) (< radius 0.0))
     (set_tile "message" "Enter a fillet radius of 0 or greater.")
     (mode_tile "radius" 2)
     (mode_tile "radius" 3))
    (T
     (setq *droad-width* width *droad-fillet* radius)
     (done_dialog choice))
  )
)

(defun droad:dialog ( / *error* path file dialog-id choice)
  (defun *error* (msg)
    (if file (close file))
    (if (and dialog-id (> dialog-id 0)) (unload_dialog dialog-id))
    (if (and path (findfile path)) (vl-file-delete path))
    (if (and msg (not (wcmatch (strcase msg) "*CANCEL*,*QUIT*,*BREAK*")))
      (princ (strcat "\nSmart Road: " msg))
    )
    (princ)
  )
  (setq path (vl-filename-mktemp "smart-road-" nil ".dcl")
        file (open path "w"))
  (if file
    (progn
      (droad:write-dialog file)
      (close file)
      (setq file nil dialog-id (load_dialog path))
      (if (and (> dialog-id 0) (new_dialog "smart_road" dialog-id))
        (progn
          (set_tile "units" (strcat "Enter lengths in " (sr:display-unit) "."))
          (set_tile "width" (sr:display-text *droad-width*))
          (set_tile "radius" (sr:display-text *droad-fillet*))
          (action_tile "width" "(set_tile \"message\" \"\")")
          (action_tile "radius" "(set_tile \"message\" \"\")")
          (action_tile "draw" "(droad:accept-dialog 1)")
          (action_tile "select" "(droad:accept-dialog 2)")
          (action_tile "quick_profile" "(done_dialog 3)")
          (action_tile "cancel" "(done_dialog 0)")
          (mode_tile "width" 2)
          (setq choice (start_dialog))
        )
        (princ "\nSmart Road could not load its settings dialog.")
      )
    )
    (princ "\nSmart Road could not write its temporary dialog file.")
  )
  (if (and dialog-id (> dialog-id 0)) (unload_dialog dialog-id))
  (if (findfile path) (vl-file-delete path))
  choice
)

(defun c:SMARTROAD (/ choice)
  (if (sr:ready-p)
    (progn
      (droad:sync-units)
      (setq choice (droad:dialog))
      (cond
        ((eq choice 1) (droad:run T nil))
        ((eq choice 2) (droad:run nil nil))
        ((eq choice 3) (c:SRPROFILE))
      )
    )
  )
  (princ)
)

(defun c:DROAD () (droad:run T T))
(defun c:RNET () (droad:run nil T))
(defun droad:toolbar-icons (/ roots root folder)
  (setq roots (mapcar 'getenv '("APPDATA" "PROGRAMDATA" "ProgramFiles")))
  (while (and roots (not folder))
    (setq root (car roots) roots (cdr roots))
    (if root
      (setq folder (findfile
        (strcat root "\\Autodesk\\ApplicationPlugins\\SmartRoad.bundle\\Contents\\Icons\\SmartRoadStyle16.bmp")))
    )
  )
  (if (not folder)
    (setq folder (findfile "SmartRoadStyle16.bmp"))
  )
  (if folder (vl-filename-directory folder))
)

(setq sr:toolbar-spec
  '(("Draw Road" "Sketch an alignment with a live road preview" "^C^CSRDRAWROAD " "SmartRoadDraw")
    ("Draw Lane" "Draw a single lane link or connect two lane links" "^C^CSRDRAWLANE " "SmartRoadQuick")
    ("Build from Alignments" "Build roads from selected lines, arcs and polylines" "SRBUILDROAD " "SmartRoadSelect")
    ("Cross Sections" "Set the active cross section or save and load named templates" "^C^CSRPROFILE " "SmartRoadCorridor")
    ("Edit Corridor" "Change the base section, edit stations or rebuild after an alignment edit" "^C^CSREDIT " "SmartRoadEdit")
    ("Edit by Points" "Pick two points to add or change a section of a corridor" "^C^CSRSECTION " "SmartRoadSection")
    ("Junction Layout" "Lay out a tee, cross junction, roundabout or turn lane" "^C^CSRJUNCTION " "SmartRoadJunction")
    ("Join Road Edges" "Preview and join two edges at one junction corner" "^C^CSRCONNECT " "SmartRoadConnect")
    ("Pedestrian Layout" "Build walkways or place a crossing, refuge or ramp symbol" "^C^CSRWALK " "SmartRoadWalk")
    ("Transit Layout" "Build bus or rail corridors and place stops or platforms" "^C^CSRTRANSIT " "SmartRoadTransit")
    ("Surface & Markings" "Apply or clear pavement fills and lane markings" "^C^CSRSTYLE " "SmartRoadStyle")
    ("Settings" "Set units, dimensions, markings and plot scale for this drawing or as your defaults" "^C^CSRSETTINGS " "SmartRoadSettings")))

(defun droad:toolbar-buttons (toolbar folder index / spec button base)
  (foreach spec sr:toolbar-spec
    (setq button (vla-AddToolbarButton toolbar index (car spec) (cadr spec)
                                       (caddr spec) :vlax-false)
          base (strcat folder "\\" (cadddr spec)))
    (vla-SetBitmaps button (strcat base "16.bmp") (strcat base "32.bmp"))
    (setq index (1+ index)))
)

(defun droad:toolbar-current-p (toolbar / index matches spec)
  (setq index 0 matches (= (vla-get-Count toolbar) (length sr:toolbar-spec)))
  (foreach spec sr:toolbar-spec
    (if matches
      (setq matches (equal (vla-get-Name (vla-Item toolbar index)) (car spec))
            index (1+ index))))
  matches
)

(defun droad:toolbar (show / groups toolbars toolbar folder icon result create start index)
  (setq groups (vla-get-MenuGroups (vlax-get-acad-object))
        toolbars (vla-get-Toolbars (vla-Item groups 0))
        toolbar (vl-catch-all-apply 'vla-Item (list toolbars "Smart Road"))
        create (vl-catch-all-error-p toolbar))
  (cond
    ((and create (not show)) nil)
    ((and (not create) (droad:toolbar-current-p toolbar))
     (if show (vla-put-Visible toolbar :vlax-true)))
    (T
     (setq folder (droad:toolbar-icons))
     (if (and show (not folder))
       (if (setq icon (getfiled "Locate SmartRoadStyle16.bmp in the Icons folder"
                              "SmartRoadStyle16.bmp" "bmp" 0))
         (setq folder (vl-filename-directory icon))))
     (if folder
       (progn
         (if create (setq toolbar (vla-Add toolbars "Smart Road")))
         (setq start (vla-get-Count toolbar)
               result (vl-catch-all-apply 'droad:toolbar-buttons (list toolbar folder start)))
         (if (vl-catch-all-error-p result)
           (progn
             (if create
               (vla-Delete toolbar)
               (while (> (vla-get-Count toolbar) start)
                 (vla-Delete (vla-Item toolbar (1- (vla-get-Count toolbar))))))
             (princ (strcat "\nSmart Road toolbar: " (vl-catch-all-error-message result))))
           (progn
             (setq index start)
             (repeat start
               (setq index (1- index))
               (vla-Delete (vla-Item toolbar index)))
             (if create (vla-Dock toolbar acToolbarDockTop))
             (vla-put-Visible toolbar (if show :vlax-true :vlax-false))))))))
  (princ)
)

(defun droad:hide-toolbar (/ group toolbar)
  (vlax-for group (vla-get-MenuGroups (vlax-get-acad-object))
    (setq toolbar (vl-catch-all-apply 'vla-Item (list (vla-get-Toolbars group) "Smart Road")))
    (if (not (vl-catch-all-error-p toolbar))
      (vla-put-Visible toolbar :vlax-false)))
  (princ)
)

(defun c:SMARTROADTOOLBAR (/ result)
  (setq result (vl-catch-all-apply 'droad:toolbar (list T)))
  (if (vl-catch-all-error-p result)
    (princ (strcat "\nSmart Road toolbar: " (vl-catch-all-error-message result)))
  )
  (princ)
)

;; Default dimensions in meters. Read them with sr:default (drawing units)
;; or sr:default-m (meters). Smart Road controls the drawing unit conversion.
(setq sr:defaults
  '((road-width . 7.0) (junction-radius . 2.0) (lane-width . 3.5)
    (crossing-span . 7.0) (crossing-depth . 3.0) (crossing-pitch . 0.75)
    (island-length . 2.0) (island-width . 1.5)
    (stop-length . 12.0) (stop-width . 1.5)
    (platform-length . 30.0) (platform-width . 3.0)
    (section-taper . 0.0) (transit-clearance . 0.0) (gore-spacing . 0.0)
    (marker-offset . 0.45) (marker-radius . 0.25)
    (turn-width . 3.25) (turn-length . 20.0) (turn-taper . 15.0)
    (approach-width . 7.0) (approach-length . 20.0)
    (roundabout-radius . 14.0) (roundabout-approach . 18.0)
    (centerline-tolerance . 0.05) (chord-tolerance . 0.005) (sample-step . 0.001)
    (plot-scale . 1000.0)
    (marking-width . 0.12) (marking-dash . 3.0) (marking-gap . 6.0) (marking-double-gap . 0.12)))

(defun sr:default-m (key / item)
  (if (setq item (assoc key (car (sr:settings))))
    (cdr item)
    (sr:inherited-m key))
)

(defun sr:default (key)
  (* (sr:unit-scale) (sr:default-m key))
)

;; Tolerances are given in meters; the values match the old literals so
;; metric drawings behave as before while other units scale with them.
(defun sr:tol (meters)
  (* meters (sr:unit-scale))
)

(defun sr:area-tol (square-meters / scale)
  (setq scale (sr:unit-scale))
  (* square-meters scale scale)
)

;; --------------------------------------------------------------------------
;; Settings: values in meters (plot scale is a ratio). A drawing's values,
;; kept in the SMARTROAD_SETTINGS dictionary, override the user's defaults
;; (registry, SmartRoad_Settings), which override sr:defaults.
;; --------------------------------------------------------------------------

;; Key, label, whether zero is allowed.
(setq sr:setting-items
  '((road-width "Road width for DROAD" nil)
    (junction-radius "Junction corner radius" T)
    (lane-width "Default lane width" nil)
    (approach-width "Junction approach width" nil)
    (approach-length "Junction approach length" nil)
    (roundabout-radius "Roundabout outer radius" nil)
    (roundabout-approach "Roundabout approach length" nil)
    (turn-width "Turn lane width" nil)
    (turn-length "Turn lane full-width length" nil)
    (turn-taper "Turn lane entry taper" nil)
    (crossing-span "Crosswalk span" nil)
    (crossing-depth "Crosswalk depth" nil)
    (crossing-pitch "Crosswalk stripe pitch" nil)
    (island-length "Island and ramp length" nil)
    (island-width "Island and ramp width" nil)
    (stop-length "Bus stop length" nil)
    (stop-width "Bus stop width" nil)
    (platform-length "Platform length" nil)
    (platform-width "Platform width" nil)
    (section-taper "Section transition length per end" T)
    (transit-clearance "Linked transit clearance from corridor" T)
    (gore-spacing "Ramp gore chevron spacing" T)
    (marking-width "Marking stripe width" nil)
    (marking-dash "Marking dash length" nil)
    (marking-gap "Marking gap between dashes" nil)
    (marking-double-gap "Clear gap between double stripes" nil)
    (centerline-tolerance "Junction centerline tolerance" T)
    (chord-tolerance "Curve chord tolerance" nil)
    (plot-scale "Plot scale 1:" nil)))

(defun sr:setting-valid-p (key value / item)
  (and (setq item (assoc key sr:setting-items)) (numberp value)
       (if (caddr item) (>= value 0.0) (> value 0.0)))
)

;; Keep only known keys with valid values, as (key . real) pairs.
(defun sr:clean-settings (pairs / result)
  (foreach pair pairs
    (if (and (listp pair) (sr:setting-valid-p (car pair) (cdr pair)) (not (assoc (car pair) result)))
      (setq result (cons (cons (car pair) (float (cdr pair))) result))))
  (reverse result)
)

(defun sr:settings-dictionary (create / nod entry)
  (setq nod (namedobjdict) entry (dictsearch nod "SMARTROAD_SETTINGS"))
  (cond
    (entry (cdr (assoc -1 entry)))
    (create (dictadd nod "SMARTROAD_SETTINGS"
              (entmakex '((0 . "DICTIONARY") (100 . "AcDbDictionary"))))))
)

(defun sr:read-drawing-settings (/ dict record data pairs)
  (if (and (setq dict (sr:settings-dictionary nil))
           (setq record (dictsearch dict "DEFAULTS"))
           (setq data (cdr (member '(1 . "SR-SETTINGS-1") record))))
    (while data
      (if (and (= 1 (caar data)) (cadr data) (= 40 (caadr data)))
        (setq pairs (cons (cons (read (cdar data)) (cdadr data)) pairs) data (cddr data))
        (setq data (cdr data)))))
  (sr:clean-settings (reverse pairs))
)

(defun sr:write-drawing-settings (pairs / dict old)
  (setq dict (sr:settings-dictionary T) old (dictsearch dict "DEFAULTS"))
  (if old
    (progn (dictremove dict "DEFAULTS") (entdel (cdr (assoc -1 old)))))
  (if pairs
    (dictadd dict "DEFAULTS"
      (entmakex (append '((0 . "XRECORD") (100 . "AcDbXrecord") (1 . "SR-SETTINGS-1"))
                        (apply 'append
                          (mapcar '(lambda (pair) (list (cons 1 (vl-symbol-name (car pair))) (cons 40 (cdr pair))))
                                  pairs))))))
  (setq sr:settings-cache nil *droad-unit-scale* nil)
)

(defun sr:read-user-settings (/ record)
  (setq record (vl-catch-all-apply 'read (list (getenv "SmartRoad_Settings"))))
  (if (and (listp record) (equal (car record) "SR-SETTINGS-1") (listp (cadr record)))
    (sr:clean-settings
      (mapcar '(lambda (pair) (if (and (listp pair) (= 'STR (type (car pair))))
                                (cons (read (car pair)) (cdr pair))))
              (cadr record))))
)

(defun sr:write-user-settings (pairs)
  (setenv "SmartRoad_Settings"
    (vl-prin1-to-string
      (list "SR-SETTINGS-1"
            (mapcar '(lambda (pair) (cons (vl-symbol-name (car pair)) (cdr pair))) pairs))))
  (setq sr:settings-cache nil *droad-unit-scale* nil)
)

;; (drawing-pairs user-pairs), read once per drawing session and after saving.
(defun sr:settings ()
  (if (null sr:settings-cache)
    (setq sr:settings-cache (list (sr:read-drawing-settings) (sr:read-user-settings))))
  sr:settings-cache
)

(defun sr:builtin-m (key / item)
  (if (setq item (assoc key sr:defaults))
    (cdr item)
    (progn (princ (strcat "\nSmart Road: no default named " (vl-princ-to-string key) ".")) (exit)))
)

;; Value without the drawing's own override: the user's default or built-in.
(defun sr:inherited-m (key / item)
  (if (setq item (assoc key (cadr (sr:settings)))) (cdr item) (sr:builtin-m key))
)

(defun sr:setting-source (key)
  (cond
    ((assoc key (car (sr:settings))) "drawing")
    ((assoc key (cadr (sr:settings))) "my default")
    (T "built-in"))
)

;; Editable 2D corridors and plan symbols.
(setq sr:bands
  '(("Lane" 3.5 7) ("Median" 2.0 2) ("Shoulder" 1.5 8)
    ("Parking" 2.5 8) ("Cycle" 1.75 4) ("Bus" 3.5 1)
    ("BRT" 3.5 1) ("Curb" 0.15 8) ("Walkway" 2.0 3)
    ("Rail" 1.435 6) ("TrackGap" 2.0 8) ("Platform" 3.0 5)))

;; Shared by the dialogs, command prompts and selection summaries.
;; Preserve small nonzero values even in the largest supported units.
(defun sr:format-number (value / magnitude text)
  (setq magnitude (abs value))
  (cond
    ((= magnitude 0.0) "0")
    ((or (< magnitude 1e-4) (>= magnitude 1e9)) (rtos value 1 8))
    (T
     (setq text (rtos value 2 8))
     (if (vl-string-search "." text)
       (vl-string-right-trim "." (vl-string-right-trim "0" text))
       text)))
)

(defun sr:read-number (text)
  (distof text (if (vl-string-search "E" (strcase text)) 1 2))
)

(defun sr:ask-length (label default allow-zero unit)
  (initget (if allow-zero 4 6))
  (getreal (strcat "\n" label ", " unit
                  (if default (strcat " <" (sr:format-number default) ">") "")
                  ": "))
)

;; Prompts for ordinary geometry return DWG coordinates.
(defun sr:number (label default allow-zero / units factor value)
  (setq units (sr:units-for-drawing)
        factor (sr:drawing-to-display-factor units)
        value (sr:ask-length label (if default (* default factor)) allow-zero (cadr units)))
  (if value (/ value factor) default)
)

(defun sr:length-summary (length)
  (strcat (sr:display-text length) " " (sr:display-unit))
)

(defun sr:display-text (length)
  (sr:format-number (sr:display-length length))
)

;; Keep CURRENT when text is unchanged to avoid losing precision to display rounding.
(defun sr:tile-length (text current / value)
  (cond
    ((and current (equal text (sr:display-text current))) current)
    ((setq value (sr:read-number text))
     (/ value (sr:drawing-to-display-factor (sr:units-for-drawing)))))
)

(setq sr:road-presets
  '(("TwoWay" ((("Lane" 3.5)) (("Lane" 3.5))))
    ("OneWay" (nil (("Lane" 3.5) ("Lane" 3.5))))
    ("Divided" ((("Median" 1.0) ("Lane" 3.5) ("Lane" 3.5) ("Shoulder" 1.5))
                (("Median" 1.0) ("Lane" 3.5) ("Lane" 3.5) ("Shoulder" 1.5))))
    ("Complete" ((("Lane" 3.5) ("Parking" 2.5) ("Cycle" 1.75) ("Curb" 0.15) ("Walkway" 2.0))
                 (("Lane" 3.5) ("Parking" 2.5) ("Cycle" 1.75) ("Curb" 0.15) ("Walkway" 2.0))))))

(defun sr:preset-metres (group / option)
  (cond
    ((equal group "Walkway")
     (initget "OneSide BothSides Independent")
     (setq option (getkword "\nWalkway [OneSide/BothSides/Independent] <Independent>: "))
     (cond
       ((equal option "OneSide") '(nil (("Curb" 0.15) ("Walkway" 2.0))))
       ((equal option "BothSides") '((("Curb" 0.15) ("Walkway" 2.0)) (("Curb" 0.15) ("Walkway" 2.0))))
       (T '((("Walkway" 1.0)) (("Walkway" 1.0))))))
    (T
     (initget "Bus BRT SingleRail DoubleRail")
     (setq option (getkword "\nTransit [Bus/BRT/SingleRail/DoubleRail] <Bus>: "))
     (cond
       ((equal option "DoubleRail")
        '((("TrackGap" 1.0) ("Rail" 1.435)) (("TrackGap" 1.0) ("Rail" 1.435))))
       ((equal option "SingleRail") '((("Rail" 0.7175)) (("Rail" 0.7175))))
       ((equal option "BRT") '((("BRT" 3.5)) (("BRT" 3.5))))
       (T '(nil (("Bus" 3.5))))))
  )
)

(defun sr:scale-profile (profile scale)
  (mapcar '(lambda (side)
             (mapcar '(lambda (band) (list (car band) (* scale (cadr band)))) side))
          profile)
)

(defun sr:scale-default-profile (profile)
  (sr:scale-profile profile (sr:unit-scale))
)

(defun sr:default-profile (/ lane)
  (setq lane (list (list "Lane" (sr:default-m 'lane-width))))
  (sr:scale-default-profile (list lane lane))
)

(defun sr:preset (group)
  (sr:scale-default-profile (sr:preset-metres group))
)

(defun sr:profile-valid-p (profile)
  (and (listp profile) (equal (vl-list-length profile) 2)
       (or (car profile) (cadr profile))
       (vl-every
         '(lambda (side)
            (and (listp side) (vl-list-length side) (<= (length side) 16)
                 (vl-every
                   '(lambda (band)
                      (and (listp band) (equal (vl-list-length band) 2)
                           (assoc (car band) sr:bands)
                           (numberp (cadr band)) (> (cadr band) 0.0)))
                   side)))
         profile))
)

(defun sr:profile-summary (profile / side text band)
  (foreach side profile
    (setq text (strcat (if text "\nRight (" "\nLeft (") (sr:display-unit) "):"))
    (foreach band side
      (setq text (strcat text " " (car band) " " (sr:display-text (cadr band)))))
    (princ (if side text (strcat text " (empty)")))
  )
)

(defun sr:edit-side (side label / action kind spec index width)
  (while (progn
           (initget "Add Insert Width Remove Clear Done")
           (setq action (getkword (strcat "\n" label " [Add/Insert/Width/Remove/Clear/Done] <Done>: ")))
           (and action (not (equal action "Done"))))
    (cond
      ((equal action "Clear") (setq side nil))
      ((member action '("Remove" "Width"))
       (if side
         (progn
           (initget 6)
           (setq index (getint "\nBand number, counted from the alignment: "))
           (if (and index (<= index (length side)))
             (progn
               (setq width (if (equal action "Width")
                             (list (list (car (nth (1- index) side))
                                         (sr:number "New band width" (cadr (nth (1- index) side)) nil)))))
               (setq side (append (reverse (sr:drop (- (length side) index -1) (reverse side)))
                                  width (sr:drop index side))))))))
      ((< (length side) 16)
       (setq index (1+ (length side)))
       (if (equal action "Insert")
         (progn
           (initget 6)
           (setq index (getint "\nInsert before band number: "))))
       (if (and index (<= index (1+ (length side))))
         (progn
           (initget "Lane Median Shoulder Parking Cycle Bus BRT Curb Walkway Rail TrackGap Platform")
           (setq kind (getkword
             "\nBand [Lane/Median/Shoulder/Parking/Cycle/Bus/BRT/Curb/Walkway/Rail/TrackGap/Platform]: "))
           (if kind
             (progn
               (setq spec (assoc kind sr:bands))
               (setq side (append
                 (reverse (sr:drop (- (length side) index -1) (reverse side)))
                 (list (list kind (sr:number "Band width" (* (sr:unit-scale) (cadr spec)) nil)))
                 (sr:drop (1- index) side))))))))
      (T (princ "\nA side can have up to 16 bands.")))
    (princ (strcat "\n" label " (from alignment outward, " (sr:display-unit) "): "
                   (vl-prin1-to-string
                     (mapcar '(lambda (band) (list (car band) (sr:display-length (cadr band)))) side))))
  )
  side
)

(defun sr:template-key ()
  (sr:profile-template-key (getstring "\nTemplate name (letters, digits, underscores): "))
)

(defun sr:configure (profile appearance / action key value saved record source choices preset)
  (sr:profile-summary profile)
  (setq choices (if appearance "Left Right Preset Appearance Save Load Done Cancel" "Left Right Save Load Done Cancel"))
  (while (progn
           (initget choices)
           (setq action (getkword (if appearance
                                    "\nCross section [Left/Right/Preset/Appearance/Save/Load/Done/Cancel] <Done>: "
                                    "\nCross section [Left/Right/Save/Load/Done/Cancel] <Done>: ")))
           (and action (not (member action '("Done" "Cancel")))))
    (cond
      ((equal action "Left") (setq profile (list (sr:edit-side (car profile) "Left") (cadr profile))))
      ((equal action "Right") (setq profile (list (car profile) (sr:edit-side (cadr profile) "Right"))))
      ((equal action "Preset")
       (initget "TwoWay OneWay Divided Complete")
       (if (setq preset (getkword "\nRoad preset [TwoWay/OneWay/Divided/Complete]: "))
         (setq profile (sr:scale-default-profile (cadr (assoc preset sr:road-presets))))))
      ((equal action "Appearance") (setq appearance (sr:prompt-appearance appearance)))
      ((equal action "Save")
       (if (and (sr:profile-valid-p profile) (setq key (sr:template-key)))
         (progn
           (initget "Yes No")
           (if (or (not (getenv key))
                   (equal "Yes" (getkword "\nReplace saved template? [Yes/No] <No>: ")))
             (sr:save-profile-template key profile appearance)))))
      ((equal action "Load")
       (if (and (setq key (sr:template-key)) (setq value (getenv key)))
         (progn
           (setq record (vl-catch-all-apply 'read (list value))
                 source (if (sr:profile-valid-p record)
                          (sr:unit-keyword "Legacy template: choose its original width unit" nil))
                 saved (sr:unpack-cross-section value source))
           (if saved
             (progn
               (setq profile (car saved))
               (if (and appearance (cadr saved)) (setq appearance (cadr saved))))
             (princ "\nThe template needs valid widths and an original unit.")))
         (princ "\nNo valid template with that name."))))
    (sr:profile-summary profile)
  )
  (if (and (not (equal action "Cancel")) (sr:profile-valid-p profile))
    (if appearance (list profile appearance) profile))
)

(defun sr:layer (name color / existing)
  (if (not sr:previewing)
    (cond
      ((setq existing (tblsearch "LAYER" name))
       (if (/= 0 (logand 4 (cdr (assoc 70 existing))))
         (progn (princ (strcat "\nUnlock layer " name " and try again.")) (exit))))
      ((not (entmake (list '(0 . "LAYER") '(100 . "AcDbSymbolTableRecord")
                             '(100 . "AcDbLayerTableRecord") (cons 2 name)
                             '(70 . 0) (cons 62 color) '(6 . "Continuous"))))
       (exit))))
  name
)

(defun sr:own (entity / data tag)
  (if (null entity) (exit))
  (setq sr:new (cons entity sr:new))
  (if sr:owner
    (progn
      (setq data (entget entity)
            tag (list "SR-CORRIDOR-EDGE" (cons 1005 sr:owner)))
      (if sr:span
        (setq tag (append tag (list (cons 1000 sr:edge-signature)
                                    (cons 1040 (float (car sr:span)))
                                    (cons 1040 (float (cadr sr:span)))))))
      (if (not (entmod (append data (list (list -3 tag))))) (exit))))
  entity
)

(defun sr:make-poly (vertices closed layer / data vertex point)
  (foreach vertex vertices
    (setq point (car vertex)
          data (cons (cons 10 (list (car point) (cadr point))) data))
    (if (/= 0.0 (cdr vertex))
      (setq data (cons (cons 42 (cdr vertex)) data))))
  (if (entmake (append
                 (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") (cons 8 layer)
                       '(100 . "AcDbPolyline") (cons 90 (length vertices))
                       (cons 70 (if closed 1 0)) (cons 38 (caddr (caar vertices))))
                 (reverse data)))
    (sr:own (entlast))
    (exit))
)

(defun sr:poly (pts closed layer)
  (cond
    ((< (length pts) 2) nil)
    (sr:previewing
     (while (cdr pts)
       (grdraw (trans (car pts) 0 1) (trans (cadr pts) 0 1) 3)
       (setq pts (cdr pts))))
    (T (sr:make-poly (mapcar '(lambda (point) (cons point 0.0)) pts) closed layer)))
)

(defun sr:circle (pt radius layer / data)
  (setq data (list '(0 . "CIRCLE") (cons 8 layer) (cons 10 pt) (cons 40 radius)))
  (if (entmake data) (sr:own (entlast)) (exit))
)

(defun sr:arc (pt radius start end layer)
  (if (entmake (list '(0 . "ARC") '(100 . "AcDbEntity") (cons 8 layer)
                    '(100 . "AcDbCircle") (cons 10 pt) (cons 40 radius)
                    '(100 . "AcDbArc") (cons 50 start) (cons 51 end)))
    (sr:own (entlast))
    (exit))
)

(defun sr:pick-axis (/ selected entity)
  (if (setq selected (entsel "\nSelect open LINE, ARC or lightweight polyline: "))
    (progn
      (setq entity (car selected))
      (if (and (equal (cdr (assoc 410 (entget entity))) "Model")
               (member (cdr (assoc 0 (entget entity))) '("LINE" "ARC" "LWPOLYLINE"))
               (not (vlax-curve-isClosed entity))
               (droad:planar-center-p entity))
        entity
        (progn (princ "\nChoose an open, horizontal curve in Model Space.") nil))))
)

(defun sr:length (axis)
  (vlax-curve-getDistAtParam axis (vlax-curve-getEndParam axis))
)

;; Unit symbol, UI name, units per meter, and optional command keyword.
(setq sr:units
  '(("m" "Meters" 1.0)
    ("mm" "Millimeters" 1000.0)
    ("cm" "Centimeters" 100.0)
    ("dm" "Decimeters" 10.0)
    ("dam" "Decameters" 0.1)
    ("hm" "Hectometers" 0.01)
    ("km" "Kilometers" 0.001)
    ("Gm" "Gigameters" 1.0e-9)
    ("in" "Inches" 39.37007874015748)
    ("ft" "Feet" 3.280839895013123)
    ("ft-us" "US Survey Feet" 3.280833333333333 "SurveyFeet")
    ("yd" "Yards" 1.093613298337708)
    ("mi" "Miles" 0.000621371192237334)
    ("mil" "Mils" 39370.07874015748)
    ("uin" "Microinches" 39370078.74015748)
    ("um" "Micrometers" 1.0e6)
    ("nm" "Nanometers" 1.0e9)
    ("angstrom" "Angstroms" 1.0e10)
    ("au" "Astronomical Units" 6.684587122268445e-12 "AstronomicalUnits")
    ("ly" "Light Years" 1.0570008340246154e-16 "LightYears")
    ("pc" "Parsecs" 3.240779289444365e-17)))

(defun sr:unit-factor (unit)
  (if (eq (type unit) 'STR) (caddr (assoc unit sr:units)))
)

(defun sr:valid-units-p (units)
  (and (listp units) (equal (vl-list-length units) 2)
       (sr:unit-factor (car units)) (sr:unit-factor (cadr units)))
)

(defun sr:read-drawing-units (/ dict record units)
  (if (and (setq dict (sr:settings-dictionary nil))
           (setq record (dictsearch dict "UNITS"))
           (setq units (mapcar 'cdr
                         (vl-remove-if-not '(lambda (pair) (= (car pair) 1)) record)))
           (equal (car units) "SR-UNITS-1")
           (sr:valid-units-p (cdr units)))
    (cdr units))
)

(defun sr:write-drawing-units (geometry display / dict old data existing replacement)
  (if (and (sr:valid-units-p (list geometry display))
           (setq dict (sr:settings-dictionary T)))
    (cond
      ((equal (list geometry display) (setq existing (sr:read-drawing-units))) T)
      (T
       (setq old (cdr (assoc -1 (dictsearch dict "UNITS")))
             data (list '(1 . "SR-UNITS-1") (cons 1 geometry) (cons 1 display)))
       (if (if old
             (entmod (append (vl-remove-if '(lambda (pair) (= (car pair) 1)) (entget old)) data))
             (and (setq replacement (entmakex (append '((0 . "XRECORD") (100 . "AcDbXrecord")) data)))
                  (dictadd dict "UNITS" replacement)))
         (progn
           (if (not (equal geometry (car existing))) (setq *droad-unit-scale* nil))
           T)))))
)

(defun sr:user-units (/ value)
  (setq value (vl-catch-all-apply 'read (list (getenv "SmartRoad_Units"))))
  (if (sr:valid-units-p value) value '("m" "m"))
)

(defun sr:units-for-drawing ()
  (cond
    ((sr:read-drawing-units))
    (T (sr:user-units)))
)

(defun sr:unit-scale ()
  (sr:unit-factor (car (sr:units-for-drawing)))
)

(defun sr:display-unit ()
  (cadr (sr:units-for-drawing))
)

(defun sr:drawing-to-display-factor (units)
  (/ (sr:unit-factor (cadr units)) (sr:unit-factor (car units)))
)

(defun sr:display-length (length)
  (* length (sr:drawing-to-display-factor (sr:units-for-drawing)))
)

(defun sr:display-to-m (value)
  (/ value (sr:unit-factor (sr:display-unit)))
)

(defun sr:unit-keyword (label default / entry keyword keywords choices codes)
  (setq keywords "" choices "")
  (foreach entry sr:units
    (setq keyword (if (cadddr entry) (cadddr entry) (cadr entry))
          keywords (strcat keywords (if codes " " "") keyword)
          choices (strcat choices (if codes "/" "") keyword)
          codes (cons (cons keyword (car entry)) codes)))
  (initget keywords)
  (setq entry (assoc default sr:units)
        keyword (getkword (strcat "\n" label " [" choices "]"
                                  (if entry (strcat " <" (cadr entry) ">") "") ": ")))
  (if keyword (cdr (assoc keyword codes)) default)
)

(defun sr:ensure-units (/ presets geometry)
  (cond
    ((sr:read-drawing-units) T)
    (T
     (setq presets (sr:user-units)
           geometry (if (entlast)
                      (sr:unit-keyword "Confirm the coordinate unit of this DWG for Smart Road" nil)
                      (car presets)))
     (cond
       ((not geometry) (princ "\nSet the drawing coordinate units in SRSETTINGS before continuing.") nil)
       ((sr:write-drawing-units geometry (cadr presets)) T)
       (T (princ "\nSmart Road could not save units in this drawing.") nil))))
)

(defun sr:bisect-stations (axis start finish p q tolerance depth / middle pt chord sag radius)
  (setq middle (* 0.5 (+ start finish))
        pt (vlax-curve-getPointAtDist axis middle)
        chord (mapcar '(lambda (x y) (* 0.5 (+ x y))) p q))
  (setq sag (distance pt chord))
  (if (and sr:envelope (> sag 0.0))
    (progn
      (setq radius (/ (+ (* sag sag) (expt (* 0.5 (distance p q)) 2)) (* 2.0 sag))
            sag (* sag (+ 1.0 (/ sr:envelope radius))))))
  (if (and (< depth 18) (> sag tolerance))
    (append (sr:bisect-stations axis start middle p pt tolerance (1+ depth))
            (sr:bisect-stations axis middle finish pt q tolerance (1+ depth)))
    (list finish))
)

(defun sr:stations (axis start finish / kind param dist breaks first last stations tolerance)
  (setq kind (cdr (assoc 0 (entget axis))) breaks (list start finish))
  (if (equal kind "LWPOLYLINE")
    (progn
      (setq param 1)
      (while (< param (vlax-curve-getEndParam axis))
        (setq dist (vlax-curve-getDistAtParam axis param))
        (if (< start dist finish) (setq breaks (cons dist breaks)))
        (setq param (1+ param)))))
  (setq breaks (vl-sort breaks '<) first (car breaks) stations (list first)
        tolerance (sr:default 'chord-tolerance))
  (foreach last (cdr breaks)
    (setq stations (append
      (if (equal kind "LINE") (list last)
        (reverse (sr:bisect-stations axis first last
          (vlax-curve-getPointAtDist axis first)
          (vlax-curve-getPointAtDist axis last) tolerance 0)))
      stations)
      first last))
  (reverse stations)
)

(defun sr:arc-offset (axis start finish offset layer / data center radius p q)
  (setq data (entget axis)
        center (cdr (assoc 10 data))
        radius (- (cdr (assoc 40 data)) offset))
  (if (<= radius (sr:tol 1e-8))
    (progn (princ "\nA road boundary exceeds the inside radius of the alignment.") (exit)))
  (setq p (vlax-curve-getPointAtDist axis start)
        q (vlax-curve-getPointAtDist axis finish))
  (sr:arc center radius (droad:ccw-diff 0.0 (droad:wcs-angle center p))
         (droad:ccw-diff 0.0 (droad:wcs-angle center q)) layer)
)

(defun sr:miter-direction (a b clamp / na nb miter divisor)
  (if (not a) (setq a b))
  (if (not b) (setq b a))
  (setq na (list (- (cadr a)) (car a) 0.0)
        nb (list (- (cadr b)) (car b) 0.0)
        miter (droad:unit-vec (mapcar '+ na nb))
        divisor (apply '+ (mapcar '* miter na)))
  (if (or clamp (>= divisor 0.2))
    (mapcar '(lambda (component) (/ component (max 0.2 divisor))) miter))
)

(defun sr:offset-direction (a b)
  (sr:miter-direction a b nil)
)

(defun sr:clamped-offset-direction (a b)
  (sr:miter-direction a b T)
)

(defun sr:sampled-offset-at (axis station offset / length pt step tolerance before after a b direction)
  (setq length (sr:length axis)
        pt (vlax-curve-getPointAtDist axis station)
        step (sr:default 'sample-step)
        tolerance (sr:tol 1e-10)
        before (vlax-curve-getPointAtDist axis (max 0.0 (- station step)))
        after (vlax-curve-getPointAtDist axis (min length (+ station step)))
        a (if (not (equal before pt tolerance)) (droad:unit-vec (mapcar '- pt before)))
        b (if (not (equal after pt tolerance)) (droad:unit-vec (mapcar '- after pt))))
  (cond
    ((equal offset 0.0 tolerance) pt)
    ((setq direction (sr:offset-direction a b)) (mapcar '+ pt (srj:scaled direction offset)))
    ;; Existing edges from earlier versions used a clamped miter; match them when checking.
    ((not sr:strict-bends)
     (mapcar '+ pt (srj:scaled (sr:clamped-offset-direction a b) offset)))
    (T (princ (strcat "\nCannot maintain the section width at the sharp bend near station "
                      (sr:length-summary station) ". Round the alignment before building."))
       (exit)))
)

(defun sr:offset-at (axis station offset / data point center radius)
  (setq data (entget axis))
  (if (and (equal (cdr (assoc 0 data)) "ARC")
           (setq center (cdr (assoc 10 data)))
           (setq radius (cdr (assoc 40 data))))
    (progn
      (if (<= (- radius offset) (sr:tol 1e-8))
        (progn (princ "\nA road boundary exceeds the inside radius of the alignment.") (exit)))
      (setq point (vlax-curve-getPointAtDist axis station))
      (mapcar '(lambda (p c) (+ p (* (/ offset radius) (- c p)))) point center))
    (sr:sampled-offset-at axis station offset))
)

(defun sr:profile-offsets (profile / side offset sign band spec result)
  (setq sign 1.0)
  (foreach side profile
    (setq offset 0.0)
    (foreach band side
      (setq spec (assoc (car band) sr:bands)
            offset (+ offset (* sign (cadr band)))
            result (cons (list offset (strcat "SR-" (strcase (car band))) (caddr spec)) result)))
    (setq sign (- sign)))
  (reverse result)
)

(defun sr:profile-envelope (profile)
  (apply 'max (mapcar '(lambda (side) (apply '+ (cons 0.0 (mapcar 'cadr side)))) profile))
)

(defun sr:section (axis start finish profile / exact stations edge layer sr:envelope)
  (setq sr:envelope (sr:profile-envelope profile))
  (if (> (- finish start) (sr:tol 1e-6))
    (progn
      (setq exact (and (not sr:previewing) (equal "ARC" (cdr (assoc 0 (entget axis))))))
      (if (not exact) (setq stations (sr:stations axis start finish)))
      (foreach edge (sr:profile-offsets profile)
        (setq layer (sr:layer (cadr edge) (caddr edge)))
        (if exact
          (sr:arc-offset axis start finish (car edge) layer)
          (sr:poly (mapcar '(lambda (station) (sr:offset-at axis station (car edge))) stations)
                   nil layer)))))
)

(defun sr:pair-bands (first second sign / a b pairs kind old-offset new-offset)
  (setq old-offset 0.0 new-offset 0.0)
  (while (or first second)
    (setq a (car first) b (car second))
    (cond
      ((and a b (equal (car a) (car b)))
       (setq kind (car a)
             old-offset (+ old-offset (* sign (cadr a)))
             new-offset (+ new-offset (* sign (cadr b)))
             first (cdr first) second (cdr second)))
      ((and b (or (not a) (assoc (car a) (cdr second))))
       (setq kind (car b)
             new-offset (+ new-offset (* sign (cadr b)))
             second (cdr second)))
      (T
       (setq kind (car a)
             old-offset (+ old-offset (* sign (cadr a)))
             first (cdr first))))
    (setq pairs (cons (list old-offset new-offset kind) pairs)))
  (reverse pairs)
)

(defun sr:transition (axis start finish first second / pairs edge stations ratio sr:envelope)
  (setq sr:envelope (max (sr:profile-envelope first) (sr:profile-envelope second)))
  (if (> (- finish start) (sr:tol 1e-6))
    (progn
      (setq pairs (append (sr:pair-bands (car first) (car second) 1.0)
                          (sr:pair-bands (cadr first) (cadr second) -1.0))
            stations (sr:stations axis start finish))
      (foreach edge pairs
        (sr:poly
          (mapcar '(lambda (station)
            (setq ratio (/ (- station start) (- finish start)))
            (sr:offset-at axis station (+ (* (- 1.0 ratio) (car edge)) (* ratio (cadr edge)))))
            stations)
          nil (sr:layer (strcat "SR-" (strcase (caddr edge)))
                        (caddr (assoc (caddr edge) sr:bands)))))))
)

;; A span is (start end profile optional-end-profile).
(defun sr:spans (axis model / base cursor finish override begin end profile taper spans tolerance)
  (setq tolerance (sr:tol 1e-6) base (car model) cursor 0.0 finish (sr:length axis))
  (foreach override (cadr model)
    (setq begin (min finish (car override)) end (min finish (cadr override))
          profile (caddr override) taper (min (cadddr override) (* 0.5 (- end begin))))
    (if (> end begin)
      (progn
        (setq spans (cons (list cursor begin base nil) spans)
              spans (cons (list begin (+ begin taper) base profile) spans)
              spans (cons (list (+ begin taper) (- end taper) profile nil) spans)
              spans (cons (list (- end taper) end profile base) spans)
              cursor end))))
  (vl-remove-if
    '(lambda (span) (<= (- (cadr span) (car span)) tolerance))
    (reverse (cons (list cursor finish base nil) spans)))
)

(defun sr:profile-at-fraction (from to ratio / side sign pair inner offset bands profile tolerance)
  (if (or (null to) (<= ratio 0.0)) from
    (if (>= ratio 1.0) to
      (progn
        (setq tolerance (sr:tol 1e-10))
        (foreach sign '(1.0 -1.0)
          (setq side (if (> sign 0.0) 0 1) inner 0.0 bands nil)
          (foreach pair (sr:pair-bands (nth side from) (nth side to) sign)
            (setq offset (+ (* (- 1.0 ratio) (car pair)) (* ratio (cadr pair))))
            (if (> (abs (- offset inner)) tolerance)
              (setq bands (cons (list (caddr pair) (abs (- offset inner))) bands)))
            (setq inner offset))
          (setq profile (cons (reverse bands) profile)))
        (reverse profile))))
)

(defun sr:profile-at-station (span station)
  (sr:profile-at-fraction (caddr span) (cadddr span)
    (/ (- station (car span)) (float (- (cadr span) (car span)))))
)

(defun sr:ranges-overlap-p (a b)
  (and (< (car a) (cadr b)) (< (car b) (cadr a)))
)

(defun sr:merge-ranges (ranges / range head merged)
  (foreach range (vl-sort ranges '(lambda (a b)
                   (if (= (car a) (car b)) (< (cadr a) (cadr b)) (< (car a) (car b)))))
    (setq head (car merged))
    (if (and head (<= (car range) (cadr head)))
      (setq merged (cons (list (car head) (max (cadr head) (cadr range))) (cdr merged)))
      (setq merged (cons range merged))))
  (reverse merged)
)

(defun sr:span-without-ranges (span ranges / start finish range end piece result tolerance)
  (setq start (car span) finish (cadr span) tolerance (sr:tol 1e-6))
  (foreach range (append (sr:merge-ranges ranges) (list (list finish finish)))
    (setq end (min finish (car range)))
    (if (> (- end start) tolerance)
      (progn
        (setq piece (list start end (sr:profile-at-station span start)
                         (if (cadddr span) (sr:profile-at-station span end))))
        (if (> start (+ (car span) tolerance))
          (setq piece (append piece (list (car span)))))
        (setq result (cons piece result))))
    (setq start (max start (cadr range))))
  (reverse result)
)

(defun sr:axis-signature (axis)
  (sr:geometry-signature (entget axis))
)

(defun sr:geometry-signature (data / item text index code first second)
  (setq first 0 second 0)
  (foreach item data
    (if (member (car item) '(0 10 11 38 40 42 50 51 70 210))
      (progn
        (setq text (vl-prin1-to-string item) index 1)
        (repeat (strlen text)
          (setq code (ascii (substr text index 1))
                first (rem (+ (* first 127) code) 16000357)
                second (rem (+ (* second 113) code) 16003981)
                index (1+ index))))))
  (strcat (itoa first) ":" (itoa second))
)

(defun sr:span-safe-p (axis span / from to start finish sr:envelope stations spine inner outer sign good pair side)
  (setq start (car span) finish (cadr span) from (caddr span)
        to (if (cadddr span) (cadddr span) from)
        sr:envelope (max (sr:profile-envelope from) (sr:profile-envelope to))
        stations (sr:stations axis start finish)
        spine (sr:offset-vertices axis stations start finish 0.0 0.0)
        good T)
  (foreach side '(0 1)
    (setq sign (if (= side 0) 1.0 -1.0) inner spine)
    (foreach pair (sr:pair-bands (nth side from) (nth side to) sign)
      (if good
        (setq outer (sr:offset-vertices axis stations start finish (car pair) (cadr pair))
              good (sr:strip-area inner outer sign) inner outer))))
  good
)

(defun sr:render-spans (axis spans / sr:span sr:edge-signature sr:strict-bends)
  (setq sr:strict-bends T)
  (if sr:owner (setq sr:edge-signature (sr:axis-signature axis)))
  (foreach sr:span spans
    (if (not (sr:span-safe-p axis sr:span))
      (progn (princ "\nRoad boundaries overlap or fold. Move the section break or reduce the inside width.") (exit)))
    (if (cadddr sr:span)
      (sr:transition axis (car sr:span) (cadr sr:span) (caddr sr:span) (cadddr sr:span))
      (sr:section axis (car sr:span) (cadr sr:span) (caddr sr:span))))
)

(defun sr:render (axis model)
  (sr:render-spans axis (sr:spans axis model))
)

(defun sr:span-delta (before after)
  (list (vl-remove-if '(lambda (span) (member span after)) before)
        (vl-remove-if '(lambda (span) (member span before)) after))
)

(defun sr:span-edge-count (span / first second)
  (setq first (caddr span) second (cadddr span))
  (if second
    (+ (length (sr:pair-bands (car first) (car second) 1.0))
       (length (sr:pair-bands (cadr first) (cadr second) -1.0)))
    (+ (length (car first)) (length (cadr first))))
)

(defun sr:edge-data (entity)
  (cdadr (assoc -3 (entget entity '("SR-CORRIDOR-EDGE"))))
)

(defun sr:span-inventory (axis spans edges / signature entity data extent span groups entry valid tolerance)
  (setq signature (sr:axis-signature axis) valid T tolerance (sr:tol 1e-8))
  (foreach entity edges
    (setq data (sr:edge-data entity)
          extent (mapcar 'cdr (vl-remove-if-not '(lambda (item) (= (car item) 1040)) data))
          span nil)
    (if (and (equal signature (cdr (assoc 1000 data))) (= (length extent) 2))
      (setq span (vl-some '(lambda (piece)
                             (if (equal extent (list (car piece) (cadr piece)) tolerance) piece))
                           spans)))
    (if span
      (if (setq entry (assoc span groups))
        (setq groups (subst (cons span (cons entity (cdr entry))) entry groups))
        (setq groups (cons (list span entity) groups)))
      (setq valid nil)))
  (if (and valid
           (vl-every '(lambda (piece)
                        (= (sr:span-edge-count piece) (length (cdr (assoc piece groups)))))
                     spans))
    groups)
)

(defun sr:model (axis / entry)
  (if (setq entry (assoc -3 (entget axis '("SR-CORRIDOR"))))
    (vl-catch-all-apply 'read
      (list (apply 'strcat (mapcar 'cdr (cdadr entry)))) ))
)

(defun sr:model-valid-p (model / cursor)
  (setq cursor 0.0)
  (and (listp model) (= 2 (length model)) (sr:profile-valid-p (car model))
       (listp (cadr model))
       (vl-every
         '(lambda (section)
            (and (listp section) (= 4 (length section))
                 (numberp (car section)) (numberp (cadr section))
                 (<= cursor (car section)) (< (car section) (cadr section))
                 (sr:profile-valid-p (caddr section))
                 (numberp (cadddr section)) (>= (cadddr section) 0.0)
                 (setq cursor (cadr section))))
         (cadr model)))
)

(defun sr:save-model (axis model / text values)
  (setq text (vl-prin1-to-string model))
  (while (> (strlen text) 0)
    (setq values (cons (cons 1000 (substr text 1 240)) values)
          text (substr text 241)))
  (entmod (append (entget axis) (list (list -3 (cons "SR-CORRIDOR" (reverse values))))))
)

(defun sr:old-edges (owner / ss i entity data result)
  (if (setq ss (ssget "_X" '((410 . "Model") (-3 ("SR-CORRIDOR-EDGE")))))
    (progn
      (setq i 0)
      (repeat (sslength ss)
        (setq entity (ssname ss i) i (1+ i) data (sr:edge-data entity))
        (if (equal owner (cdr (assoc 1005 data))) (setq result (cons entity result))))))
  result
)

(defun sr:writable-p (entity / layer)
  (setq layer (tblsearch "LAYER" (cdr (assoc 8 (entget entity)))))
  (= 0 (logand 4 (cdr (assoc 70 layer))))
)

(defun sr:accept-junction-rebuild (edges / choice)
  (if (vl-some '(lambda (edge) (assoc -3 (entget edge '("SR-JUNCTION-EDIT")))) edges)
    (progn
      (initget "Yes No")
      (setq choice (getkword "\nRebuilding will replace manual junction trims on affected spans. Continue [Yes/No] <No>: "))
      (equal choice "Yes"))
    T)
)

(defun sr:apply-spans (axis model spans old / *error* sr:new sr:owner sr:previewing doc undo erased entity prior written appearance scheme paintable
                         transit all-spans stranded)
  (defun *error* (msg)
    (foreach entity sr:new (if (entget entity) (entdel entity)))
    (foreach entity erased (if (not (entget entity)) (entdel entity)))
    (if written (entmod prior))
    (if undo (vla-EndUndoMark doc))
    (if (and msg (not (wcmatch (strcase msg) "*CANCEL*,*QUIT*,*BREAK*")))
      (princ (strcat "\nSmart Road: " msg)))
    (princ)
  )
  (setq sr:owner (cdr (assoc 5 (entget axis)))
        appearance (sr:style-owned sr:owner)
        transit (sr:transit-owned sr:owner))
  (cond
    ((> (strlen (vl-prin1-to-string model)) 10000)
     (princ "\nThis alignment has too much profile data. Use a separate alignment.") nil)
    ((and transit
          (setq all-spans (sr:spans axis model)
                stranded (vl-some '(lambda (item / values)
                                     (setq values (sr:extent (sr:transit-data item)))
                                     (if (not (sr:transit-frame axis all-spans values))
                                       (if (numberp (car values)) (car values) -1.0)))
                                  transit)))
     (princ (strcat "\nA linked transit feature at station " (if (>= stranded 0.0) (sr:length-summary stranded) "unknown")
                    " is outside the rebuilt corridor. Reposition or erase it before rebuilding.")) nil)
    ((not (vl-every 'sr:writable-p (cons axis (append old appearance transit))))
     (princ "\nUnlock the alignment and affected corridor layers before building.") nil)
    ((/= 0 (logand 2 (getvar "UNDOCTL")))
     (princ "\nSet UNDO Control to All to group this corridor update.") nil)
    ((srj:tee-record axis)
     (princ "\nUse Junction Layout > Clear before changing the corridor section.") nil)
    ((not (srj:ramp-editable-p axis model)) nil)
    ((not (sr:accept-junction-rebuild old)) nil)
    (T
     (setq doc (vla-get-ActiveDocument (vlax-get-acad-object))
           sr:owner (cdr (assoc 5 (entget axis)))
           prior (entget axis '("SR-CORRIDOR")))
     (if (not (assoc -3 prior))
       (setq prior (append prior (list (list -3 (list "SR-CORRIDOR"))))))
     (setq undo (sr:begin-undo doc))
     (regapp "SR-CORRIDOR") (regapp "SR-CORRIDOR-EDGE")
     (sr:render-spans axis spans)
     (if transit
       (progn
         (foreach entity transit
           (sr:write-transit axis all-spans (sr:transit-data entity) (cdr (assoc 8 (entget entity)))))))
     (foreach entity (append old transit)
       (if (entdel entity) (setq erased (cons entity erased)) (exit)))
     (if appearance
       (progn
         (setq scheme (sr:style-scheme (car appearance)))
         (if (and scheme (setq paintable (sr:paintable-spans axis model sr:owner)))
           (sr:style-render axis paintable sr:owner scheme (sr:style-dimensions (car appearance)))
           (princ "\nAppearance cleared because some boundaries could not be verified."))
         (foreach entity appearance
           (if (entdel entity) (setq erased (cons entity erased)) (exit)))))
     (if (not (sr:save-model axis model)) (exit))
     (setq written T)
     (if undo (vla-EndUndoMark doc))
     (setq undo nil written nil sr:new nil erased nil)
     T))
)

(defun sr:build (axis model)
  (if (sr:apply-spans axis model (sr:spans axis model)
                      (sr:old-edges (cdr (assoc 5 (entget axis)))))
    (progn
      (princ "\nCorridor built. Select the original alignment with SREDIT to modify it.")
      T))
)


(defun sr:ready-p ()
  (and (sr:modelspace-p) (sr:ensure-units))
)

;; Open an undo group unless one is already open. Returns T only when this
;; call opened it, so the caller knows to close it.

(defun sr:begin-undo (doc)
  (if (= 0 (logand 8 (getvar "UNDOCTL")))
    (progn (vla-StartUndoMark doc) T))
)

(defun sr:modelspace-p ()
  (cond
    ((= 1 (getvar "CVPORT")) (princ "\nSwitch to Model Space first.") nil)
    ((= 0 (logand 1 (getvar "UNDOCTL"))) (princ "\nEnable UNDO (All) first.") nil)
    (T T))
)

(defun sr:axis (/ *error* action before entity plinetype)
  (defun *error* (msg)
    (if plinetype (setvar "PLINETYPE" plinetype))
    (if (and msg (not (wcmatch (strcase msg) "*CANCEL*,*QUIT*,*BREAK*"))) (princ msg))
    (princ))
  (initget "Draw Select")
  (setq action (getkword "\nAlignment [Draw/Select] <Select>: "))
  (if (equal action "Draw")
    (progn
      (setq before (entlast) plinetype (getvar "PLINETYPE"))
      (setvar "PLINETYPE" 2)
      (command "_.PLINE")
      (while (= 1 (logand 1 (getvar "CMDACTIVE"))) (command pause))
      (setvar "PLINETYPE" plinetype)
      (setq plinetype nil entity (entlast))
      (if (and entity (not (eq before entity))
               (= "LWPOLYLINE" (cdr (assoc 0 (entget entity))))
               (not (vlax-curve-isClosed entity))
               (droad:planar-center-p entity))
        entity
        (progn (princ "\nUse an open lightweight polyline in the WCS XY plane.") nil)))
    (sr:pick-axis))
)

(defun sr:create (group / section profile appearance axis)
  (if (and (setq section (if (equal group "Road")
                           (sr:configure-current-section)
                           (sr:configure-section (sr:preset group) (cadr (sr:current-cross-section)))))
           (setq axis (sr:axis)))
    (progn
      (setq profile (car section) appearance (cadr section))
      (cond
        ((sr:model axis) (princ "\nThis alignment already has a corridor. Use SREDIT."))
        ((not (sr:quick-eligible-p axis)) (princ "\nChoose an editable source alignment."))
        ((and (sr:preview axis (list profile nil) appearance)
              (sr:build-roads (list axis) nil profile (sr:selected-style appearance)
                              (sr:selected-marking-dimensions appearance)))
         (sr:remember-cross-section section)
         (princ "\nCorridor built. Select the original alignment with SREDIT to modify it.")))))
)

(defun sr:range (axis / first last length)
  (setq length (sr:length axis))
  (princ (strcat "\nAlignment length: " (sr:length-summary length)))
  (setq first (sr:number "Start distance from alignment start" nil T))
  (if first
    (progn
      (setq last (sr:number "End distance from alignment start" nil nil))
      (if (and last (< first last) (<= last length))
        (list first last)
        (progn (princ "\nEnter an increasing range within the alignment.") nil))))
)

(defun sr:preview (axis model appearance / *error* sr:previewing answer scheme)
  (defun *error* (msg) (redraw) (princ))
  (initget "Preview Build Cancel")
  (setq answer (getkword "\n[Preview/Build/Cancel] <Build>: "))
  (if (equal answer "Preview")
    (progn
      (setq sr:previewing T)
      (sr:render axis model)
      (if (setq scheme (sr:selected-style appearance))
        (sr:road-style-preview axis (sr:spans axis model) scheme (sr:selected-marking-dimensions appearance)))
      (initget "Build Cancel")
      (setq answer (getkword "\nPreview [Build/Cancel] <Cancel>: "))
      (redraw)
      (equal answer "Build"))
    (not (equal answer "Cancel")))
)

(defun sr:region-index (regions / index region)
  (setq index 0)
  (foreach region regions
    (setq index (1+ index))
    (princ (strcat "\n" (itoa index) ". "
                   (sr:length-summary (car region)) " to " (sr:length-summary (cadr region)))))
  (if regions
    (progn
      (initget 6)
      (setq index (getint "\nSection number: "))
      (if (and index (<= index (length regions))) (1- index)))
    (progn
      (princ "\nThere are no custom sections on this alignment.")
      nil))
)

(defun sr:set-region (axis regions profile / range taper)
  (cond
    ((null (setq range (sr:range axis))) nil)
    ((vl-some '(lambda (section)
                 (and (< (car section) (cadr range)) (< (car range) (cadr section))))
              regions)
     (princ "\nThe range overlaps an existing section.")
     nil)
    ((setq profile (sr:configure-profile profile))
     (setq taper (sr:number "Width transition length at each end" (sr:default 'section-taper) T))
     (vl-sort (cons (append range (list profile taper)) regions)
              '(lambda (a b) (< (car a) (car b)))))
  )
)

(defun sr:confirm-station-limits (axis model / length section warning)
  (setq length (sr:length axis))
  (foreach section (cadr model)
    (if (> (cadr section) (+ length (sr:tol 1e-6)))
      (progn
        (setq warning T)
        (princ (strcat "\nSection " (sr:length-summary (car section)) " to " (sr:length-summary (cadr section))
          (if (>= (car section) length) " will be omitted." (strcat " will end at " (sr:length-summary length) ".")))))))
  (if warning
    (progn
      (initget "Yes No")
      (equal "Yes" (getkword "\nContinue with the shortened alignment [Yes/No] <No>: ")))
    T)
)

(defun sr:edit (/ axis model mode profile regions index selected remaining)
  (if (and (sr:ready-p) (setq axis (sr:pick-corridor)))
    (progn
      (setq model (sr:model axis))
      (if (sr:model-valid-p model)
        (progn
          (initget "Base Section Modify Remove Rebuild")
          (setq mode (getkword "\nEdit [Base/Section/Modify/Remove/Rebuild] <Rebuild>: ")
                regions (cadr model))
          (cond
            ((equal mode "Base")
             (setq profile (sr:configure-profile (car model))
                   model (if profile (list profile regions))))
            ((equal mode "Section")
             (setq regions (sr:set-region axis regions (car model))
                   model (if regions (list (car model) regions))))
            ((member mode '("Modify" "Remove"))
             (if (setq index (sr:region-index regions))
               (progn
                 (setq selected (nth index regions)
                       remaining (append
                                   (reverse (sr:drop (- (length regions) index) (reverse regions)))
                                   (sr:drop (1+ index) regions)))
                 (if (equal mode "Remove")
                   (setq model (list (car model) remaining))
                   (progn
                     (setq regions (sr:set-region axis remaining (caddr selected))
                           model (if regions (list (car model) regions))))))
               (setq model nil))))
          (if (and model (sr:confirm-station-limits axis model) (sr:preview axis model nil)) (sr:build axis model)))
        (princ "\nThis alignment has no editable Smart Road corridor."))))
  (princ)
)

;; Plan features use a user-picked local XY frame. Prompts use the plugin
;; display unit and geometry uses drawing coordinates.
(defun sr:local (origin direction x y)
  (list (+ (car origin) (* x (car direction)) (* y (- (cadr direction))))
        (+ (cadr origin) (* x (cadr direction)) (* y (car direction)))
        (caddr origin))
)

(defun sr:plan-geometry (command args / center radius start sweep points index angle)
  (if sr:collect-plan
    (progn
      (setq sr:plan-items (cons (cons command args) sr:plan-items))
      (if (eq command 'sr:poly)
        (srj:draw-preview (car args))
        (progn
          (setq center (car args) radius (cadr args)
                start (if (eq command 'sr:arc) (caddr args) 0.0)
                sweep (if (eq command 'sr:arc)
                        (droad:ccw-diff start (cadddr args)) (* 2.0 pi))
                index 0)
          (repeat 33
            (setq angle (+ start (* sweep (/ index 32.0)))
                  points (cons (mapcar '+ center (list (* radius (cos angle)) (* radius (sin angle)) 0.0)) points)
                  index (1+ index)))
          (srj:draw-preview points))))
    (apply command args))
)

(defun sr:shape (origin direction plan closed layer)
  (sr:plan-geometry 'sr:poly
    (list (mapcar '(lambda (pt) (sr:local origin direction (car pt) (cadr pt))) plan)
          closed layer))
)

(defun sr:box (origin direction x1 y1 x2 y2 layer)
  (sr:shape origin direction (list (list x1 y1) (list x2 y1) (list x2 y2) (list x1 y2)) T layer)
)

;; Plan features: sr:plan asks for the insertion frame and dimensions, then a
;; sr:draw-* function builds the geometry from those values alone.

(defun sr:draw-crosswalk (origin direction width length count / step layer fill x)
  (setq step (/ width count)
        layer (sr:layer "SR-CROSSWALK" 7)
        fill (sr:style-layer "SR-MARK-CROSSWALK" '(248 247 240))
        x 0.0)
  (repeat count
    (sr:box origin direction x (- (/ length 2.0)) (+ x (* step 0.55)) (/ length 2.0) layer)
    (sr:style-solid
      (list (sr:local origin direction x (- (/ length 2.0)))
            (sr:local origin direction (+ x (* step 0.55)) (- (/ length 2.0)))
            (sr:local origin direction (+ x (* step 0.55)) (/ length 2.0))
            (sr:local origin direction x (/ length 2.0)))
      fill)
    (setq x (+ x step)))
)

(defun sr:draw-pad (kind origin direction length width / half layer corner)
  (setq half (/ width 2.0)
        layer (sr:layer (strcat "SR-" (strcase kind))
                  (if (member kind '("Stop" "Platform")) 5 3)))
  (cond
    ((equal kind "Island")
     (setq corner (min half (* length 0.25)))
     (sr:shape origin direction
       (list '(0.0 0.0) (list corner (- half)) (list (- length corner) (- half))
             (list length 0.0) (list (- length corner) half) (list corner half))
       T layer))
    (T
     (sr:box origin direction 0.0 (- half) length half layer)
     (if (equal kind "Ramp")
       (progn
         (sr:shape origin direction (list (list 0.0 (- half)) (list length half)) nil layer)
         (sr:shape origin direction (list (list 0.0 half) (list length (- half))) nil layer)))
     (if (equal kind "Stop")
       (sr:circle (sr:local origin direction 0.0 (+ half (sr:default 'marker-offset))) (sr:default 'marker-radius) layer))))
)

;; WIDTH is negative to widen to the right.
(defun sr:draw-turn-lane (origin direction width length approach / layer)
  (setq layer (sr:layer "SR-TURN-LANE" 2))
  (sr:shape origin direction
    (list '(0.0 0.0) (list approach width) (list (+ approach length) width)) nil layer)
  (sr:shape origin direction (list '(0.0 0.0) (list (+ approach length) 0.0)) nil layer)
)

(defun sr:draw-junction (kind origin direction width approach corner / half stem layer u v fillet)
  (setq half (/ width 2.0)
        stem (+ half approach)
        layer (sr:layer "SR-JUNCTION" 2))
  (foreach quadrant '((1 1) (-1 1) (-1 -1) (1 -1))
    (if (or (equal kind "Cross") (= 1 (cadr quadrant)))
      (if (> corner 0.0)
        (progn
          (setq u (sr:local '(0.0 0.0 0.0) direction (car quadrant) 0.0)
                v (sr:local '(0.0 0.0 0.0) direction 0.0 (cadr quadrant))
                fillet (srj:fillet
                  (sr:local origin direction (* half (car quadrant)) (* half (cadr quadrant)))
                  u v corner))
          (sr:plan-geometry 'sr:poly
            (list (list (sr:local origin direction (* stem (car quadrant)) (* half (cadr quadrant)))
                        (car fillet)) nil layer))
          (sr:plan-geometry 'sr:poly
            (list (list (cadr fillet)
                        (sr:local origin direction (* half (car quadrant)) (* stem (cadr quadrant))))
                  nil layer))
          (sr:plan-geometry 'sr:arc
            (list (caddr fillet) corner (cadddr fillet) (nth 4 fillet) layer)))
        (sr:shape origin direction
          (mapcar '(lambda (pt) (mapcar '* pt quadrant))
            (list (list stem half) (list half half) (list half stem)))
          nil layer))))
  (if (equal kind "Tee")
    (sr:shape origin direction (list (list (- stem) (- half)) (list stem (- half))) nil layer))
)

(defun sr:roundabout-fits-p (radius width opening)
  (and (< width radius) (< opening (* radius (sqrt 2.0))))
)

(defun sr:draw-roundabout (origin direction radius width opening approach
                           / layer angle half intersection theta index stem)
  (setq layer (sr:layer "SR-ROUNDABOUT" 2)
        angle (atan (cadr direction) (car direction))
        half (* 0.5 opening)
        intersection (sqrt (- (* radius radius) (* half half)))
        theta (atan half intersection)
        index 0)
  (sr:plan-geometry 'sr:circle (list origin (- radius width) layer))
  (repeat 4
    (setq stem (+ angle (* index (/ pi 2.0))))
    (sr:plan-geometry 'sr:arc (list origin radius (rem (+ stem theta (* 2.0 pi)) (* 2.0 pi))
            (rem (+ stem (/ pi 2.0) (- theta) (* 2.0 pi)) (* 2.0 pi)) layer))
    (foreach y (list half (- half))
      (sr:shape origin (list (cos stem) (sin stem) 0.0)
        (list (list intersection y) (list (+ radius approach) y)) nil layer))
    (setq index (1+ index)))
)

(defun sr:plan (kind / origin point direction length width count approach radius opening corner)
  (if (and (setq origin (getpoint "\nFeature insertion point: "))
           (setq point (getpoint origin "\nPick feature direction: ")))
    (progn
      (setq origin (trans origin 1 0) point (trans point 1 0)
            direction (list (- (car point) (car origin)) (- (cadr point) (cadr origin)) 0.0))
      (if (> (distance '(0.0 0.0 0.0) direction) (sr:tol 1e-8))
        (progn
          (setq direction (droad:unit-vec direction))
          (cond
          ((equal kind "Crosswalk")
           (sr:require-style-layer "SR-MARK-CROSSWALK")
           (if (= 0 (getvar "FILLMODE"))
             (progn (princ "\nSet FILLMODE to 1 and REGEN before painting.") (exit)))
           (setq width (sr:number "Crossing span across the road" (sr:default 'crossing-span) nil)
                 length (sr:number "Crossing depth along the road" (sr:default 'crossing-depth) nil)
                 count (fix (+ (/ width (sr:default 'crossing-pitch)) 1e-10)))
           (if (or (< count 1) (> count 200))
             (progn
               (princ (strcat "\nCheck crossing dimensions and drawing units. Span "
                              (sr:length-summary width) ", depth " (sr:length-summary length) "."))
               (initget "Yes No")
               (if (not (equal "Yes" (getkword "\nKeep these dimensions [Yes/No] <No>: "))) (exit))))
           (sr:draw-crosswalk origin direction width length (max 1 (min 200 count))))
          ((member kind '("Island" "Ramp" "Stop" "Platform"))
           (setq length (sr:number "Feature length"
                           (sr:default (cond ((equal kind "Platform") 'platform-length)
                                             ((equal kind "Stop") 'stop-length)
                                             (T 'island-length))) nil)
                 width (sr:number "Feature width"
                         (sr:default (cond ((equal kind "Platform") 'platform-width)
                                           ((equal kind "Stop") 'stop-width)
                                           (T 'island-width))) nil))
           (sr:draw-pad kind origin direction length width))
          ((equal kind "TurnLane")
           (setq width (sr:number "Turn lane width" (sr:default 'turn-width) nil)
                 length (sr:number "Full width length" (sr:default 'turn-length) nil)
                 approach (sr:number "Entry taper length" (sr:default 'turn-taper) nil))
           (initget "Left Right")
           (if (not (equal "Left" (getkword "\nWiden to [Left/Right] <Right>: "))) (setq width (- width)))
           (sr:draw-turn-lane origin direction width length approach)
           (setq sr:junction-finish (srj:turn-lane-finish origin direction width length approach
                                      (sr:default 'marking-width))))
          ((member kind '("Tee" "Cross"))
           (setq width (sr:number "Approach width" (sr:default 'approach-width) nil)
                 approach (sr:number "Approach length beyond intersection" (sr:default 'approach-length) nil)
                 corner (sr:number "Corner radius" (sr:default 'junction-radius) T))
           (if (>= corner approach)
             (progn (princ "\nCorner radius must be less than the approach length.") (exit)))
           (sr:draw-junction kind origin direction width approach corner)
           (setq sr:junction-finish (srj:template-finish kind origin direction width approach corner
                                      (sr:default 'marking-width))))
          ((equal kind "Roundabout")
           (setq radius (sr:number "Outer radius" (sr:default 'roundabout-radius) nil)
                 width (sr:number "Circulating width" (* radius 0.45) nil)
                 opening (sr:number "Approach width" (min (sr:default 'approach-width) radius) nil)
                 approach (sr:number "Approach length beyond circle" (sr:default 'roundabout-approach) nil))
           (if (sr:roundabout-fits-p radius width opening)
             (progn
               (sr:draw-roundabout origin direction radius width opening approach)
               (setq sr:junction-finish (srj:roundabout-finish origin direction radius width opening approach
                                          (sr:default 'marking-width))))
             (princ "\nUse a circulating width smaller than the radius and narrower approaches.")))))
        (princ "\nPick two distinct plan points."))))
  (princ)
)

(defun sr:feature (kind / *error* sr:new sr:owner sr:previewing sr:collect-plan sr:plan-items sr:junction-finish
                        doc undo item layer action)
  (defun *error* (msg)
    (redraw)
    (foreach item sr:new (if (entget item) (entdel item)))
    (if undo (vla-EndUndoMark doc))
    (if (and msg (not (wcmatch (strcase msg) "*CANCEL*,*QUIT*,*BREAK*")))
      (princ (strcat "\nSmart Road: " msg)))
    (princ)
  )
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)))
  (if (member kind '("FromRoads" "Tee" "Cross" "Roundabout" "TurnLane"))
    (progn
      (setq sr:collect-plan T sr:previewing T)
      (if (equal kind "FromRoads") (srj:layout-from-roads) (sr:plan kind))
      (setq sr:collect-plan nil sr:previewing nil)
      (if sr:plan-items
        (progn
          (initget (if sr:junction-finish "Apply Finish Cancel" "Apply Cancel"))
          (setq action (getkword (if sr:junction-finish
                         "\nJunction preview [Apply/Finish/Cancel] <Cancel>: "
                         "\nJunction preview [Apply/Cancel] <Cancel>: ")))
          (cond
            ((equal action "Apply")
             (setq undo (sr:begin-undo doc)
                   layer (cond ((equal kind "Roundabout") "SR-ROUNDABOUT")
                               ((equal kind "TurnLane") "SR-TURN-LANE")
                               (T "SR-JUNCTION")))
             (sr:layer layer 2)
             (foreach item (reverse sr:plan-items) (apply (car item) (cdr item))))
            ((equal action "Finish")
             (redraw)
             (srj:finish-preview sr:junction-finish)
             (initget "Build Cancel")
             (if (equal "Build" (getkword "\nPavement and edge markings [Build/Cancel] <Cancel>: "))
               (progn
                 (setq undo (sr:begin-undo doc))
                 (srj:finish-write sr:junction-finish (sr:default 'marking-width))))))))
      (redraw))
    (progn
      (setq undo (sr:begin-undo doc))
      (sr:plan kind)))
  (if undo (vla-EndUndoMark doc))
  (setq undo nil sr:new nil)
  (princ)
)

(defun c:SRROAD ()
  (if (sr:ready-p) (sr:create "Road"))
  (princ)
)

(defun c:SRWALK (/ option)
  (if (sr:ready-p)
    (progn
      (initget "Walkway Crosswalk Island Ramp")
      (setq option (getkword "\nPedestrian [Walkway/Crosswalk/Island/Ramp] <Walkway>: "))
      (if (member option '("Crosswalk" "Island" "Ramp"))
        (sr:feature option)
        (sr:create "Walkway"))))
  (princ)
)

(defun sr:span-at-station (spans station)
  (vl-some '(lambda (span)
              (if (<= (car span) station (cadr span)) span)) (reverse spans))
)

(defun sr:alignment-direction (axis station / step before after)
  (setq step (sr:default 'sample-step)
        before (vlax-curve-getPointAtDist axis (max 0.0 (- station step)))
        after (vlax-curve-getPointAtDist axis (min (sr:length axis) (+ station step))))
  (droad:unit-vec (mapcar '- after before))
)

(defun sr:transit-data (entity)
  (cdadr (assoc -3 (entget entity '("SR-TRANSIT-ANCHOR"))))
)

(defun sr:transit-owned (owner / selection index entity result)
  (if (setq selection (ssget "_X" '((410 . "Model") (-3 ("SR-TRANSIT-ANCHOR")))))
    (progn
      (setq index 0.0)
      (repeat (sslength selection)
        (setq entity (ssname selection index) index (1+ index))
        (if (equal owner (cdr (assoc 1005 (sr:transit-data entity))))
          (setq result (cons entity result))))))
  result
)

(defun sr:transit-frame (axis spans values / station sign clearance width span profile offset center)
  (setq station (car values) sign (cadr values)
        clearance (caddr values) width (nth 4 values))
  (if (and (numberp station) (setq span (sr:span-at-station spans station)))
    (progn
      (setq profile (sr:profile-at-station span station)
            offset (* sign (+ (sr:side-width profile (if (> sign 0.0) 0 1)) clearance (* 0.5 width)))
            center (sr:offset-at axis station offset))
      (list center (sr:alignment-direction axis station))))
)

(defun sr:write-transit (axis spans data layer / sr:owner kind values frame center direction entity half)
  (setq kind (cdr (assoc 1000 data)) values (sr:extent data))
  (if (not (setq frame (sr:transit-frame axis spans values)))
    (progn (princ "\nLinked transit station is outside the current alignment.") (exit)))
  (setq center (car frame) direction (cadr frame)
        half (* 0.5 (nth 4 values))
        entity (if (equal kind "Pole")
                 (sr:circle (sr:local center direction (- (* 0.5 (cadddr values)))
                              (* (cadr values) (+ half (sr:default 'marker-offset))))
                            (sr:default 'marker-radius) layer)
                 (sr:box center direction (- (* 0.5 (cadddr values))) (- half)
                         (* 0.5 (cadddr values)) half layer)))
  (if (not (and entity (entmod (append (entget entity) (list (list -3 (cons "SR-TRANSIT-ANCHOR" data)))))))
    (progn (princ "\nCould not save the transit attachment.") (exit)))
  entity
)

(defun sr:linked-transit (kind / *error* sr:new axis model pick station side sign gap length width values
                                data spans frame doc undo layer entity)
  (defun *error* (msg)
    (redraw)
    (foreach entity sr:new (if (entget entity) (entdel entity)))
    (if undo (vla-EndUndoMark doc))
    (if (and msg (not (wcmatch (strcase msg) "*CANCEL*,*QUIT*,*BREAK*")))
      (princ (strcat "\nSmart Road: " msg)))
    (princ))
  (if (/= 0 (logand 2 (getvar "UNDOCTL")))
    (princ "\nEnable UNDO (All) first.")
    (if (and (setq axis (sr:pick-corridor))
             (sr:model-valid-p (setq model (sr:model axis)))
             (setq pick (getpoint "\nPick the center station of the transit feature: "))
             (setq station (sr:station-at-pick axis pick)))
      (progn
        (initget "Left Right")
        (setq side (getkword "\nSide of alignment [Left/Right] <Right>: ")
              sign (if (equal side "Left") 1.0 -1.0)
              gap (sr:number "Clearance from corridor edge" (sr:default 'transit-clearance) T)
              length (sr:number "Feature length" (sr:default (if (equal kind "Stop") 'stop-length 'platform-length)) nil)
              width (sr:number "Feature width" (sr:default (if (equal kind "Stop") 'stop-width 'platform-width)) nil)
              values (list station sign gap length width)
              data (append (list (cons 1005 (cdr (assoc 5 (entget axis)))) (cons 1000 kind))
                           (mapcar '(lambda (value) (cons 1040 (float value))) values))
              spans (srj:tee-spans axis model)
              frame (sr:transit-frame axis spans values))
        (if frame
          (progn
            (setq entity (car frame))
            (sr:preview-path (list (vlax-curve-getPointAtDist axis station) entity) 6)
            (sr:preview-path (mapcar '(lambda (pt)
              (sr:local entity (cadr frame) (* (car pt) length) (* (cadr pt) width)))
              '((-0.5 -0.5) (0.5 -0.5) (0.5 0.5) (-0.5 0.5) (-0.5 -0.5))) 3)
            (initget "Build Cancel")
            (if (equal "Build" (getkword "\nLinked feature preview [Build/Cancel] <Cancel>: "))
              (progn
                (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)))
                (setq undo (sr:begin-undo doc))
                (regapp "SR-TRANSIT-ANCHOR")
                (setq layer (sr:layer (strcat "SR-" (strcase kind)) 5))
                (sr:write-transit axis spans data layer)
                (if (equal kind "Stop")
                  (sr:write-transit axis spans (subst '(1000 . "Pole") (assoc 1000 data) data) layer))
                (if undo (vla-EndUndoMark doc))
                (setq undo nil sr:new nil)
                (princ "\nTransit feature linked; Edit Corridor rebuilds its position.")))
            (redraw))))
      (if (and axis (not (sr:model-valid-p model)))
        (princ "\nChoose an editable Smart Road Corridor."))))
  (princ)
)

(defun c:SRTRANSIT (/ option)
  (if (sr:ready-p)
    (progn
      (initget "Corridor LinkedStop LinkedPlatform Stop Platform")
      (setq option (getkword "\nTransit [Corridor/LinkedStop/LinkedPlatform/Stop/Platform] <Corridor>: "))
      (cond
        ((equal option "LinkedStop") (sr:linked-transit "Stop"))
        ((equal option "LinkedPlatform") (sr:linked-transit "Platform"))
        ((member option '("Stop" "Platform")) (sr:feature option))
        (T (sr:create "Transit")))))

  (princ)
)

(defun sr:side-width (profile side)
  (apply '+ (cons 0.0 (mapcar 'cadr (nth side profile))))
)

(defun srj:road-arm (origin tolerance / hit axis at pick position direction model span profile a b width forward
                                       step ahead reach)
  (if (and (setq hit (entsel "\nPick an alignment on the side that leaves the junction: "))
           (setq axis (sr:corridor-source (car hit)))
           (member (cdr (assoc 0 (entget axis))) '("LINE" "ARC" "LWPOLYLINE"))
           (not (sr:junction-layout-p (entget axis)))
           (not (srj:ramp-data axis))
           (droad:planar-center-p axis) (not (vlax-curve-isClosed axis))
           (setq at (sr:station-at-wcs axis origin) pick (sr:station-at-pick axis (cadr hit)))
           (setq position (vlax-curve-getPointAtDist axis at))
           (equal (caddr position) (caddr origin) (sr:tol 1e-8))
           (<= (distance position origin) tolerance)
           (> (abs (- pick at)) (sr:tol 1e-6)))
    (progn
      ;; Sample only the picked side so a vertex at the junction gives that segment's direction.
      (setq forward (> pick at)
            reach (if forward (- (sr:length axis) at) at)
            step (min (sr:default 'sample-step) reach)
            ahead (vlax-curve-getPointAtDist axis (if forward (+ at step) (- at step)))
            direction (droad:unit-vec (mapcar '- ahead position))
            model (sr:model axis))
      (if (and (sr:model-valid-p model) (setq span (sr:span-at-station (sr:spans axis model) at)))
        (setq profile (sr:profile-at-station span at)
              a (sr:side-width profile 0)
              b (sr:side-width profile 1))
        (progn
          (setq width (sr:number "Arm width"
                         (droad:get-width-xdata axis (sr:default 'road-width)) nil)
                a (* 0.5 width) b a)))
      ;; Left and right widths follow the station direction; swap them for an arm running backwards.
      (if (not forward)
        (setq width a a b b width))
      ;; Reach limits where the corner may fall; the pick distance sets how far the arm is drawn.
      (list (droad:ccw-diff 0.0 (atan (cadr direction) (car direction))) direction a b reach (abs (- pick at))))
    (if hit
      (princ "\nChoose an open horizontal alignment passing through the junction on the same level.")))
)

(defun srj:arm-extent (arm tangent / picked)
  (setq picked (nth 5 arm))
  (if (> picked tangent)
    picked
    (+ tangent (* 0.5 (min (- (nth 4 arm) tangent) (+ (caddr arm) (cadddr arm))))))
)

(defun srj:arm-corner (origin first second radius / gap u v a b far-a far-b corner fillet p q tolerance)
  (setq tolerance (sr:tol 1e-8) gap (droad:ccw-diff (car first) (car second))
        u (cadr first) v (cadr second)
        a (sr:local origin u 0.0 (caddr first))
        b (sr:local origin v 0.0 (- (cadddr second)))
        far-a (sr:local a u (nth 5 first) 0.0)
        far-b (sr:local b v (nth 5 second) 0.0))
  (cond
    ((<= gap 1e-6) nil)
    ((>= gap (- pi 1e-7))
     (list (if (equal a b (sr:tol 1e-8)) (list far-a a far-b) (list far-a a b far-b)) nil nil))
    ((setq corner (srj:intersection a far-a b far-b))
     (if (> radius 0.0)
       (setq fillet (srj:fillet corner u v radius)))
     (setq p (if fillet (car fillet) corner) q (if fillet (cadr fillet) corner))
     (if (and (or (<= radius 0.0) fillet)
              (< (srj:dot (mapcar '- p a) u) (- (nth 4 first) (sr:tol 1e-6)))
              (< (srj:dot (mapcar '- q b) v) (- (nth 4 second) (sr:tol 1e-6))))
       (progn
         ;; Draw each arm at least past its tangent point, even when the pick was closer.
         (setq far-a (sr:local a u (srj:arm-extent first (srj:dot (mapcar '- p a) u)) 0.0)
               far-b (sr:local b v (srj:arm-extent second (srj:dot (mapcar '- q b) v)) 0.0))
       (if fillet
         (list (if (equal far-a p tolerance) (list p) (list far-a p))
               (if (equal far-b q tolerance) (list q) (list q far-b)) fillet)
         (list (droad:dedupe-pts (list far-a corner far-b) tolerance) nil nil))))))
)

(defun srj:layout-outline (plan / result item path arc)
  (foreach item plan
    (setq path (car item))
    (if (caddr item)
      (progn
        (setq arc (srj:arc-points (caddr item)))
        (if (> (distance (last path) (car arc)) (distance (last path) (last arc)))
          (setq arc (reverse arc)))
        (setq path (append path (cdr arc) (cdr (cadr item))))))
    (setq result (append result path)))
  result
)

(defun srj:road-layout (origin arms radius / ordered rest pair plan valid)
  (setq ordered (vl-sort arms '(lambda (a b) (< (car a) (car b)))))
  (if (= (length ordered) (length arms))
    (progn
      (setq rest (append ordered (list (car ordered))) valid T)
      (while (and valid (cdr rest))
        (setq pair (srj:arm-corner origin (car rest) (cadr rest) radius))
        (if pair (setq plan (cons pair plan)) (setq valid nil))
        (setq rest (cdr rest)))
      (if (and valid (sr:outline-simple-p (srj:layout-outline (reverse plan))))
        (reverse plan))))
)

(defun srj:layout-from-roads (/ origin count tolerance arms arm radius plan item fillet)
  (if (setq origin (getpoint "\nPick the junction center on the alignments: "))
    (progn
      (setq origin (trans origin 1 0))
      (initget "Three Four")
      (setq count (if (equal "Four" (getkword "\nNumber of arms [Three/Four] <Three>: ")) 4 3)
            tolerance (sr:number "Centerline tolerance" (sr:default 'centerline-tolerance) T))
      (repeat count
        (if (setq arm (srj:road-arm origin tolerance))
          (setq arms (cons arm arms))
          (exit)))
      (setq radius (sr:number "Corner radius" (sr:default 'junction-radius) T))
      (if (setq plan (srj:road-layout origin arms radius))
        (foreach item plan
          (if (cdar item) (sr:plan-geometry 'sr:poly (list (car item) nil "SR-JUNCTION")))
          (if (cdadr item) (sr:plan-geometry 'sr:poly (list (cadr item) nil "SR-JUNCTION")))
          (if (setq fillet (caddr item))
            (sr:plan-geometry 'sr:arc (list (caddr fillet) radius (cadddr fillet) (nth 4 fillet) "SR-JUNCTION"))))
        (princ "\nThe arms overlap, coincide or are too short for this radius. Check the picks and widths."))))
)
;; Each arm is (role outward-unit-vector left-width right-width available-length).
;; A corner connects the left edge of one arm to the right edge of the next.
(defun srj:tee-corner (origin a b radii / u v p q radius corner fillet first second da db bulge sweep)
  (setq u (cadr a) v (cadr b)
        p (sr:local origin u 0.0 (caddr a))
        q (sr:local origin v 0.0 (- (cadddr b))))
  (cond
    ((and (not (member 'branch (list (car a) (car b))))
          (equal p q (sr:tol 1e-8)))
     (list a b 0.0 0.0 nil))
    ((and (> (srj:cross u v) 1e-8)
          (setq corner (srj:intersection p (mapcar '+ p u) q (mapcar '+ q v))))
     (setq radius (if (member 'start (list (car a) (car b))) (car radii) (cadr radii))
           fillet (if (> radius 0.0) (srj:fillet corner u v radius))
           first (if fillet (car fillet) corner)
           second (if fillet (cadr fillet) corner)
           da (srj:dot (mapcar '- first p) u)
           db (srj:dot (mapcar '- second q) v))
     (if (or (= radius 0.0) fillet)
       (progn
         (if fillet
           (progn
             (setq sweep (/ (droad:ccw-diff (cadddr fillet) (nth 4 fillet)) 4.0)
                   bulge (/ (sin sweep) (cos sweep)))
             (if (< (srj:cross (mapcar '- first (caddr fillet)) (mapcar '- second (caddr fillet))) 0.0)
               (setq bulge (- bulge)))))
         (list a b da db
           (if fillet (list (cons first bulge) (cons second 0.0)) (list (cons corner 0.0)))
           fillet)))))
)

(defun srj:tee-tangent-fits-p (arm distance first second / back)
  ;; A skew corner can touch the same main edge past the projected node.
  (setq back (cond ((eq (car arm) 'end) (nth 4 second))
                   ((eq (car arm) 'start) (nth 4 first))
                   (T 0.0)))
  (>= distance (- (+ back (sr:tol 1e-8))))
)

(defun srj:tee-mouth (arm corners / corner distance)
  (setq distance 0.0)
  (foreach corner corners
    (cond ((eq (car arm) (caar corner)) (setq distance (max distance (caddr corner))))
          ((eq (car arm) (caadr corner)) (setq distance (max distance (cadddr corner))))))
  ;; Leave enough room for a distinct straight connection before the mouth.
  (+ distance (sr:tol 0.01))
)

(defun srj:tee-path (origin corner mouths / a b)
  (setq a (car corner) b (cadr corner))
  (append
    (list (cons (sr:local origin (cadr a) (cdr (assoc (car a) mouths)) (caddr a)) 0.0))
    (nth 4 corner)
    (list (cons (sr:local origin (cadr b) (cdr (assoc (car b) mouths)) (- (cadddr b))) 0.0)))
)

;; The plan contains open boundary paths, a closed fill loop, mouth distances
;; in arm order, and ARC data aligned with the paths.
(defun srj:tee-plan (origin arms radii / first second branch visit corners corner mouths distance arm paths loop)
  ;; 'start and 'end refer to the main alignment's station direction.
  (setq first (car arms) second (cadr arms) branch (caddr arms)
        visit (if (> (srj:cross (cadr first) (cadr branch)) 0.0)
                (list first branch second first) (list first second branch first)))
  (while (and (cdr visit) (setq corner (srj:tee-corner origin (car visit) (cadr visit) radii))
              (srj:tee-tangent-fits-p (car corner) (caddr corner) first second)
              (srj:tee-tangent-fits-p (cadr corner) (cadddr corner) first second))
    (setq corners (cons corner corners) visit (cdr visit)))
  (if (null (cdr visit))
    (progn
      (foreach arm arms
        (setq distance (srj:tee-mouth arm corners))
        (if (< distance (- (nth 4 arm) (sr:tol 1e-6)))
          (setq mouths (cons (cons (car arm) distance) mouths))))
      (if (= 3 (length mouths))
        (progn
          (setq corners (reverse corners))
          (foreach corner corners (setq paths (cons (srj:tee-path origin corner mouths) paths)))
          (setq paths (reverse paths) loop (apply 'append paths))
          (if (sr:outline-simple-p (srj:finish-preview-points loop T))
            (list paths loop (mapcar 'cdr (reverse mouths)) (mapcar '(lambda (item) (nth 5 item)) corners)))))))
)

(defun srj:tee-tag-data (entity)
  (cdadr (assoc -3 (entget entity '("SR-TEE-JUNCTION"))))
)

(defun srj:tee-record (axis / data)
  (if (and axis (setq data (srj:tee-tag-data axis))
           (member (cdr (assoc 5 (entget axis))) (srj:ramp-values 1005 data)))
    data)
)

(defun srj:tee-save-record (axis tag)
  (entmod (append (entget axis) (list (list -3 (if tag tag '("SR-TEE-JUNCTION"))))))
)

(defun srj:tee-owned (owner / selection index entity result)
  (if (and (tblsearch "APPID" "SR-TEE-JUNCTION")
           (setq selection (ssget "_X" '((410 . "Model") (-3 ("SR-TEE-JUNCTION"))))))
    (progn
      (setq index 0.0)
      (repeat (sslength selection)
        (setq entity (ssname selection index) index (1+ index))
        (if (and (not (srj:tee-record entity))
                 (member owner (srj:ramp-values 1005 (srj:tee-tag-data entity))))
          (setq result (cons entity result))))))
  result
)

(defun srj:tee-spans (axis model / owner data values range spans)
  (setq owner (cdr (assoc 5 (entget axis)))
        data (srj:tee-record axis)
        spans (sr:spans axis model))
  (if data
    (progn
      (setq values (srj:ramp-values 1040 data)
            range (if (equal owner (cdr (assoc 1005 data)))
                    (list (car values) (cadr values))
                    (list (caddr values) (cadddr values))))
      (srj:tee-clip spans range))
    spans)
)

(defun srj:tee-axis-p (axis / data model)
  (setq data (entget axis) model (sr:model axis))
  (and (equal (cdr (assoc 410 data)) "Model")
       (or (equal (cdr (assoc 0 data)) "LINE")
           (and (equal (cdr (assoc 0 data)) "LWPOLYLINE") (srj:straight-poly-p data)))
       (droad:planar-center-p axis)
       (sr:model-valid-p model))
)

(defun srj:tee-arm (role origin end left right / reach)
  (setq reach (distance origin end))
  (if (> reach (sr:tol 1e-6))
    (list role (droad:unit-vec (mapcar '- end origin)) left right reach))
)

(defun srj:tee-asphalt-span-p (span)
  (and span (null (cadddr span))
       (vl-every '(lambda (side)
                    (and side (vl-every '(lambda (band) (member (car band) '("Lane" "Shoulder" "Parking"))) side)))
                 (caddr span)))
)

(defun srj:tee-next-station (axis station forward / parameter vertex)
  (if (equal "LINE" (cdr (assoc 0 (entget axis))))
    (if forward (sr:length axis) 0.0)
    (progn
      (setq parameter (vlax-curve-getParamAtDist axis station)
            vertex (fix (+ parameter 1e-9)))
      (vlax-curve-getDistAtParam axis
        (if forward
          (min (1+ vertex) (vlax-curve-getEndParam axis))
          (max 0 (if (equal parameter vertex 1e-9) (1- vertex) vertex))))))
)

(defun srj:tee-station (main point / station projected)
  (if (and (setq station (sr:station-at-wcs main point))
           (> station (sr:tol 1e-6)) (< station (- (sr:length main) (sr:tol 1e-6)))
           (setq projected (vlax-curve-getPointAtDist main station))
           (equal (caddr point) (caddr projected) (sr:tol 1e-6))
           (<= (distance point projected) (max (sr:tol 1e-6) (sr:default 'centerline-tolerance))))
    station)
)

;; The branch station at the junction can be outside the source by the
;; configured tolerance. Project along the real terminal segment so that
;; the generated mouth remains perpendicular to the original branch.
(defun srj:tee-site (main branch / c d at-start at-end origin station main-span branch-span main-profile
                                  branch-profile branch-end branch-length branch-station arms a b target junction)
  (setq c (vlax-curve-getStartPoint branch) d (vlax-curve-getEndPoint branch)
        at-start (srj:tee-station main c) at-end (srj:tee-station main d)
        branch-length (sr:length branch))
  (if (and (or at-start at-end) (not (and at-start at-end)))
    (progn
      (setq station (if at-start at-start at-end)
            branch-end (if at-start c d)
            main-span (sr:span-at-station (sr:spans main (sr:model main)) station)
            branch-span (sr:span-at-station (sr:spans branch (sr:model branch))
                          (if at-start 0.0 branch-length)))
      (if (and (srj:tee-asphalt-span-p main-span) (srj:tee-asphalt-span-p branch-span))
        (progn
          (setq main-profile (caddr main-span) branch-profile (caddr branch-span)
                a (vlax-curve-getPointAtDist main (max (car main-span) (srj:tee-next-station main station nil)))
                b (vlax-curve-getPointAtDist main (min (cadr main-span) (srj:tee-next-station main station T)))
                target (vlax-curve-getPointAtDist branch
                         (if at-start
                           (min (cadr branch-span) (srj:tee-next-station branch 0.0 T))
                           (max (car branch-span) (srj:tee-next-station branch branch-length nil))))
                junction (srj:intersection a b branch-end target))
          (if (and junction
                   (<= (distance junction branch-end) (max (sr:tol 1e-6) (sr:default 'centerline-tolerance)))
                   (setq station (srj:tee-station main junction))
                   (equal junction (vlax-curve-getPointAtDist main station) (sr:tol 1e-6))
                   (< (+ (distance a junction) (distance junction b)) (+ (distance a b) (sr:tol 1e-6)))
                   (setq origin junction))
            (progn
              (setq branch-station (srj:dot (mapcar '- origin branch-end)
                                     (droad:unit-vec (mapcar '- target branch-end)))
                    branch-station (if at-start branch-station (- branch-length branch-station))
                    arms (list (srj:tee-arm 'end origin b (sr:side-width main-profile 0) (sr:side-width main-profile 1))
                               (srj:tee-arm 'start origin a (sr:side-width main-profile 1) (sr:side-width main-profile 0))
                               (srj:tee-arm 'branch origin target
                                 (sr:side-width branch-profile (if at-start 0 1))
                                 (sr:side-width branch-profile (if at-start 1 0)))))
              (if (vl-every '(lambda (arm) arm) arms)
                (list origin arms station at-start branch-station))))))))
)

;; Use one clipping routine for commits and later paint operations.
(defun srj:tee-clip (spans range / span pieces)
  (foreach span spans
    (setq pieces (append pieces (sr:span-without-ranges span (list range)))))
  pieces
)

(defun srj:tee-ranges (site branch plan / station mouths length mouth branch-range)
  (setq station (caddr site) mouths (caddr plan) length (sr:length branch)
        mouth (if (cadddr site) (+ (nth 4 site) (caddr mouths)) (- (nth 4 site) (caddr mouths)))
        branch-range (if (cadddr site) (list 0.0 mouth) (list mouth length)))
  (if (< (sr:tol 1e-6) mouth (- length (sr:tol 1e-6)))
    (list (list (- station (cadr mouths)) (+ station (car mouths))) branch-range))
)

(defun srj:tee-tag (main branch ranges settings)
  (append (list "SR-TEE-JUNCTION" '(1070 . 1)
                (cons 1005 (cdr (assoc 5 (entget main))))
                (cons 1005 (cdr (assoc 5 (entget branch))))
                (cons 1070 (if (caddr settings) 1 0)))
          (mapcar '(lambda (value) (cons 1040 (float value)))
                  (append (car ranges) (cadr ranges) (list (car settings) (cadr settings)))))
)

(defun srj:tee-write (plan paint tag / paths fillets path fillet loop layer entity)
  (setq paths (car plan) fillets (cadddr plan) loop (cadr plan)
        layer (sr:layer "SR-JUNCTION" 2))
  ;; Tag only the junction geometry created here. Corridor output has its own ownership.
  (foreach path paths
    (setq fillet (car fillets) fillets (cdr fillets))
    (if fillet
      (progn
        (sr:poly (list (caar path) (car fillet)) nil layer)
        (sr:arc (caddr fillet) (distance (caddr fillet) (car fillet)) (cadddr fillet) (nth 4 fillet) layer)
        (sr:poly (list (cadr fillet) (car (last path))) nil layer))
      (sr:make-poly path nil layer)))
  (if paint
    (sr:style-solid-loops (list loop) (sr:style-layer "SR-FILL-ASPHALT" '(57 61 65))))
  (foreach entity sr:new
    (if (not (entmod (append (entget entity) (list (list -3 tag))))) (exit)))
)

(defun srj:tee-commit (main branch ranges plan settings existing
                      / *error* sr:new sr:owner sr:previewing doc undo erased entity old
                        work axis owner appearance pieces range transit style tag prior record rollback-failed)
  (defun *error* (message)
    (foreach entity sr:new
      (if (and (entget entity) (not (entdel entity))) (setq rollback-failed T)))
    (foreach entity erased
      (if (and (not (entget entity)) (not (entdel entity))) (setq rollback-failed T)))
    (foreach record prior
      (if (not (srj:tee-save-record (car record) (cdr record))) (setq rollback-failed T)))
    (if undo (vla-EndUndoMark doc))
    (if (and message (not (wcmatch (strcase message) "*CANCEL*,*QUIT*,*BREAK*")))
      (princ (strcat "\nSmart Road: " message)))
    (if rollback-failed (princ "\nJunction rollback is incomplete. Use U to undo the operation."))
    (princ)
  )
  (setq old existing tag (if plan (srj:tee-tag main branch ranges settings)))
  (foreach axis (vl-remove nil (list main branch))
    (setq owner (cdr (assoc 5 (entget axis)))
          appearance (sr:style-owned owner)
          old (append old (sr:old-edges owner) appearance)
          range (car ranges) ranges (cdr ranges) transit (sr:transit-owned owner)
          pieces (sr:spans axis (sr:model axis)))
    (if range (setq pieces (srj:tee-clip pieces range)))
    (if (vl-some '(lambda (item) (not (sr:transit-frame axis pieces (sr:extent (sr:transit-data item)))))
                 transit)
      (progn (princ "\nA linked transit feature falls outside the retained corridor. Move it before building.") (exit)))
    (setq old (append old transit)
          work (cons (list axis owner pieces (car appearance) transit) work)))
  (if (not (vl-every 'sr:writable-p (append (vl-remove nil (list main branch)) old)))
    (progn (princ "\nUnlock the alignments and the affected layers before building.") (exit)))
  (if (or (caddr settings) (vl-some '(lambda (item) (cadddr item)) work))
    (if (= 0 (getvar "FILLMODE"))
      (progn (princ "\nSet FILLMODE to 1 and REGEN before painting.") (exit))))
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)) undo (sr:begin-undo doc))
  (if plan
    (progn
      (if (not (or (tblsearch "APPID" "SR-TEE-JUNCTION") (regapp "SR-TEE-JUNCTION"))) (exit))
      (srj:tee-write plan (caddr settings) tag)))
  (foreach style work
    (setq sr:owner (cadr style) appearance (cadddr style))
    (sr:render-spans (car style) (caddr style))
    (foreach entity (nth 4 style)
      (sr:write-transit (car style) (caddr style) (sr:transit-data entity)
        (cdr (assoc 8 (entget entity)))))
    (if appearance
      (sr:style-render (car style) (caddr style) sr:owner
        (sr:style-scheme appearance) (sr:style-dimensions appearance))))
  (foreach axis (vl-remove nil (list main branch))
    (setq record (srj:tee-record axis))
    (if (srj:tee-save-record axis tag)
      (setq prior (cons (cons axis (if record (cons "SR-TEE-JUNCTION" record))) prior))
      (exit)))
  (foreach entity old
    (if (entdel entity) (setq erased (cons entity erased)) (exit)))
  (if undo (vla-EndUndoMark doc))
  (setq undo nil prior nil sr:new nil erased nil)
  (princ (if plan "\nJunction built." "\nJunction removed and corridor boundaries restored."))
  T
)

(defun srj:tee-ui-accept (/ first second)
  (setq first (sr:tile-length (get_tile "start") (car sr:tee-settings))
        second (sr:tile-length (get_tile "finish") (cadr sr:tee-settings)))
  (if (and first second (>= first 0.0) (>= second 0.0))
    (progn
      (setq sr:tee-settings (list first second (equal (get_tile "paint") "1")))
      (done_dialog 1))
    (set_tile "status" "Enter nonnegative corner radii. Zero makes a square corner."))
)

(defun srj:tee-dialog-run (path sr:tee-settings / line)
  (if (setq sr:ui-file (open path "w"))
    (progn
      (foreach line
        '("sr_tee : dialog { label = \"Smart Road - Junction Connector\";"
          " : text { key = \"units\"; width = 64; }"
          " : edit_box { key = \"start\"; label = \"Corner on main start side\"; edit_width = 16; }"
          " : edit_box { key = \"finish\"; label = \"Corner on main end side\"; edit_width = 16; }"
          " : toggle { key = \"paint\"; label = \"Fill junction pavement\"; }"
          " : text { key = \"status\"; width = 64; }"
          " ok_cancel; }")
        (write-line line sr:ui-file))
      (close sr:ui-file)
      (setq sr:ui-file nil sr:ui-dcl-id (load_dialog path))))
  (if (and sr:ui-dcl-id (> sr:ui-dcl-id 0) (new_dialog "sr_tee" sr:ui-dcl-id))
    (progn
      (set_tile "units" (strcat "Corner radii in " (sr:display-unit) ". Zero makes a square corner."))
      (set_tile "start" (sr:display-text (car sr:tee-settings)))
      (set_tile "finish" (sr:display-text (cadr sr:tee-settings)))
      (set_tile "paint" (if (caddr sr:tee-settings) "1" "0"))
      (action_tile "accept" "(srj:tee-ui-accept)")
      (action_tile "cancel" "(done_dialog 0)")
      (if (= 1 (start_dialog)) sr:tee-settings))
    'unavailable)
)

(defun srj:tee-dialog (settings / path result sr:ui-file sr:ui-dcl-id paint)
  (setq path (vl-filename-mktemp "smart-road-tee-" nil ".dcl")
        result (if path (vl-catch-all-apply 'srj:tee-dialog-run (list path settings)) 'unavailable))
  (if sr:ui-file (close sr:ui-file))
  (if (and sr:ui-dcl-id (> sr:ui-dcl-id 0)) (unload_dialog sr:ui-dcl-id))
  (if (and path (findfile path)) (vl-file-delete path))
  (if (or (eq result 'unavailable) (vl-catch-all-error-p result))
    (progn
      (setq settings (list (sr:number "Corner radius on main start side" (car settings) T)
                           (sr:number "Corner radius on main end side" (cadr settings) T)
                           (caddr settings)))
      (initget "Yes No")
      (setq paint (getkword (strcat "\nFill junction pavement [Yes/No] <" (if (caddr settings) "Yes" "No") ">: ")))
      (list (car settings) (cadr settings) (if paint (equal paint "Yes") (caddr settings))))
    result)
)

(defun srj:tee-preview (plan / path previous)
  (setq previous (last (car plan)))
  (foreach path (car plan)
    (sr:preview-path (srj:finish-preview-points path nil) 3)
    (sr:preview-path (list (car (last previous)) (caar path)) 6)
    (setq previous path))
)

(defun srj:tee-edit (main branch site settings existing / *error* choice plan ranges)
  (defun *error* (message)
    (redraw)
    (if (and message (not (wcmatch (strcase message) "*CANCEL*,*QUIT*,*BREAK*")))
      (princ (strcat "\nSmart Road: " message)))
    (princ))
  (while (and settings (setq settings (srj:tee-dialog settings)))
    (setq plan (srj:tee-plan (car site) (cadr site) settings))
    (if (and plan (setq ranges (srj:tee-ranges site branch plan)))
      (progn
        (srj:tee-preview plan)
        (initget "Build Edit Cancel")
        (setq choice (getkword "\nJunction preview [Build/Edit/Cancel] <Cancel>: ")))
      (progn
        (princ "\nThe corner radii do not fit or the junction boundary overlaps. Reduce the radii or revise the alignments.")
        (initget "Edit Cancel")
        (setq choice (getkword "\nJunction [Edit/Cancel] <Edit>: "))
        (if (null choice) (setq choice "Edit"))))
    (redraw)
    (if (equal choice "Build")
      (srj:tee-commit main branch ranges plan settings existing))
    (if (not (equal choice "Edit")) (setq settings nil)))
)

(defun srj:tee-new (/ selection index axes axis main branch site owner-a owner-b radius)
  (if (setq selection (ssget "_I"))
    (progn
      (setq index 0.0)
      (repeat (sslength selection)
        (setq axis (sr:corridor-source (ssname selection index)) index (1+ index))
        (if (and axis (sr:model axis) (not (member axis axes))) (setq axes (cons axis axes))))))
  (if (= 2 (length axes))
    (setq main (car axes) branch (cadr axes))
    (setq main (sr:pick-corridor) branch (if main (sr:pick-corridor))))
  (cond
    ((not (and main branch)) nil)
    ((or (eq main branch) (not (and (srj:tee-axis-p main) (srj:tee-axis-p branch))))
     (princ "\nChoose two corridors built from open straight-segment alignments."))
    ((not (or (setq site (srj:tee-site main branch))
              (and (setq site (srj:tee-site branch main)) (setq axis main main branch branch axis))))
     (princ "\nThe branch must end on the main alignment at the same level, with constant asphalt sections on both sides near the junction."))
    (T
     (setq owner-a (cdr (assoc 5 (entget main))) owner-b (cdr (assoc 5 (entget branch))))
     (cond
       ((or (srj:tee-record main) (srj:tee-record branch))
        (princ "\nA corridor already belongs to a junction. Use Rebuild or Clear."))
       ((or (srj:ramp-links owner-a) (srj:ramp-links owner-b))
        (princ "\nClear the linked ramp before building a junction on this corridor."))
       ((not (and (sr:paintable-plan main (sr:model main) owner-a)
                  (sr:paintable-plan branch (sr:model branch) owner-b)
                  (not (vl-some '(lambda (edge) (assoc -3 (entget edge '("SR-JUNCTION-EDIT"))))
                         (append (sr:old-edges owner-a) (sr:old-edges owner-b))))))
        (princ "\nRebuild both corridors and resolve manual edge trims before connecting."))
       (T
        (setq radius (sr:default 'junction-radius))
        (srj:tee-edit main branch site
          (list radius radius (or (sr:style-owned owner-a) (sr:style-owned owner-b))) nil)))))
)

(defun srj:tee-existing (mode / hit entity data owner existing handles main branch site values orphan)
  (if (setq hit (entsel "\nSelect the junction or one of its corridors: "))
    (progn
      (setq entity (car hit)
            data (cond
                   ((srj:tee-record (sr:corridor-source entity)))
                   ((or (sr:junction-layout-p (entget entity))
                        (equal "HATCH" (cdr (assoc 0 (entget entity)))))
                    (srj:tee-tag-data entity))))
      (cond
        ((null data) (princ "\nNo linked junction was found."))
        (T
         (setq handles (srj:ramp-values 1005 data) owner (car handles)
               existing (srj:tee-owned owner)
               main (handent owner) branch (handent (cadr handles))
               main (if (and main (entget main)) main)
               branch (if (and branch (entget branch)) branch)
               values (srj:ramp-values 1040 data))
         (cond
           ((vl-some '(lambda (axis) (and axis (not (sr:model-valid-p (sr:model axis)))))
                     (list main branch))
            (princ "\nRepair the surviving corridor data before updating this junction."))
           ((equal (strcase mode) "CLEAR")
            (initget "Clear Cancel")
            (if (equal "Clear" (getkword "\nRestore available corridors [Clear/Cancel] <Cancel>: "))
              (progn
                (foreach orphan (list (if (null main) owner) (if (null branch) (cadr handles)))
                  (if orphan
                    (setq existing (append existing (sr:old-edges orphan)
                                       (sr:style-owned orphan) (sr:transit-owned orphan)))))
                (srj:tee-commit main branch nil nil nil existing))))
           ((and main branch (srj:tee-axis-p main) (srj:tee-axis-p branch)
                 (setq site (srj:tee-site main branch)) (= 6 (length values)))
            (srj:tee-edit main branch site
              (list (nth 4 values) (nth 5 values) (= 1 (cadr (srj:ramp-values 1070 data))))
              existing))
           (T (princ "\nRestore a same-level T alignment or use Clear to detach the junction.")))))))
)

(defun c:SRJUNCTION (/ option)
  (cond
    ((not (sr:ready-p)) nil)
    ((/= 0 (logand 2 (getvar "UNDOCTL"))) (princ "\nEnable UNDO (All) first."))
    (T
      (initget "FromRoads Outline Rebuild CLear Tee Cross Roundabout TurnLane Diverge Merge RampClear")
      (setq option (getkword "\nJunction [FromRoads/Outline/Rebuild/Clear/Tee/Cross/Roundabout/TurnLane/Diverge/Merge/RampClear] <Cross>: "))
      (cond
        ((equal option "FromRoads") (srj:tee-new))
        ((equal option "Outline") (sr:feature "FromRoads"))
        ((and option (member (strcase option) '("REBUILD" "CLEAR"))) (srj:tee-existing option))
        ((member option '("Diverge" "Merge" "RampClear")) (srj:ramp-command option))
        (T (sr:feature (if option option "Cross"))))))
  (princ)
)

(defun c:SREDIT () (sr:edit))

(defun sr:profile-template-key (name)
  (setq name (strcase name))
  (if (and (> (strlen name) 0) (<= (strlen name) 40)
           (not (wcmatch name "*[~A-Z0-9_]*")))
    (strcat "SmartRoad_Profile_" name))
)

;; Appearance is (scheme custom-dimensions-in-metres). Nil dimensions inherit SRSETTINGS.
(setq sr:appearance-schemes '("Edges" "YellowDash" "DoubleYellow" "WhiteDash" "NoCenter")
      sr:marking-keys '(marking-width marking-dash marking-gap marking-double-gap))

(defun sr:marking-dimensions-valid-p (dimensions)
  (and (listp dimensions) (equal 4 (vl-list-length dimensions))
       (vl-every '(lambda (value) (and (numberp value) (> value 0.0))) dimensions))
)

(defun sr:appearance-valid-p (appearance)
  (and (listp appearance) (equal 2 (vl-list-length appearance))
       (member (car appearance) sr:appearance-schemes)
       (or (null (cadr appearance)) (sr:marking-dimensions-valid-p (cadr appearance))))
)

(defun sr:selected-style (appearance)
  (if (not (equal (car appearance) "Edges")) (car appearance))
)

(defun sr:selected-marking-dimensions (appearance)
  (cond ((cadr appearance)) (T (sr:style-dimensions nil)))
)

(defun sr:write-appearance-tiles (file / line)
  (foreach line
    '("  : boxed_column { label = \"Appearance\";"
      "    : popup_list { key = \"appearance\"; label = \"Surface and centerline\"; width = 46; }"
      "    : toggle { key = \"custom_dimensions\"; label = \"Use custom marking dimensions\"; }"
      "    : text { key = \"marking_units\"; width = 68; }"
      "    : row {"
      "      : edit_box { key = \"marking-width\"; label = \"Stripe width\"; edit_width = 12; edit_limit = 24; }"
      "      : edit_box { key = \"marking-dash\"; label = \"Dash length\"; edit_width = 12; edit_limit = 24; }"
      "    }"
      "    : row {"
      "      : edit_box { key = \"marking-gap\"; label = \"Gap between dashes\"; edit_width = 12; edit_limit = 24; }"
      "      : edit_box { key = \"marking-double-gap\"; label = \"Gap between double stripes\"; edit_width = 12; edit_limit = 24; }"
      "    }"
      "  }")
    (write-line line file))
)

(defun sr:appearance-ui-enable (/ key mode)
  (setq mode (if (equal (get_tile "custom_dimensions") "1") 0 1))
  (foreach key sr:marking-keys (mode_tile (strcase (vl-symbol-name key) T) mode))
)

(defun sr:appearance-ui-refresh ()
  (set_tile "appearance"
    (itoa (- (length sr:appearance-schemes) (length (member (car sr:ui-appearance) sr:appearance-schemes)))))
  (set_tile "custom_dimensions" (if (cadr sr:ui-appearance) "1" "0"))
  (set_tile "marking_units" (strcat "Marking dimensions in " (sr:display-unit) ". Defaults come from Smart Road Settings."))
  (mapcar
    '(lambda (key value)
       (set_tile (strcase (vl-symbol-name key) T) (sr:setting-text key value (sr:display-unit))))
    sr:marking-keys (sr:selected-marking-dimensions sr:ui-appearance))
  (sr:appearance-ui-enable)
)

(defun sr:appearance-ui-read (/ scheme current dimensions key value tile invalid)
  (setq scheme (nth (atoi (get_tile "appearance")) sr:appearance-schemes))
  (if (equal (get_tile "custom_dimensions") "1")
    (progn
      (setq current (sr:selected-marking-dimensions sr:ui-appearance))
      (foreach key sr:marking-keys
        (setq tile (strcase (vl-symbol-name key) T)
              value (sr:setting-input key (vl-string-trim " " (get_tile tile)) (sr:display-unit) (car current))
              current (cdr current))
        (if (sr:setting-valid-p key value)
          (setq dimensions (cons value dimensions))
          (if (null invalid) (setq invalid tile))))))
  (if invalid
    (progn
      (set_tile "status" (strcat "Enter a positive marking dimension in " (sr:display-unit) "."))
      (mode_tile invalid 2)
      (mode_tile invalid 3)
      nil)
    (list scheme (reverse dimensions)))
)

(defun sr:write-profile-dialog (file profile appearance / line)
  (write-line "sr_profile : dialog {" file)
  (write-line (if profile
                "  label = \"Smart Road - Cross Section\";"
                "  label = \"Smart Road - Surface and Markings\";") file)
  (if profile
    (foreach line
      '("  : text { key = \"units\"; width = 68; }"
        "  : row {"
        "    : boxed_column { label = \"Left of alignment\";"
        "      : list_box { key = \"left\"; width = 35; height = 10; tabs = \"16\"; }"
        "    }"
        "    : boxed_column { label = \"Right of alignment\";"
        "      : list_box { key = \"right\"; width = 35; height = 10; tabs = \"16\"; }"
        "    }"
        "  }"
        "  : row {"
        "    : popup_list { key = \"kind\"; label = \"Band type\"; width = 28; }"
        "    : edit_box { key = \"width\"; label = \"Width\"; edit_width = 16; edit_limit = 24; }"
        "  }"
        "  : row {"
        "    : button { key = \"add_left\"; label = \"Add Left\"; }"
        "    : button { key = \"add_right\"; label = \"Add Right\"; }"
        "    : button { key = \"insert\"; label = \"Insert Before\"; }"
        "    : button { key = \"update\"; label = \"Update Selected\"; }"
        "    : button { key = \"remove\"; label = \"Remove\"; }"
        "  }"
        "  : row {"
        "    : popup_list { key = \"road_preset\"; label = \"Road preset\"; width = 30; }"
        "    : button { key = \"apply_preset\"; label = \"Apply preset\"; }"
        "  }"
        "  : boxed_row { label = \"Template\";"
        "    : edit_box { key = \"template\"; label = \"Name\"; edit_width = 19; edit_limit = 40; }"
        "    : button { key = \"load\"; label = \"Load\"; }"
        "    : button { key = \"save\"; label = \"Save\"; }"
        "    : toggle { key = \"replace\"; label = \"Replace existing\"; }"
        "  }"
        "  : popup_list { key = \"legacy_units\"; label = \"Original unit of an unlabeled template\"; width = 36; }")
      (write-line line file)))
  (if appearance (sr:write-appearance-tiles file))
  (write-line "  : text { key = \"status\"; width = 68; }" file)
  (write-line "  ok_cancel; }" file)
)


(defun sr:profile-ui-list (key bands / band)
  (start_list key)
  (foreach band bands
    (add_list (strcat (car band) "\t" (sr:display-text (cadr band)))))
  (end_list)
)

(defun sr:profile-ui-selection (side index / band)
  (setq sr:ui-side side
        sr:ui-index index
        band (if index (nth index (nth side sr:ui-profile))))
  (set_tile "left" (if (and band (= side 0)) (itoa index) ""))
  (set_tile "right" (if (and band (= side 1)) (itoa index) ""))
  (mode_tile "update" (if band 0 1))
  (mode_tile "remove" (if band 0 1))
  (mode_tile "insert" (if (and band (< (length (nth side sr:ui-profile)) 16)) 0 1))
  (mode_tile "add_left" (if (< (length (car sr:ui-profile)) 16) 0 1))
  (mode_tile "add_right" (if (< (length (cadr sr:ui-profile)) 16) 0 1))
  (if band
    (progn
      (set_tile "kind" (itoa (- (length sr:bands) (length (member (assoc (car band) sr:bands) sr:bands)))))
      (set_tile "width" (sr:display-text (cadr band)))))
)

(defun sr:profile-ui-refresh (side index)
  (sr:profile-ui-list "left" (car sr:ui-profile))
  (sr:profile-ui-list "right" (cadr sr:ui-profile))
  (sr:profile-ui-selection side index)
)

(defun sr:profile-ui-apply-preset (/ preset)
  (setq preset (nth (atoi (get_tile "road_preset")) sr:road-presets)
        sr:ui-profile (sr:scale-default-profile (cadr preset)))
  (sr:profile-ui-refresh (if (car sr:ui-profile) 0 1) 0)
  (set_tile "status" (strcat (car preset) " road preset applied."))
)

(defun sr:profile-ui-pick (side value)
  (if (> (strlen value) 0)
    (progn
      (sr:profile-ui-selection side (atoi value))
      (set_tile "status" "")))
)

(defun sr:profile-splice (bands index skip insertion / prefix)
  (repeat index
    (setq prefix (cons (car bands) prefix)
          bands (cdr bands)))
  (append (reverse prefix) insertion (if skip (cdr bands) bands))
)

(defun sr:profile-ui-edit (action side / bands index kind old-band raw width updated)
  (setq bands (nth side sr:ui-profile)
        index (if (equal action "add") (length bands) sr:ui-index))
  (if (not (equal action "remove"))
    (progn
      (setq kind (car (nth (atoi (get_tile "kind")) sr:bands))
            old-band (if (equal action "update") (nth index bands))
            raw (vl-string-trim " " (get_tile "width"))
            width (sr:tile-length raw (if old-band (cadr old-band))))))
  (cond
    ((null index) nil)
    ((and (member action '("add" "insert")) (>= (length bands) 16))
     (set_tile "status" "A side can contain up to 16 bands."))
    ((and (not (equal action "remove")) (or (null width) (<= width 0.0)))
     (set_tile "status" (strcat "Enter a positive width in " (sr:display-unit) "."))
     (mode_tile "width" 2)
     (mode_tile "width" 3))
    (T
     (setq updated (sr:profile-splice bands index
                     (member action '("update" "remove"))
                     (if (not (equal action "remove")) (list (list kind width))))
           sr:ui-profile (if (= side 0)
                           (list updated (cadr sr:ui-profile))
                           (list (car sr:ui-profile) updated)))
     (sr:profile-ui-refresh side (if updated (min index (1- (length updated)))))
     (set_tile "status" "")))
)


(defun sr:pack-profile (profile)
  (vl-prin1-to-string (list "SR-PROFILE-2" (sr:scale-profile profile (/ 1.0 (sr:unit-scale)))))
)

(defun sr:pack-cross-section (profile appearance)
  (if appearance
    (vl-prin1-to-string
      (list "SR-PROFILE-3" (sr:scale-profile profile (/ 1.0 (sr:unit-scale))) appearance))
    (sr:pack-profile profile))
)

(defun sr:unpack-cross-section (value legacy-unit / record profile source-scale appearance)
  (if value
    (progn
      (setq record (vl-catch-all-apply 'read (list value)))
      (cond
        ((and (listp record) (equal (car record) "SR-PROFILE-3") (equal (vl-list-length record) 3))
         (setq profile (cadr record) source-scale 1.0
               appearance (if (sr:appearance-valid-p (caddr record)) (caddr record))))
        ((and (listp record) (equal (car record) "SR-PROFILE-2") (equal (vl-list-length record) 2))
         (setq profile (cadr record) source-scale 1.0))
        ((and (listp record) (equal (car record) "SR-PROFILE-1")
              (equal (vl-list-length record) 4) (numberp (caddr record)) (> (caddr record) 0.0))
         (setq profile (cadddr record) source-scale (caddr record)))
        ((setq source-scale (sr:unit-factor legacy-unit))
         (setq profile record)))
      (if (and source-scale (sr:profile-valid-p profile))
        (list (sr:scale-profile profile (/ (sr:unit-scale) source-scale)) appearance))))
)

(defun sr:unpack-profile (value legacy-unit)
  (car (sr:unpack-cross-section value legacy-unit))
)

(defun sr:save-profile-template (key profile appearance)
  (setenv key
    (sr:pack-cross-section profile
      (if appearance appearance (cadr (sr:unpack-cross-section (getenv key) nil)))))
)

(defun sr:unit-index (unit)
  (itoa (- (length sr:units) (length (member (assoc unit sr:units) sr:units))))
)

(defun sr:unit-popup (key unit allow-unspecified / entry)
  (start_list key)
  (if allow-unspecified (add_list "Choose original unit..."))
  (foreach entry sr:units (add_list (strcat (cadr entry) " (" (car entry) ")")))
  (end_list)
  (set_tile key (if allow-unspecified "0" (sr:unit-index unit)))
)

(defun sr:profile-ui-template (action / key value profile record source index section appearance)
  (setq key (sr:profile-template-key (vl-string-trim " " (get_tile "template"))))
  (cond
    ((null key)
     (set_tile "status" "Use letters, digits, and underscores for the template name.")
     (mode_tile "template" 2))
    ((equal action "load")
     (setq value (getenv key)
           record (if value (vl-catch-all-apply 'read (list value)))
           index (atoi (get_tile "legacy_units"))
           source (if (> index 0) (car (nth (1- index) sr:units))))
     (cond
       ((and (sr:profile-valid-p record) (not source))
        (set_tile "status" "Choose the original width unit of this unlabeled template, then click Load."))
       ((setq section (sr:unpack-cross-section value source))
        (setq profile (car section) sr:ui-profile profile)
        (if (and sr:ui-appearance (cadr section))
          (progn
            (setq sr:ui-appearance (cadr section))
            (sr:appearance-ui-refresh)))
        (sr:profile-ui-refresh (if (car profile) 0 1) 0)
        (set_tile "status" "Template loaded.")
        (set_tile "legacy_units" "0"))
       (T (set_tile "status" "No valid template with that name."))))
    ((not (sr:profile-valid-p sr:ui-profile))
     (set_tile "status" "Add at least one band before saving."))
    ((and (getenv key) (not (equal (get_tile "replace") "1")))
     (set_tile "status" "Enable Replace existing to overwrite this template."))
    ((and sr:ui-appearance (not (setq appearance (sr:appearance-ui-read)))) nil)
    ((sr:save-profile-template key sr:ui-profile appearance)
     (set_tile "replace" "0")
     (set_tile "status" "Template saved."))
    (T (set_tile "status" "Could not save the template.")))
)

(defun sr:profile-ui-accept (/ appearance)
  (cond
    ((and sr:ui-profile (not (sr:profile-valid-p sr:ui-profile)))
     (set_tile "status" "Add at least one band to use this cross section."))
    ((and sr:ui-appearance (not (setq appearance (sr:appearance-ui-read)))) nil)
    (T
     (setq sr:ui-appearance appearance)
     (done_dialog 1)))
)

(defun sr:run-profile-dialog (path sr:ui-profile sr:ui-appearance / sr:ui-side sr:ui-index band)
  (setq sr:ui-file (open path "w"))
  (if sr:ui-file
    (progn
      (sr:write-profile-dialog sr:ui-file sr:ui-profile sr:ui-appearance)
      (close sr:ui-file)
      (setq sr:ui-file nil sr:ui-dcl-id (load_dialog path))))
  (if (and sr:ui-dcl-id (> sr:ui-dcl-id 0) (new_dialog "sr_profile" sr:ui-dcl-id))
    (progn
      (if sr:ui-profile
        (progn
          (start_list "kind")
          (foreach band sr:bands (add_list (car band)))
          (end_list)
          (set_tile "kind" "0")
          (start_list "road_preset")
          (foreach band sr:road-presets (add_list (car band)))
          (end_list)
          (set_tile "road_preset" "0")
          (action_tile "apply_preset" "(sr:profile-ui-apply-preset)")
          (set_tile "units" (strcat "Bands are listed from the alignment outward. Widths are in " (sr:display-unit) "."))
          (sr:unit-popup "legacy_units" nil T)
          (set_tile "width" (sr:format-number (* (cadar sr:bands) (sr:unit-factor (sr:display-unit)))))
          (sr:profile-ui-refresh (if (car sr:ui-profile) 0 1)
                                (if (or (car sr:ui-profile) (cadr sr:ui-profile)) 0))
          (action_tile "kind" "(set_tile \"width\" (sr:format-number (* (cadr (nth (atoi $value) sr:bands)) (sr:unit-factor (sr:display-unit)))))")
          (action_tile "left" "(sr:profile-ui-pick 0 $value)")
          (action_tile "right" "(sr:profile-ui-pick 1 $value)")
          (action_tile "add_left" "(sr:profile-ui-edit \"add\" 0)")
          (action_tile "add_right" "(sr:profile-ui-edit \"add\" 1)")
          (action_tile "insert" "(sr:profile-ui-edit \"insert\" sr:ui-side)")
          (action_tile "update" "(sr:profile-ui-edit \"update\" sr:ui-side)")
          (action_tile "remove" "(sr:profile-ui-edit \"remove\" sr:ui-side)")
          (action_tile "load" "(sr:profile-ui-template \"load\")")
          (action_tile "save" "(sr:profile-ui-template \"save\")")))
      (if sr:ui-appearance
        (progn
          (start_list "appearance")
          (add_list "Edges only (no surfaces or markings)")
          (foreach band (cdr sr:appearance-schemes) (add_list band))
          (end_list)
          (sr:appearance-ui-refresh)
          (action_tile "custom_dimensions" "(sr:appearance-ui-enable)")))
      (action_tile "accept" "(sr:profile-ui-accept)")
      (action_tile "cancel" "(done_dialog 0)")
      (if (= (start_dialog) 1)
        (if sr:ui-appearance (list sr:ui-profile sr:ui-appearance) sr:ui-profile)))
    'unavailable)
)

(defun sr:configure-dialog (profile appearance / path sr:ui-file sr:ui-dcl-id result)
  (setq path (vl-filename-mktemp "smart-road-profile-" nil ".dcl"))
  (if path
    (progn
      (setq result (vl-catch-all-apply 'sr:run-profile-dialog (list path profile appearance)))
      (if sr:ui-file (close sr:ui-file))
      (if (and sr:ui-dcl-id (> sr:ui-dcl-id 0)) (unload_dialog sr:ui-dcl-id))
      (if (findfile path) (vl-file-delete path))
      (if (vl-catch-all-error-p result) 'unavailable result))
    'unavailable)
)

;;; SRSETTINGS: edit the working values, then keep them for this drawing or
;;; as the user's defaults for new drawings.

(defun sr:write-settings-dialog (file / line)
  (foreach line
    '("sr_settings : dialog {"
      "  label = \"Smart Road - Settings\";"
      "  : popup_list { key = \"display\"; label = \"Input and display units\"; width = 25; }"
      "  : popup_list { key = \"geometry\"; label = \"Drawing coordinate units\"; width = 25; }"
      "  : text { label = \"Change input and display units to convert the values below.\"; }"
      "  : text { label = \"Drawing coordinate units describe the real length of one DWG unit.\"; }"
      "  : toggle { key = \"confirm_geometry\"; label = \"Confirm coordinate units for existing geometry\"; }"
      "  : text { key = \"dimension_units\"; width = 86; }"
      "  : list_box { key = \"items\"; width = 86; height = 20; tabs = \"42 62\"; }"
      "  : row {"
      "    : edit_box { key = \"value\"; label = \"Value\"; edit_width = 16; }"
      "    : button { key = \"set\"; label = \"&Set\"; }"
      "    : button { key = \"reset\"; label = \"&Built-in value\"; }"
      "  }"
      "  : text { key = \"status\"; width = 86; }"
      "  : row {"
      "    : button { key = \"drawing\"; label = \"Keep in this &drawing\"; }"
      "    : button { key = \"user\"; label = \"Save as my d&efaults\"; }"
      "    : button { key = \"factory\"; label = \"All &built-in values\"; }"
      "    : button { key = \"cancel\"; label = \"Close\"; is_cancel = true; }"
      "  }"
      "}")
    (write-line line file)
  )
)

(defun sr:settings-display-factor (key unit)
  (if (eq key 'plot-scale) 1.0 (sr:unit-factor unit))
)

(defun sr:setting-text (key value unit)
  (sr:format-number (* value (sr:settings-display-factor key unit)))
)

(defun sr:setting-input (key text unit current / value)
  (cond
    ((equal text (sr:setting-text key current unit)) current)
    ((setq value (sr:read-number text)) (/ value (sr:settings-display-factor key unit))))
)

(defun sr:settings-ui-row (item / key value)
  (setq key (car item) value (cdr (assoc key sr:ui-settings)))
  (strcat (cadr item) "\t" (sr:setting-text key value sr:ui-display) "\t"
          (if (equal value (sr:default-m key)) (sr:setting-source key) "changed, not kept"))
)

(defun sr:settings-ui-refresh (index / item pair)
  (set_tile "dimension_units" (strcat "Dimensions in " sr:ui-display ". Plot scale is a ratio (1:N)."))
  (start_list "items")
  (foreach item sr:setting-items (add_list (sr:settings-ui-row item)))
  (end_list)
  (setq sr:ui-index index)
  (set_tile "items" (itoa index))
  (setq pair (assoc (car (nth index sr:setting-items)) sr:ui-settings))
  (set_tile "value" (sr:setting-text (car pair) (cdr pair) sr:ui-display))
  (mode_tile "confirm_geometry" (if (sr:settings-confirm-geometry-p) 0 1))
)

(defun sr:settings-ui-enter (/ key current text)
  (setq key (car (nth sr:ui-index sr:setting-items))
        current (cdr (assoc key sr:ui-settings))
        text (vl-string-trim " " (get_tile "value")))
  (sr:settings-ui-set (sr:setting-input key text sr:ui-display current))
)

(defun sr:settings-ui-set (value / key)
  (setq key (car (nth sr:ui-index sr:setting-items)))
  (if (sr:setting-valid-p key value)
    (progn
      (setq sr:ui-settings (subst (cons key (float value)) (assoc key sr:ui-settings) sr:ui-settings))
      (set_tile "status" "")
      T)
    (progn
      (set_tile "status" (if (caddr (nth sr:ui-index sr:setting-items))
                           "Enter a number of 0 or more." "Enter a number greater than 0."))
      (mode_tile "value" 2)
      nil))
)

(defun sr:settings-ui-select (tile index)
  (if (sr:settings-ui-enter)
    (progn
      (cond
        ((equal tile "display") (setq sr:ui-display (car (nth index sr:units))))
        ((equal tile "geometry")
         (setq sr:ui-geometry (car (nth index sr:units)))
         (set_tile "confirm_geometry" "0"))
        (T (setq sr:ui-index index)))
      (sr:settings-ui-refresh sr:ui-index))
    (set_tile tile
      (cond
        ((equal tile "display") (sr:unit-index sr:ui-display))
        ((equal tile "geometry") (sr:unit-index sr:ui-geometry))
        (T (itoa sr:ui-index)))))
)

;; Pairs in the working set that differ from what BASE returns.
(defun sr:settings-ui-differences (base / pair result)
  (foreach pair sr:ui-settings
    (if (not (equal (cdr pair) (apply base (list (car pair)))))
      (setq result (cons pair result))))
  (reverse result)
)

(defun sr:settings-confirm-geometry-p ()
  (and (entlast) (not (equal sr:ui-geometry (car (sr:read-drawing-units)))))
)

(defun sr:settings-ui-keep (scope / pairs)
  (cond
    ((not (sr:settings-ui-enter)) nil)
    ((equal scope "user")
     (if (setenv "SmartRoad_Units" (vl-prin1-to-string (list sr:ui-geometry sr:ui-display)))
       (progn
         (setq pairs (sr:settings-ui-differences 'sr:builtin-m))
         (if (not (equal pairs (sr:read-user-settings)))
           (sr:write-user-settings pairs))
         (sr:settings-ui-refresh sr:ui-index)
         (set_tile "status" "Saved unit presets and default dimensions for new drawings."))
       (set_tile "status" "Could not save your unit presets.")))
    ((and (sr:settings-confirm-geometry-p) (not (equal (get_tile "confirm_geometry") "1")))
     (set_tile "status" "Confirm the coordinate unit. Existing coordinates will stay unchanged."))
    ((not (sr:write-drawing-units sr:ui-geometry sr:ui-display))
     (set_tile "status" "Could not save the units in this drawing."))
    (T
     (setq pairs (sr:settings-ui-differences 'sr:inherited-m))
     (if (not (equal pairs (sr:read-drawing-settings)))
       (sr:write-drawing-settings pairs))
     (set_tile "confirm_geometry" "0")
     (sr:settings-ui-refresh sr:ui-index)
     (set_tile "status" (strcat "This drawing keeps its units and " (itoa (length pairs)) " dimension override(s)."))))
)

(defun sr:run-settings-dialog (path / sr:ui-index)
  (setq sr:ui-file (open path "w"))
  (if sr:ui-file
    (progn
      (sr:write-settings-dialog sr:ui-file)
      (close sr:ui-file)
      (setq sr:ui-file nil sr:ui-dcl-id (load_dialog path))))
  (if (and sr:ui-dcl-id (> sr:ui-dcl-id 0) (new_dialog "sr_settings" sr:ui-dcl-id))
    (progn
      (sr:unit-popup "display" sr:ui-display nil)
      (sr:unit-popup "geometry" sr:ui-geometry nil)
      (sr:settings-ui-refresh 0)
      (action_tile "display" "(sr:settings-ui-select \"display\" (atoi $value))")
      (action_tile "geometry" "(sr:settings-ui-select \"geometry\" (atoi $value))")
      (action_tile "items" "(sr:settings-ui-select \"items\" (atoi $value))")
      (action_tile "set" "(if (sr:settings-ui-enter) (sr:settings-ui-refresh sr:ui-index))")
      (action_tile "reset"
        "(sr:settings-ui-set (sr:builtin-m (car (nth sr:ui-index sr:setting-items)))) (sr:settings-ui-refresh sr:ui-index)")
      (action_tile "factory"
        "(setq sr:ui-settings (mapcar '(lambda (item) (cons (car item) (sr:builtin-m (car item)))) sr:setting-items)) (sr:settings-ui-refresh sr:ui-index) (set_tile \"status\" \"Built-in values loaded. Keep them in the drawing or save them as your defaults.\")")
      (action_tile "drawing" "(sr:settings-ui-keep \"drawing\")")
      (action_tile "user" "(sr:settings-ui-keep \"user\")")
      (action_tile "cancel" "(done_dialog 0)")
      (start_dialog)
      T)
    'unavailable)
)

(defun sr:print-settings (/ item unit)
  (setq unit (sr:display-unit))
  (princ (strcat "\nSmart Road settings (dimensions in " unit "; plot scale as 1:N):"))
  (foreach item sr:setting-items
    (princ (strcat "\n  " (cadr item) ": "
                   (sr:setting-text (car item) (sr:default-m (car item)) unit)
                   " [" (sr:setting-source (car item)) "]")))
)

(defun sr:settings-command-units (/ display geometry)
  (setq display (sr:unit-keyword "Input and display unit" sr:ui-display)
        geometry (if display
                   (sr:unit-keyword "Drawing coordinate unit"
                     (if (or (sr:read-drawing-units) (not (entlast))) sr:ui-geometry))))
  (if (and geometry display)
    (progn
      (initget "Yes No")
      (if (equal "Yes" (getkword "\nSave these Smart Road units in the DWG? [Yes/No] <No>: "))
        (if (sr:write-drawing-units geometry display)
          (sr:print-settings)
          (princ "\nCould not save the units in this drawing.")))))
)

(defun c:SRSETTINGS (/ path sr:ui-file sr:ui-dcl-id sr:ui-settings sr:ui-geometry sr:ui-display units result)
  (setq units (sr:units-for-drawing) sr:ui-geometry (car units) sr:ui-display (cadr units)
        sr:settings-cache nil
        sr:ui-settings (mapcar '(lambda (item) (cons (car item) (sr:default-m (car item)))) sr:setting-items)
        path (vl-filename-mktemp "smart-road-settings-" nil ".dcl"))
  (setq result (if path (vl-catch-all-apply 'sr:run-settings-dialog (list path)) 'unavailable))
  (if sr:ui-file (close sr:ui-file))
  (if (and sr:ui-dcl-id (> sr:ui-dcl-id 0)) (unload_dialog sr:ui-dcl-id))
  (if (and path (findfile path)) (vl-file-delete path))
  (cond
    ((or (eq result 'unavailable) (vl-catch-all-error-p result))
     (if (vl-catch-all-error-p result)
       (princ (strcat "\nSmart Road settings: " (vl-catch-all-error-message result)))
       (princ "\nThe settings dialog is unavailable."))
     (sr:print-settings)
     (sr:settings-command-units)))
  (princ)
)

;;; Reuse the most recently accepted cross section across selected alignments.

(defun sr:remember-cross-section (section)
  (if (sr:profile-valid-p (car section))
    (vl-catch-all-apply 'setenv
      (list "SmartRoad_QuickProfile" (sr:pack-cross-section (car section) (cadr section)))))
)

(defun sr:active-cross-section (/ section)
  (setq section (vl-catch-all-apply 'sr:unpack-cross-section
                  (list (getenv "SmartRoad_QuickProfile") nil)))
  (if (and section (not (vl-catch-all-error-p section)))
    (if (cadr section) section (list (car section) '("Edges" nil))))
)

(defun sr:current-cross-section ()
  (cond ((sr:active-cross-section)) (T (list (sr:default-profile) '("Edges" nil))))
)

(defun sr:quick-eligible-p (axis / data)
  (setq data (entget axis '("SR-CORRIDOR" "SR-CORRIDOR-EDGE" "SR-ROAD-STYLE" "SR-TRANSIT-ANCHOR" "DROAD_APP" "SR-RAMP")))
  (and (equal "Model" (cdr (assoc 410 data)))
       (member (cdr (assoc 0 data)) '("LINE" "ARC" "LWPOLYLINE"))
       (not (assoc -3 data))
       (not (equal "ROAD-EDGE" (strcase (cdr (assoc 8 data)))))
       (not (sr:junction-layout-p data))
       (sr:writable-p axis)
       (not (vlax-curve-isClosed axis))
       (droad:planar-center-p axis))
)

(defun sr:quick-axes (selection / index axis axes)
  (setq index 0.0)
  (repeat (sslength selection)
    (setq axis (ssname selection index)
          index (1+ index))
    (if (eq T (vl-catch-all-apply 'sr:quick-eligible-p (list axis)))
      (setq axes (cons axis axes))))
  (reverse axes)
)

(defun sr:quick-locked-layer (profile / record)
  (vl-some
    '(lambda (edge)
       (if (and (setq record (tblsearch "LAYER" (cadr edge)))
                (/= 0 (logand 4 (cdr (assoc 70 record)))))
         (cadr edge)))
    (sr:profile-offsets profile))
)

(defun sr:quick-clear-model (axis)
  (or (not (assoc -3 (entget axis '("SR-CORRIDOR"))))
      (entmod (append (entget axis) '((-3 ("SR-CORRIDOR"))))))
)

(defun sr:quick-build (axes profile scheme dimensions)
  (sr:build-roads axes nil profile scheme dimensions)
)

;; Create a sketched source inside the same undo group as its corridor.
(defun sr:build-roads (axes draft profile scheme dimensions)
  (sr:build-road-batch axes draft profile scheme dimensions nil nil)
)

(defun sr:build-road-batch (axes draft profile scheme dimensions lane-tag replaced
                            / *error* sr:new sr:owner sr:previewing doc undo-open writing axis writes item result
                              undo-failed rollback-failed locked paintable draft-layer erased)
  (defun *error* (msg)
    (foreach item erased
      (setq result (vl-catch-all-apply 'entdel (list item)))
      (if (or (not result) (vl-catch-all-error-p result)) (setq rollback-failed T)))
    (foreach item writes
      (setq result (vl-catch-all-apply 'sr:quick-clear-model (list item)))
      (if (or (not result) (vl-catch-all-error-p result)) (setq rollback-failed T)))
    (foreach item sr:new
      (if (entget item)
        (progn
          (setq result (vl-catch-all-apply 'entdel (list item)))
          (if (or (not result) (vl-catch-all-error-p result)) (setq rollback-failed T)))))
    (if undo-open
      (setq undo-failed
        (vl-catch-all-error-p (vl-catch-all-apply 'vla-EndUndoMark (list doc)))))
    (if (and msg (not (wcmatch (strcase msg) "*CANCEL*,*QUIT*,*BREAK*")))
      (princ (strcat "
Smart Road: " msg)))
    (if (or writing undo-open)
      (princ (if (or rollback-failed undo-failed)
               "
Quick Build could not finish cleanup. Use U to undo the batch."
               "
Quick Build stopped. No corridors from this batch were kept.")))
    (princ)
  )
  (setq draft-layer (if draft (getvar "CLAYER")))
  (cond
    ((not (or axes draft)) nil)
    ((/= 0 (logand 2 (getvar "UNDOCTL")))
     (princ "\nSet UNDO Control to All to undo Quick Build as one operation.")
     nil)
    ((not (vl-every 'sr:writable-p replaced))
     (princ "\nUnlock the corridor and its output layers before rebuilding.")
     nil)
    ((setq locked (cond
                    ((sr:quick-locked-layer profile))
                    ((and draft-layer
                          (/= 0 (logand 4 (cdr (assoc 70 (tblsearch "LAYER" draft-layer))))))
                     draft-layer)))
     (princ (strcat "
Unlock layer " locked " before using Quick Build."))
     nil)
    (T
     (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)))
     (setq undo-open (sr:begin-undo doc))
     (setq writing T)
     (if draft (setq axes (list (sr:make-poly (sr:draft-vertices draft) nil draft-layer))))
     (regapp "SR-CORRIDOR")
     (regapp "SR-CORRIDOR-EDGE")
     (foreach axis axes
       (setq sr:owner (cdr (assoc 5 (entget axis))))
       (sr:render axis (list profile nil))
       (if scheme
         (if (setq paintable (sr:paintable-spans axis (list profile nil) sr:owner))
           (sr:style-render axis paintable sr:owner scheme dimensions)
           (progn (princ "\nAppearance needs complete corridor boundaries.") (exit)))))
     (foreach axis axes
       (setq writes (cons axis writes))
       (if (not (sr:save-model axis (list profile nil)))
         (progn
           (princ (strcat "
Could not save the corridor data on alignment "
                          (cdr (assoc 5 (entget axis))) "."))
           (exit))))
     (if lane-tag
       (if (not (and (or (tblsearch "APPID" "SR-LANE") (regapp "SR-LANE"))
                     (entmod (append (entget (car axes)) (list (list -3 lane-tag))))))
         (progn (princ "\nCould not save the lane data.") (exit))))
     (foreach item replaced
       (if (entdel item) (setq erased (cons item erased)) (exit)))
     (if undo-open (vla-EndUndoMark doc))
     T))
)

(defun c:SRQUICK (/ filter selection axes section appearance default-section skipped)
  (if (sr:ready-p)
    (progn
      (setq filter '((0 . "LINE,ARC,LWPOLYLINE") (410 . "Model"))
            selection (ssget "_I" filter))
      (if (not selection)
        (progn
          (princ "\nSelect unbuilt open alignments for Quick Build: ")
          (setq selection (ssget filter))))
      (if selection
        (progn
          (setq axes (sr:quick-axes selection)
                skipped (- (sslength selection) (length axes)))
          (if (> skipped 0)
            (princ (strcat "\nSkipped " (itoa skipped)
              " managed, generated, locked or unsuitable alignments.")))
          (if axes
            (progn
              (setq section (sr:active-cross-section))
              (if (not section)
                (progn
                  (setq section (sr:current-cross-section)
                        default-section T)
                  (princ (strcat "\nUsing the default profile: one " (sr:length-summary (sr:default 'lane-width))
                                 " lane per side."))))
              (setq appearance (cadr section))
              (if (sr:quick-build axes (car section) (sr:selected-style appearance) (sr:selected-marking-dimensions appearance))
                (progn
                  (if default-section (sr:remember-cross-section section))
                  (princ (strcat "\nQuick Build created "
                                 (itoa (length axes)) " corridors.")))))
            (princ "\nNo eligible alignment selected."))))))
  (princ)
)

(defun sr:configure-section (profile appearance / result)
  (setq result (sr:configure-dialog profile appearance))
  (if (eq result 'unavailable) (sr:configure profile appearance) result)
)

(defun sr:configure-profile (profile)
  (sr:configure-section profile nil)
)

(defun sr:configure-current-section (/ section)
  (setq section (sr:current-cross-section))
  (sr:configure-section (car section) (cadr section))
)

(defun c:SRPROFILE (/ section saved)
  (if (and (sr:ensure-units) (setq section (sr:configure-current-section)))
    (progn
      (setq saved (sr:remember-cross-section section))
      (princ (if (and saved (not (vl-catch-all-error-p saved)))
                "\nActive cross section saved."
                "\nCould not save the active cross section."))))
  (princ)
)

(defun sr:station-at-wcs (axis point / projected station)
  (if (and point
           (setq projected (vlax-curve-getClosestPointTo axis point))
           (setq station (vlax-curve-getDistAtPoint axis projected)))
    (max 0.0 (min (sr:length axis) station)))
)

(defun sr:station-at-pick (axis point)
  (if point (sr:station-at-wcs axis (trans point 1 0)))
)

(defun sr:pick-range (axis / first-pick second-pick first last)
  (if (and (setq first-pick (getpoint "\nPick the start of the section on or near the alignment: "))
           (setq second-pick (getpoint first-pick "\nPick the end of the section: "))
           (setq first (sr:station-at-pick axis first-pick))
           (setq last (sr:station-at-pick axis second-pick)))
    (if (> (abs (- first last)) (sr:tol 1e-6))
      (list (min first last) (max first last))
      (progn (princ "\nPick two points at different distances along the alignment.") nil)))
)

(defun sr:section-profile (profile / kind side band)
  (initget "Bus Walkway Parking Cycle Profile")
  (setq kind (getkword "\nSection [Bus/Walkway/Parking/Cycle/Profile] <Profile>: "))
  (if (or (not kind) (equal kind "Profile"))
    (sr:configure-profile profile)
    (progn
      (initget "Left Right")
      (setq side (getkword "\nAdd to [Left/Right] <Right>: ")
            band (assoc kind sr:bands)
            band (list (list kind (sr:number "Band width" (* (sr:unit-scale) (cadr band)) nil)))
            profile (if (equal side "Left")
                      (list (append (car profile) band) (cadr profile))
                      (list (car profile) (append (cadr profile) band))))
      (if (sr:profile-valid-p profile)
        profile
        (progn (princ "\nA side can have up to 16 bands. Edit the full profile to replace a band.") nil))))
)

(defun sr:confirm-spans (axis spans / *error* sr:previewing answer)
  (defun *error* (msg)
    (redraw)
    (if (and msg (not (wcmatch (strcase msg) "*CANCEL*,*QUIT*,*BREAK*")))
      (princ (strcat "\nSmart Road preview: " msg)))
    (princ))
  (setq sr:previewing T)
  (sr:render-spans axis spans)
  (initget "Build Cancel")
  (setq answer (getkword "\nSection preview [Build/Cancel] <Build>: "))
  (redraw)
  (not (equal answer "Cancel"))
)

(defun sr:replace-section (axis before after / old-plan new-plan delta owner edges groups remove add span old)
  (setq old-plan (sr:spans axis before)
        new-plan (sr:spans axis after)
        delta (sr:span-delta old-plan new-plan))
  (if (or (car delta) (cadr delta))
    (progn
      (setq owner (cdr (assoc 5 (entget axis)))
            edges (sr:old-edges owner)
            groups (sr:span-inventory axis old-plan edges))
      (if groups
        (progn
          (setq add (cadr delta))
          (foreach span (car delta)
            (setq remove (append (cdr (assoc span groups)) remove))))
        (progn
          (princ "\nThis corridor needs a full rebuild before later edits can keep unchanged spans.")
          (setq add new-plan remove edges)))
      (if (and (sr:confirm-spans axis add) (sr:apply-spans axis after add remove))
        (princ "\nSection updated.")))
    (princ "\nThe selected section already has this geometry."))
  (princ)
)

(defun sr:keep-section-sides (sections range / section result)
  (foreach section sections
    (cond
      ((or (<= (cadr section) (car range)) (>= (car section) (cadr range)))
       (setq result (cons section result)))
      (T
       (if (< (car section) (car range))
         (setq result (cons (list (car section) (car range) (caddr section) (cadddr section)) result)))
       (if (> (cadr section) (cadr range))
         (setq result (cons (list (cadr range) (cadr section) (caddr section) (cadddr section)) result))))))
  (reverse result)
)

(defun c:SRSECTION (/ axis model range regions overlapping prior profile taper updated choice retained)
  (if (and (sr:ready-p) (setq axis (sr:pick-corridor)))
    (progn
      (setq model (sr:model axis))
      (cond
        ((not (sr:model-valid-p model))
         (princ "\nSelect the reference alignment of an existing Smart Road corridor."))
        ((setq range (sr:pick-range axis))
         (setq regions (cadr model)
               overlapping (vl-remove-if-not
                 '(lambda (section)
                    (and (< (car section) (cadr range)) (< (car range) (cadr section))))
                 regions))
         (cond
           ((cdr overlapping)
            (princ "\nThe picked range overlaps several sections. Edit them one at a time."))
           ((and overlapping
                 (progn
                   (initget "Keep Replace Cancel")
                   (setq choice (getkword "\nKeep outside stations or replace the whole override [Keep/Replace/Cancel] <Cancel>: "))
                   (not (member choice '("Keep" "Replace")))))
            (princ "\nExisting section kept."))
           (T
            (setq prior (car overlapping)
                  retained (cond ((equal choice "Keep") (sr:keep-section-sides regions range))
                                 (prior (vl-remove prior regions))
                                 (T regions)))
            (if (equal choice "Keep")
              (princ "\nOutside stations are kept; taper lengths are limited by each remaining section."))
            (if (setq profile (sr:section-profile (if prior (caddr prior) (car model))))
              (progn
                (setq taper (sr:number "Transition length at each end" (if prior (cadddr prior) (sr:default 'section-taper)) T)
                      updated (vl-sort
                                (cons (append range (list profile taper))
                                      retained)
                                '(lambda (a b) (< (car a) (car b)))))
                (sr:replace-section axis model (list (car model) updated))))))))))
  (princ)
)

;; Connect two existing road edges at one junction corner.
(defun srj:dot (a b)
  (apply '+ (mapcar '* a b))
)

(defun srj:scaled (vector factor)
  (mapcar '(lambda (value) (* value factor)) vector)
)

(defun srj:cross (a b)
  (- (* (car a) (cadr b)) (* (cadr a) (car b)))
)

(defun srj:intersection (a b c d / u v denom)
  (setq u (mapcar '- b a)
        v (mapcar '- d c)
        denom (srj:cross u v))
  (if (> (abs denom) (* 1e-10 (distance a b) (distance c d)))
    (mapcar '+ a (srj:scaled u (/ (srj:cross (mapcar '- c a) v) denom))))
)

(defun srj:closest-segment (points pick / previous next delta len2 ratio closest gap best index tolerance)
  (setq index 0 previous (car points) tolerance (sr:area-tol 1e-12))
  (foreach next (cdr points)
    (setq delta (mapcar '- next previous)
          len2 (srj:dot delta delta))
    (if (> len2 tolerance)
      (progn
        (setq ratio (max 0.0 (min 1.0 (/ (srj:dot (mapcar '- pick previous) delta) len2)))
              closest (mapcar '+ previous (srj:scaled delta ratio))
              gap (distance pick closest))
        (if (or (null best) (< gap (car best)))
          (setq best (list gap index previous next closest)))))
    (setq previous next index (1+ index)))
  (cdr best)
)

(defun srj:straight-poly-p (data)
  (and (= 0 (logand 1 (cdr (assoc 70 data))))
       (vl-every
         '(lambda (value)
            (or (not (member (car value) '(40 41 42 43)))
                (= 0.0 (cdr value))))
         data))
)

(defun srj:points (data / elevation points value)
  (if (equal (cdr (assoc 0 data)) "LINE")
    (list (cdr (assoc 10 data)) (cdr (assoc 11 data)))
    (progn
      (setq elevation (cdr (assoc 38 data)))
      (foreach value data
        (if (= 10 (car value))
          (setq points (cons (list (cadr value) (caddr value) (if elevation elevation 0.0))
                             points))))
      (reverse points)))
)

(defun srj:edge-at-hit (hit / entity data type application managed points segment)
  (setq entity (car hit)
        data (entget entity '("*"))
        type (cdr (assoc 0 data))
        application (cdr (assoc -3 data))
        managed (cdr (assoc "SR-CORRIDOR-EDGE" application)))
  (cond
    ((not (equal (cdr (assoc 410 data)) "Model"))
     (princ "\nSelect an edge in Model Space.") nil)
    ((or (assoc "SR-CORRIDOR" application) (assoc "DROAD_APP" application) (assoc "SR-ROAD-STYLE" application) (assoc "SR-TRANSIT-ANCHOR" application))
     (princ "\nThe selected object is a source alignment. Select a boundary edge.") nil)
    ((or (assoc "SR-TEE-JUNCTION" application) (and managed (srj:tee-record (handent (cdr (assoc 1005 managed))))))
     (princ "\nUse Junction Layout > Rebuild or Clear for this junction.") nil)
    ((or (assoc "SR-RAMP" application)
          (srj:ramp-links (cdr (assoc 1005 managed))))
     (princ "\nUse Junction Layout > RampClear before trimming an edge linked to a ramp.") nil)
    ((not (sr:writable-p entity))
     (princ "\nUnlock this road-edge layer before connecting.") nil)
    ((and (equal type "ARC") (droad:planar-center-p entity))
     (list entity data nil (vlax-curve-getClosestPointTo entity (trans (cadr hit) 1 0))
           managed))
    ((and (or (equal type "LINE")
              (and (equal type "LWPOLYLINE") (srj:straight-poly-p data)))
          (droad:planar-center-p entity)
          (setq points (srj:points data))
          (setq segment (srj:closest-segment points (trans (cadr hit) 1 0))))
     (list entity data points segment managed))
    (T
     (princ "\nUse a horizontal LINE, ARC or open straight zero-width lightweight polyline.")
     nil))
)

(defun srj:pick-edge (prompt / hit edge)
  (while (and (not edge) (setq hit (entsel prompt)))
    (setq edge (srj:edge-at-hit hit)))
  edge
)

(defun srj:side (points segment corner / index first second pick ray station side length)
  (setq index (car segment)
        first (cadr segment)
        second (caddr segment)
        pick (cadddr segment)
        ray (droad:unit-vec (mapcar '- second first))
        station (srj:dot (mapcar '- corner first) ray)
        length (distance first second)
        side (- (srj:dot (mapcar '- pick first) ray) station))
  (cond
    ((<= (abs side) (sr:tol 1e-6)) nil)
    ((< side 0.0)
     (if (or (<= station (+ length (sr:tol 1e-6))) (= index (- (length points) 2)))
       (list index T (srj:scaled ray -1.0) station (max 0.0 (- station length)))))
    ((or (>= station (- (sr:tol 1e-6))) (= index 0))
     (list index nil ray (- length station) (max 0.0 (- station)))))
)

(defun srj:prefix (items count / result)
  (repeat count
    (setq result (cons (car items) result) items (cdr items)))
  (reverse result)
)

(defun srj:trimmed-points (points side endpoint / retained)
  (if (cadr side)
    (progn
      (setq retained (srj:prefix points (1+ (car side))))
      (if (equal endpoint (nth (1- (length retained)) retained) (sr:tol 1e-6))
        retained
        (append retained (list endpoint))))
    (progn
      (setq retained (sr:drop (1+ (car side)) points))
      (if (equal endpoint (car retained) (sr:tol 1e-6))
        retained
        (cons endpoint retained))))
)

(defun srj:fillet (corner u v radius / dot sine tangent first second center a b)
  (setq dot (srj:dot u v))
  (if (and (> radius 0.0) (< (abs dot) 0.999999999))
    (progn
      (setq sine (sqrt (- 1.0 (* dot dot)))
            tangent (* radius (/ (+ 1.0 dot) sine))
            first (mapcar '+ corner (srj:scaled u tangent))
            second (mapcar '+ corner (srj:scaled v tangent))
            center (mapcar '+ corner (srj:scaled (mapcar '+ u v) (/ radius sine)))
            a (droad:wcs-angle center first)
            b (droad:wcs-angle center second))
      (if (> (droad:ccw-diff a b) pi)
        (list first second center b a)
        (list first second center a b))))
)

(defun srj:radius (first-side second-side / dot maximum radius)
  (setq dot (srj:dot (caddr first-side) (caddr second-side)))
  (if (< (abs dot) 0.999999999)
    (progn
      (setq maximum (* (min (cadddr first-side) (cadddr second-side))
                       (sqrt (/ (- 1.0 dot) (+ 1.0 dot))))
            radius (sr:number "Corner radius, 0 for square" 0.0 T))
      (while (and (> radius 0.0) (>= radius (- maximum (sr:tol 1e-6))))
        (princ (strcat "\nUse a smaller radius than " (sr:length-summary maximum) " for these segments."))
        (setq radius (sr:number "Corner radius, 0 for square" 0.0 T)))
      radius)
    0.0)
)

(defun srj:arc-edge-p (edge)
  (equal "ARC" (cdr (assoc 0 (cadr edge))))
)

(defun srj:pick-point (edge)
  (if (srj:arc-edge-p edge) (nth 3 edge) (cadddr (nth 3 edge)))
)

(defun srj:on-picked-segment (edge corner / segment p q direction along offset tolerance)
  (if (srj:arc-edge-p edge) T
    (progn
      (setq segment (nth 3 edge) p (cadr segment) q (caddr segment)
            direction (droad:unit-vec (mapcar '- q p))
            offset (mapcar '- corner p) along (srj:dot direction offset)
            tolerance (sr:tol 1e-6))
      (and (<= (- tolerance) along (+ (distance p q) tolerance))
           (<= (abs (srj:cross direction offset)) tolerance))))
)

(defun srj:curve-trim (edge corner / axis at pick lo hi)
  (if (srj:arc-edge-p edge)
    (progn
      (setq axis (car edge) at (vlax-curve-getDistAtPoint axis (vlax-curve-getClosestPointTo axis corner))
            pick (vlax-curve-getDistAtPoint axis (nth 3 edge)))
      (if (and at pick (> (abs (- pick at)) (sr:tol 1e-6)))
        (progn
          (setq lo (if (< pick at) 0.0 at) hi (if (< pick at) at (sr:length axis)))
          (if (> (- hi lo) (sr:tol 1e-6))
            (mapcar '(lambda (station) (vlax-curve-getPointAtDist axis station))
                    (sr:stations axis lo hi))))))
    (if (setq at (srj:side (caddr edge) (nth 3 edge) corner))
      (srj:trimmed-points (caddr edge) at corner)))
)

;; Return the shared point, 'overlap, or nil for two bounded XY segments.
(defun srj:segment-contact (a b c d tolerance / ab cd ac ab-length cd-length divisor
                                                   low high first second reach-a reach-b)
  (setq ab (mapcar '- b a) cd (mapcar '- d c) ac (mapcar '- c a)
        ab-length (distance a b) cd-length (distance c d)
        reach-a (* tolerance ab-length) reach-b (* tolerance cd-length)
        divisor (srj:cross ab cd))
  (cond
    ((or (and (<= (abs (srj:cross ab ac)) reach-a)
              (<= (abs (srj:cross ab (mapcar '- d a))) reach-a))
         (and (<= (abs (srj:cross cd (mapcar '- a c))) reach-b)
              (<= (abs (srj:cross cd (mapcar '- b c))) reach-b)))
     (setq first (/ (srj:dot ab ac) ab-length)
           second (/ (srj:dot ab (mapcar '- d a)) ab-length)
           low (max 0.0 (min first second)) high (min ab-length (max first second)))
     (cond
       ((> (- high low) tolerance) 'overlap)
       ((>= high (- low tolerance))
        (mapcar '+ a (srj:scaled ab (/ (min ab-length (* 0.5 (+ high low))) ab-length))))))
    ((> (abs divisor) (* 1e-15 ab-length cd-length))
     (setq first (/ (srj:cross ac cd) divisor)
           second (/ (srj:cross ac ab) divisor)
           reach-a (/ tolerance ab-length) reach-b (/ tolerance cd-length))
     (if (and (<= (- reach-a) first (+ 1.0 reach-a))
              (<= (- reach-b) second (+ 1.0 reach-b)))
       (mapcar '+ a (srj:scaled ab first)))))
)

(defun srj:connection-xy (point)
  (list (car point) (cadr point) 0.0)
)

(defun srj:connection-path (points tolerance / point result)
  (foreach point points
    (setq point (srj:connection-xy point))
    (if (or (null result) (> (distance point (car result)) tolerance))
      (setq result (cons point result))))
  (reverse result)
)

;; Segment records are sorted by the dominant coordinate's lower bound.
;; Each has a unique ID so VL-SORT does not drop coincident segments.
(defun srj:connection-segments (paths / all x-span y-span axis other path path-id serial a b low high segments)
  (setq all (apply 'append paths)
        x-span (- (apply 'max (mapcar 'car all)) (apply 'min (mapcar 'car all)))
        y-span (- (apply 'max (mapcar 'cadr all)) (apply 'min (mapcar 'cadr all)))
        axis (if (>= x-span y-span) 0 1)
        other (- 1 axis) path-id 0 serial 0)
  (foreach path paths
    (setq a (car path))
    (foreach b (cdr path)
      (setq low (list (min (nth axis a) (nth axis b)) (min (nth other a) (nth other b)))
            high (list (max (nth axis a) (nth axis b)) (max (nth other a) (nth other b)))
            segments (cons (list low high path-id serial (list a b)) segments)
            a b serial (1+ serial)))
    (setq path-id (1+ path-id)))
  (vl-sort segments '(lambda (a b)
    (if (= (caar a) (caar b)) (< (cadddr a) (cadddr b)) (< (caar a) (caar b)))))
)

(defun srj:connection-end-p (point path tolerance)
  (or (<= (distance point (car path)) tolerance)
      (<= (distance point (last path)) tolerance))
)

(defun srj:connection-pair-ok-p (a b seams tolerance / first second ends-a ends-b allowed contact)
  (setq first (caddr a) second (caddr b) ends-a (nth 4 a) ends-b (nth 4 b)
        contact (srj:segment-contact (car ends-a) (cadr ends-a) (car ends-b) (cadr ends-b) tolerance))
  (cond
    ((null contact) T)
    ((eq contact 'overlap) nil)
    ((= first second)
     (and (= (abs (- (cadddr a) (cadddr b))) 1)
          (srj:connection-end-p contact ends-a tolerance)
          (srj:connection-end-p contact ends-b tolerance)))
    ((setq allowed (cdr (assoc (list (min first second) (max first second)) seams)))
     (and (<= (distance contact allowed) tolerance)
          (srj:connection-end-p allowed ends-a tolerance)
          (srj:connection-end-p allowed ends-b tolerance))))
)

(defun srj:connection-valid-p (first-points second-points fillet corner / tolerance first second arc
                                                                        seam-a seam-b seams segments cursor a b valid)
  (setq tolerance (sr:tol 1e-6)
        first (srj:connection-path first-points tolerance)
        second (srj:connection-path second-points tolerance)
        seam-a (srj:connection-xy (if fillet (car fillet) corner))
        seam-b (srj:connection-xy (if fillet (cadr fillet) corner))
        arc (if fillet (srj:connection-path (srj:arc-points fillet) tolerance)))
  (if (and (cdr first) (cdr second)
           (srj:connection-end-p seam-a first tolerance)
           (srj:connection-end-p seam-b second tolerance)
           (or (null fillet)
               (and (cdr arc)
                    (srj:connection-end-p seam-a arc tolerance)
                    (srj:connection-end-p seam-b arc tolerance))))
    (progn
      (setq seams (if fillet (list (cons '(0 2) seam-a) (cons '(1 2) seam-b))
                             (list (cons '(0 1) seam-a)))
            segments (srj:connection-segments (if fillet (list first second arc) (list first second)))
            valid T)
      (while (and segments valid)
        (setq a (car segments) cursor (cdr segments))
        (while (and cursor valid (<= (caaar cursor) (+ (caadr a) tolerance)))
          (setq b (car cursor))
          (if (and (<= (cadar a) (+ (cadadr b) tolerance))
                   (<= (cadar b) (+ (cadadr a) tolerance)))
            (setq valid (srj:connection-pair-ok-p a b seams tolerance)))
          (setq cursor (cdr cursor)))
        (setq segments (cdr segments)))
      valid))
)

(defun srj:curve-plan (first second / coords pt rank best plan p q)
  (setq coords (vlax-invoke (vlax-ename->vla-object (car first)) 'IntersectWith
                            (vlax-ename->vla-object (car second)) 0))
  (while coords
    (setq pt (list (car coords) (cadr coords) (caddr coords)) coords (cdddr coords)
          rank (+ (distance pt (srj:pick-point first)) (distance pt (srj:pick-point second))))
    (if (and (or (null best) (< rank best))
             (srj:on-picked-segment first pt) (srj:on-picked-segment second pt)
             (cdr (setq p (srj:curve-trim first pt)))
             (cdr (setq q (srj:curve-trim second pt)))
             (srj:connection-valid-p p q nil pt))
      (setq best rank plan (list p q nil pt 0.0 0.0))))
  (if plan plan
    (progn (princ "\nPick intersecting edges on the portions to retain.") nil))
)

(defun srj:plan (first second / a b corner first-side second-side managed radius fillet p q)
  (setq a (nth 3 first) b (nth 3 second)
        managed (or (nth 4 first) (nth 4 second)))
  (cond
    ((eq (car first) (car second))
     (princ "\nPick two different road edges.") nil)
    ((or (srj:arc-edge-p first) (srj:arc-edge-p second)) (srj:curve-plan first second))
    ((not (equal (caddr (cadr a)) (caddr (cadr b)) (sr:tol 1e-8)))
     (princ "\nBoth edges must be at the same elevation.") nil)
    ((not (setq corner (srj:intersection (cadr a) (caddr a) (cadr b) (caddr b))))
     (princ "\nThe picked straight segments are parallel or collinear.") nil)
    ((not (and (setq first-side (srj:side (caddr first) a corner))
               (setq second-side (srj:side (caddr second) b corner))))
     (princ "\nPick a segment that reaches the corner, on the side you want to keep.") nil)
    (T
     (if managed
       (princ "\nManaged corridor edge: square trim. Rebuilding the affected span replaces the trim.")
       (if (> (setq radius (srj:radius first-side second-side)) 0.0)
         (setq fillet (srj:fillet corner (caddr first-side) (caddr second-side) radius))))
     (setq p (srj:trimmed-points (caddr first) first-side (if fillet (car fillet) corner))
           q (srj:trimmed-points (caddr second) second-side (if fillet (cadr fillet) corner)))
     (cond
       ((not (and (cdr p) (cdr q)))
        (princ "\nThe proposed connection would remove an entire edge.") nil)
       ((not (srj:connection-valid-p p q fillet corner))
        (princ "\nThe proposed connection crosses or overlaps a retained edge.") nil)
       (T (list p q fillet corner (nth 4 first-side) (nth 4 second-side))))))
)

(defun srj:vertex-ids (data / pair point ids)
  (foreach pair data
    (cond
      ((= 10 (car pair)) (setq point (cdr pair)))
      ((and point (= 91 (car pair))) (setq ids (cons (cons point (cdr pair)) ids)))))
  ids
)

(defun srj:poly-data (data points / value output inserted point coordinate vertices ids)
  (setq ids (srj:vertex-ids data))
  (foreach point points
    (setq coordinate (list (car point) (cadr point))
          vertices (cons (cons 10 coordinate) vertices))
    (if (setq value (assoc coordinate ids))
      (setq vertices (cons (cons 91 (cdr value)) vertices))))
  (foreach value data
    (cond
      ((= 90 (car value)) (setq output (cons (cons 90 (length points)) output)))
      ((= 10 (car value))
       (if (not inserted)
         (setq inserted T output (append vertices output))))
      ((not (member (car value) '(40 41 42 91)))
       (setq output (cons value output)))))
  (reverse output)
)

(defun srj:put-marker (data entry / applications)
  (setq applications (assoc -3 data))
  (if applications
    (subst (append applications (list entry)) applications data)
    (append data (list (list -3 entry))))
)

(defun srj:read-ranges (marker extent / values ranges)
  (if (equal (cdr (assoc 1070 marker)) 2)
    (progn
      (setq values (sr:extent marker))
      (while (cadr values)
        (setq ranges (cons (list (car values) (cadr values)) ranges) values (cddr values)))
      ranges)
    ;; Older drawings only record that the full span was edited.
    (list extent))
)

(defun srj:mark (data ranges signature / applications marker entry)
  (setq applications (cdr (assoc -3 data))
        marker (assoc "SR-JUNCTION-EDIT" applications)
        entry (append (list "SR-JUNCTION-EDIT" '(1070 . 2) (cons 1000 signature))
                 (if ranges
                   (apply 'append
                     (mapcar '(lambda (range)
                       (list (cons 1040 (float (car range))) (cons 1040 (float (cadr range))))) ranges)))))
  (if marker
    (subst (cons -3 (subst entry marker applications)) (assoc -3 data) data)
    (srj:put-marker data entry))
)

;; Replace only the cuts on the ends that moved. An unchanged offset
;; endpoint can project away from its old station at a bend, so keep its tag.
(defun srj:replace-trim-ranges (extent prior low high / start finish range result tolerance)
  (setq start (car extent) finish (cadr extent) tolerance (sr:tol 1e-6))
  (foreach range prior
    (if (and (not (and low (<= (car range) (+ start tolerance))))
             (not (and high (>= (cadr range) (- finish tolerance)))))
      (setq result (cons range result))))
  (if (and low (> (min low finish) (+ start tolerance)))
    (setq result (cons (list start (min low finish)) result)))
  (if (and high (< (max high start) (- finish tolerance)))
    (setq result (cons (list (max high start) finish) result)))
  (sr:merge-ranges result)
)

(defun srj:edge-trim-ranges (edge points / source extent prior ranges start-point end-point
                                       start-changed end-changed start-station end-station reverse-order low high)
  (if (and (nth 4 edge) (= 2 (length (setq extent (sr:extent (nth 4 edge))))))
    (progn
      (setq prior (assoc "SR-JUNCTION-EDIT" (cdr (assoc -3 (cadr edge))))
            ranges (if prior (srj:read-ranges (cdr prior) extent))
            source (handent (cdr (assoc 1005 (nth 4 edge))))
            start-point (if (srj:arc-edge-p edge) (vlax-curve-getStartPoint (car edge)) (car (caddr edge)))
            end-point (if (srj:arc-edge-p edge) (vlax-curve-getEndPoint (car edge)) (last (caddr edge)))
            start-changed (not (equal start-point (car points) (sr:tol 1e-6)))
            end-changed (not (equal end-point (last points) (sr:tol 1e-6))))
      (cond
        ((or (not source) (member extent ranges)) (list extent))
        ((not (or start-changed end-changed)) ranges)
        ((and (setq start-station (sr:station-at-wcs source start-point)
                    end-station (sr:station-at-wcs source end-point))
              start-station (not (equal start-station end-station (sr:tol 1e-6))))
         (setq reverse-order (> start-station end-station))
         (if start-changed (setq start-station (sr:station-at-wcs source (car points))))
         (if end-changed (setq end-station (sr:station-at-wcs source (last points))))
         (if (and start-station end-station
                  (if reverse-order (> start-station end-station) (< start-station end-station)))
           (progn
             (setq low (if reverse-order (if end-changed end-station) (if start-changed start-station))
                   high (if reverse-order (if start-changed start-station) (if end-changed end-station)))
             (srj:replace-trim-ranges extent ranges low high))
           (list extent)))
        (T (list extent)))))
)

(defun srj:restore-edge (edge / data)
  (setq data (cadr edge))
  (if (and (nth 4 edge) (not (assoc "SR-JUNCTION-EDIT" (cdr (assoc -3 data)))))
    (setq data (srj:put-marker data (list "SR-JUNCTION-EDIT"))))
  (entmod data)
  (entupd (car edge))
)

(defun srj:modified-edge (edge points / data)
  (setq data (cadr edge))
  (cond
    ((srj:arc-edge-p edge)
     (setq data (subst (cons 50 (droad:wcs-angle (cdr (assoc 10 data)) (car points))) (assoc 50 data) data)
           data (subst (cons 51 (droad:wcs-angle (cdr (assoc 10 data)) (last points))) (assoc 51 data) data)))
    ((equal (cdr (assoc 0 data)) "LINE")
    (setq data (subst (cons 11 (cadr points)) (assoc 11 data)
                 (subst (cons 10 (car points)) (assoc 10 data) data))))
    (T (setq data (srj:poly-data data points))))
  data
)

;; A reversed straight boundary is the same geometry. A real MOVE,
;; STRETCH or width/bulge edit must make the saved trim invalid.
(defun srj:trim-signature (entity / data kind points first final)
  (setq data (entget entity) kind (cdr (assoc 0 data)))
  (if (and (or (equal kind "LINE")
               (and (equal kind "LWPOLYLINE") (srj:straight-poly-p data)))
           (droad:planar-center-p entity))
    (progn
      (setq points (srj:points data) first (car points) final (last points))
      (if (or (> (car first) (car final))
              (and (= (car first) (car final)) (> (cadr first) (cadr final))))
        (setq points (reverse points)))
      (sr:geometry-signature (cons (assoc 0 data) (mapcar '(lambda (point) (cons 10 point)) points))))
    (sr:geometry-signature data))
)

(defun srj:save-edge-trim (edge ranges / entity)
  (setq entity (car edge))
  (entmod (srj:mark (entget entity '("*")) ranges (srj:trim-signature entity)))
)

(defun srj:draw-preview (points)
  (while (cdr points)
    (grdraw (trans (car points) 0 1) (trans (cadr points) 0 1) 3)
    (setq points (cdr points)))
)

(defun srj:arc-points (fillet / center radius start sweep index theta points)
  (setq center (caddr fillet)
        radius (distance center (car fillet))
        start (cadddr fillet)
        sweep (droad:ccw-diff start (nth 4 fillet))
        index 0)
  (repeat 19
    (setq theta (+ start (* sweep (/ index 18.0)))
          points (cons (mapcar '+ center (list (* radius (cos theta)) (* radius (sin theta)) 0.0))
                       points)
          index (1+ index)))
  (reverse points)
)

(defun srj:preview (plan / corner height size)
  (if (> (nth 4 plan) (sr:tol 1e-6))
    (princ (strcat "\nThe corner is " (sr:length-summary (nth 4 plan)) " beyond the first edge.")))
  (if (> (nth 5 plan) (sr:tol 1e-6))
    (princ (strcat "\nThe corner is " (sr:length-summary (nth 5 plan)) " beyond the second edge.")))
  (srj:draw-preview (car plan))
  (srj:draw-preview (cadr plan))
  (if (caddr plan) (srj:draw-preview (srj:arc-points (caddr plan))))
  (setq corner (trans (cadddr plan) 0 1)
        height (getvar "VIEWSIZE")
        size (* 0.008 height))
  (grdraw (mapcar '- corner (list size 0.0 0.0))
          (mapcar '+ corner (list size 0.0 0.0)) 2)
  (grdraw (mapcar '- corner (list 0.0 size 0.0))
          (mapcar '+ corner (list 0.0 size 0.0)) 2)
)

(defun sr:extent (data)
  (mapcar 'cdr (vl-remove-if-not '(lambda (item) (= (car item) 1040)) data))
)

(defun srj:owner-extents (owner first second / tag ranges)
  (foreach tag (list (nth 4 first) (nth 4 second))
    (if (and tag (equal owner (cdr (assoc 1005 tag))))
      (setq ranges (cons (sr:extent tag) ranges))))
  ranges
)

;; A dashed marking can span multiple sections. Include every overlapping
;; appearance extent to repaint what was removed without leaving duplicates.
(defun srj:affected-appearance (owner extents / all entity extent pending deferred changed record covered result)
  (setq all (sr:style-owned owner))
  (foreach entity all
    (setq extent (sr:extent (cdadr (assoc -3 (entget entity '("SR-ROAD-STYLE"))))))
    (if (cadr extent)
      (setq pending (cons (list entity (car extent) (cadr extent)) pending))
      (setq extents (list nil))))
  (if (member nil extents)
    (list extents all (car all))
    (progn
      (setq changed T extents (sr:merge-ranges extents))
      (while (and changed pending)
        (setq changed nil deferred nil)
        (foreach record pending
          (setq extent (cdr record))
          (if (setq covered (vl-some '(lambda (range) (if (sr:ranges-overlap-p range extent) range)) extents))
            (progn
              (setq result (cons (car record) result))
              (if (or (< (car extent) (car covered)) (> (cadr extent) (cadr covered)))
                (setq extents (sr:merge-ranges (cons extent extents)) changed T)))
            (setq deferred (cons record deferred))))
        (setq pending deferred))
      (list extents result (car all))))
)

;; Returns T when the affected spans were repainted, or were checked and need no paint.
(defun srj:repaint-owner (owner extents appearance / axis model paintable spans entity scheme)
  (if (and appearance (setq axis (handent owner)) (sr:model-valid-p (setq model (sr:model axis))))
    (progn
      (setq entity (car appearance) scheme (sr:style-scheme entity)
            paintable (sr:paintable-plan axis model owner)
            spans (cdr paintable))
      (if (and spans (not (member nil extents)))
        (setq spans (vl-remove-if-not
          '(lambda (span) (vl-some '(lambda (range) (sr:ranges-overlap-p range span)) extents))
          spans)))
      (cond
        ((not (and scheme paintable)) nil)
        (spans (sr:style-render axis spans owner scheme (sr:style-dimensions entity)) T)
        (T T))))
)

(defun srj:paint-intact-p (owner appearance / axis model)
  (or (null appearance)
      (and (setq axis (handent owner))
           (sr:model-valid-p (setq model (sr:model axis)))
           (sr:paintable-spans axis model owner)))
)

(defun srj:apply (first second plan ranges-a ranges-b / *error* doc undo first-changed second-changed
                  arc fillet appearance erased entity owner-a owner-b sr:new extents-a extents-b old-a old-b
                  repaint-a repaint-b style-a style-b repainted)
  (defun *error* (msg)
    (if arc (entdel arc))
    (foreach entity sr:new (if (entget entity) (entdel entity)))
    (foreach entity erased (if (not (entget entity)) (entdel entity)))
    (if first-changed (srj:restore-edge first))
    (if second-changed (srj:restore-edge second))
    (if undo (vla-EndUndoMark doc))
    (if (and msg (not (wcmatch (strcase msg) "*CANCEL*,*QUIT*,*BREAK*")))
      (princ (strcat "\nSmart Road: " msg)))
    (princ))
  (setq owner-a (cdr (assoc 1005 (nth 4 first)))
        owner-b (cdr (assoc 1005 (nth 4 second))))
  (if owner-a
    (setq repaint-a (srj:affected-appearance owner-a (srj:owner-extents owner-a first second))
          extents-a (car repaint-a) old-a (cadr repaint-a)
          style-a (if old-a old-a (if (caddr repaint-a) (list (caddr repaint-a))))))
  (if (and owner-b (not (equal owner-a owner-b)))
    (setq repaint-b (srj:affected-appearance owner-b (srj:owner-extents owner-b first second))
          extents-b (car repaint-b) old-b (cadr repaint-b)
          style-b (if old-b old-b (if (caddr repaint-b) (list (caddr repaint-b))))))
  (setq appearance (append old-a old-b))
  (if (not (vl-every 'sr:writable-p appearance))
    (progn (princ "\nUnlock the road fill and marking layers first.") (exit)))
  (if (not (and (srj:paint-intact-p owner-a style-a) (srj:paint-intact-p owner-b style-b)))
    (progn (princ "\nRebuild or repair the corridor boundaries before connecting these painted roads.") (exit)))
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)))
  (setq undo (sr:begin-undo doc))
  (if (or (nth 4 first) (nth 4 second))
    (if (and (not (tblsearch "APPID" "SR-JUNCTION-EDIT")) (not (regapp "SR-JUNCTION-EDIT")))
      (progn (princ "\nUnable to register the corridor junction marker.") (exit))))
  (if (not (setq first-changed (entmod (srj:modified-edge first (car plan)))))
    (progn (princ "\nCould not modify the first edge.") (exit)))
  (if (not (setq second-changed (entmod (srj:modified-edge second (cadr plan)))))
    (progn (princ "\nCould not modify the second edge.") (exit)))
  (if (and (nth 4 first) (not (srj:save-edge-trim first ranges-a)))
    (progn (princ "\nCould not save the first edge's trim information.") (exit)))
  (if (and (nth 4 second) (not (srj:save-edge-trim second ranges-b)))
    (progn (princ "\nCould not save the second edge's trim information.") (exit)))
  (if (setq fillet (caddr plan))
    (if (entmake (list '(0 . "ARC") '(100 . "AcDbEntity") (assoc 8 (cadr first))
                       '(100 . "AcDbCircle") (cons 10 (caddr fillet))
                       (cons 40 (distance (caddr fillet) (car fillet)))
                       '(100 . "AcDbArc") (cons 50 (cadddr fillet)) (cons 51 (nth 4 fillet))))
      (setq arc (entlast))
      (progn (princ "\nCould not create the corner arc.") (exit))))
  ;; Repaint both owners even when the first one fails.
  (setq repainted (or (null style-a) (srj:repaint-owner owner-a extents-a style-a)))
  (if (and style-b (not (srj:repaint-owner owner-b extents-b style-b)))
    (setq repainted nil))
  (if (not repainted)
    (progn (princ "\nCould not validate the new paint boundaries. The connection was cancelled.") (exit)))
  (foreach entity appearance
    (if (entdel entity) (setq erased (cons entity erased)) (exit)))
  (if undo (vla-EndUndoMark doc))
  (setq undo nil first-changed nil second-changed nil arc nil erased nil)
  (if (or style-a style-b) (princ "\nRefreshed appearance around the trimmed corner."))
  (entupd (car first))
  (entupd (car second))
  (princ "\nRoad edges connected.")
  (princ)
)

(defun srj:preview-trim-ranges (edge ranges / axis range)
  (if (and ranges (setq axis (handent (cdr (assoc 1005 (nth 4 edge))))))
    (foreach range ranges
      (princ (strcat "\nFinish excludes stations " (sr:length-summary (car range))
                     " to " (sr:length-summary (cadr range)) " on this alignment."))
      (sr:preview-path
        (mapcar '(lambda (station) (vlax-curve-getPointAtDist axis station))
          (sr:stations axis (car range) (cadr range))) 6)))
)

(defun c:SRCONNECT (/ *error* first second plan choice ranges-a ranges-b)
  (defun *error* (msg)
    (redraw)
    (if (and msg (not (wcmatch (strcase msg) "*CANCEL*,*QUIT*,*BREAK*")))
      (princ (strcat "\nSmart Road: " msg)))
    (princ))
  (cond
    ((not (sr:ready-p)) nil)
    ((/= 0 (logand 2 (getvar "UNDOCTL")))
     (princ "\nEnable UNDO (All) first."))
    ((and (setq first (srj:pick-edge "\nPick the first road edge on the side you want to keep: "))
          (setq second (srj:pick-edge "\nPick the second road edge on the side you want to keep: "))
          (setq plan (srj:plan first second)))
     (srj:preview plan)
     (setq ranges-a (srj:edge-trim-ranges first (car plan))
           ranges-b (srj:edge-trim-ranges second (cadr plan)))
     (srj:preview-trim-ranges first ranges-a)
     (srj:preview-trim-ranges second ranges-b)
     (initget "Apply Cancel")
     (setq choice (getkword "\nGreen shows retained geometry, yellow marks the corner [Apply/Cancel] <Cancel>: "))
     (redraw)
     (if (equal choice "Apply") (srj:apply first second plan ranges-a ranges-b))))
  (princ)
)

;;; Corridor boundary checks used when building and painting.

(defun sr:edge-band (layer)
  (if layer
    (progn
      (setq layer (strcase layer))
      (vl-some '(lambda (spec)
                  (if (equal layer (strcat "SR-" (strcase (car spec)))) (car spec)))
               sr:bands)))
)

(defun sr:edge-vertices (entity / data elevation normal item points valid)
  (setq data (entget entity '("SR-JUNCTION-EDIT"))
        elevation (cdr (assoc 38 data))
        normal (cdr (assoc 210 data)))
  (if (and (equal "LWPOLYLINE" (cdr (assoc 0 data)))
           (= 0 (logand 1 (cdr (assoc 70 data))))
           (not (assoc -3 data))
           (or (not normal) (equal normal '(0.0 0.0 1.0) 1e-8)))
    (progn
      (if (not elevation) (setq elevation 0.0))
      (setq valid T)
      (foreach item data
        (cond
          ((= (car item) 10)
           (setq points (cons (list (cadr item) (caddr item) elevation) points)))
          ((and (= (car item) 42) (> (abs (cdr item)) 1e-12))
           (setq valid nil))))
      (if (and valid (cdr points)) (reverse points))))
)

(defun sr:cross-product (a b c)
  (- (* (- (car b) (car a)) (- (cadr c) (cadr a)))
     (* (- (cadr b) (cadr a)) (- (car c) (car a))))
)

(defun sr:strip-cell-area (a b c d sign limit / x y)
  (setq x (* sign (sr:cross-product a b c))
        y (* sign (sr:cross-product a c d)))
  (if (or (< x limit) (< y limit))
    (setq x (* sign (sr:cross-product a b d))
          y (* sign (sr:cross-product b c d))))
  (if (and (>= x limit) (>= y limit))
    (* 0.5 (max 0.0 (+ x y))))
)

(defun sr:outline-simple-p (points / first previous edges i a b x y pending other end ok tolerance cross-tolerance)
  ;; Sort by the left edge of each segment so distant pairs are skipped.
  (setq first (car points) previous first i 0 ok T
        tolerance (sr:tol 1e-8) cross-tolerance (sr:area-tol 1e-10))
  (foreach b (append (cdr points) (list first))
    (if (not (equal previous b tolerance))
      (setq edges (cons (list (min (car previous) (car b)) i previous b) edges)
            i (1+ i)))
    (setq previous b))
  (setq edges (vl-sort edges '(lambda (a b)
                (if (= (car a) (car b)) (< (cadr a) (cadr b)) (< (car a) (car b))))))
  (while (and edges ok)
    (setq a (caddar edges) b (nth 3 (car edges)) end (max (car a) (car b))
          pending (cdr edges))
    (while (and pending ok (<= (caar pending) end))
      (setq other (car pending) x (caddr other) y (cadddr other))
      (if (and (not (member (abs (- (cadar edges) (cadr other))) (list 1 (1- i))))
               (<= (min (cadr a) (cadr b)) (max (cadr x) (cadr y)))
               (<= (min (cadr x) (cadr y)) (max (cadr a) (cadr b)))
               (or (inters a b x y T)
                   (and (equal 0.0 (sr:cross-product a b x) cross-tolerance)
                        (equal 0.0 (sr:cross-product a b y) cross-tolerance))))
        (setq ok nil))
      (setq pending (cdr pending)))
    (setq edges (cdr edges)))
  ok
)

(defun sr:strip-area (inner outer sign / area cell valid limit)
  (setq area 0.0 valid (and (cdr inner) (= (length inner) (length outer))
                            (sr:outline-simple-p (append inner (reverse outer))))
        limit (- (sr:area-tol 1e-8)))
  (while (and valid (cdr inner))
    (setq cell (sr:strip-cell-area (car inner) (cadr inner) (cadr outer) (car outer) sign limit))
    (if (numberp cell)
      (setq area (+ area cell) inner (cdr inner) outer (cdr outer))
      (setq valid nil)))
  (if (and valid (> area (sr:area-tol 1e-12))) area)
)

(defun sr:offset-vertices (axis stations start finish start-offset finish-offset / ratio)
  (mapcar
    '(lambda (station)
       (setq ratio (/ (- station start) (- finish start)))
       (sr:offset-at axis station (+ (* (- 1.0 ratio) start-offset) (* ratio finish-offset))))
    stations)
)

(defun sr:points-match-p (expected actual / tolerance)
  (setq tolerance (sr:tol 1e-6))
  (and (= (length expected) (length actual))
       (vl-every '(lambda (a b) (equal a b tolerance)) expected actual))
)

(defun sr:legacy-stations (axis start finish / kind param distance step stations)
  (setq kind (cdr (assoc 0 (entget axis)))
        ;; Older releases sampled at a minimum of 0.5 raw DWG units.
        step (max 0.5 (/ (- finish start) 600.0))
        stations (list start finish))
  (if (not (equal kind "LINE"))
    (progn
      (setq distance (+ start step))
      (while (< distance finish)
        (setq stations (cons distance stations) distance (+ distance step)))))
  (if (equal kind "LWPOLYLINE")
    (progn
      (setq param 1)
      (while (< param (vlax-curve-getEndParam axis))
        (setq distance (vlax-curve-getDistAtParam axis param))
        (if (< start distance finish) (setq stations (cons distance stations)))
        (setq param (1+ param)))))
  (vl-sort stations '<)
)

(defun sr:linear-corners (points / corners pt a b direction len along)
  (foreach pt points
    (setq b (car corners) a (cadr corners))
    (if (and a (> (setq len (distance a pt)) (sr:tol 1e-9)))
      (progn
        (setq direction (mapcar '- pt a)
              along (/ (srj:dot direction (mapcar '- b a)) (* len len)))
        (if (and (<= 0.0 along 1.0)
                 (equal b (sr:interpolate a pt along) (sr:tol 1e-7)))
          (setq corners (cdr corners)))))
    (setq corners (cons pt corners)))
  (reverse corners)
)

(defun sr:matching-edge (kind expected candidates)
  (vl-some
    '(lambda (entry)
       (if (and (equal kind (cadr entry)) (not (equal "ARC" (cdr (assoc 0 (entget (car entry)))))))
         (cond
           ((sr:points-match-p expected (caddr entry)) entry)
           ((sr:points-match-p expected (reverse (caddr entry)))
            (list (car entry) (cadr entry) (reverse (caddr entry))))
           ((sr:points-match-p (sr:linear-corners expected)
                                        (sr:linear-corners (caddr entry))) entry)
           ((sr:points-match-p (sr:linear-corners expected)
                                        (reverse (sr:linear-corners (caddr entry)))) entry))))
    candidates)
)

(defun sr:matching-arc (axis start finish pair expected candidates / center radius length tolerance)
  (setq center (cdr (assoc 10 (entget axis))) radius (cdr (assoc 40 (entget axis))))
  (if (and radius (equal (car pair) (cadr pair) (sr:tol 1e-10)))
    (progn
      (setq length (* (- finish start) (/ (- radius (car pair)) radius))
            tolerance (sr:tol 1e-6))
      (vl-some '(lambda (entry / data entity)
        (setq entity (car entry) data (entget entity))
        (if (and (equal (cadr entry) (caddr pair)) (equal "ARC" (cdr (assoc 0 data)))
                 (equal center (cdr (assoc 10 data)) tolerance)
                 (equal (- radius (car pair)) (cdr (assoc 40 data)) tolerance)
                 (or (not (assoc 210 data)) (equal '(0.0 0.0 1.0) (cdr (assoc 210 data)) 1e-8))
                 (equal length (sr:length entity) tolerance)
                 (equal (car expected) (car (caddr entry)) tolerance)
                 (equal (last expected) (last (caddr entry)) tolerance))
          entry)) candidates)))
)

(defun sr:old-offset-points (axis stations start finish pair legacy)
  (mapcar '(lambda (station / ratio offset)
    (setq ratio (/ (- station start) (- finish start))
          offset (+ (* (- 1.0 ratio) (car pair)) (* ratio (cadr pair))))
    (if legacy (sr:sampled-offset-at axis station offset) (sr:offset-at axis station offset)))
    stations)
)

(defun sr:span-boundaries-valid-p (axis span edges
                               / start finish from to stations axis-points edge data points candidates
                                 side sign inner pair expected match valid sr:envelope legacy prior sr-radius allowed marked)
  (setq start (car span) finish (cadr span)
        from (caddr span) to (if (cadddr span) (cadddr span) from)
        sr:envelope (max (sr:profile-envelope from) (sr:profile-envelope to))
        sr-radius (if (equal "ARC" (cdr (assoc 0 (entget axis)))) (cdr (assoc 40 (entget axis))))
        stations (sr:stations axis start finish)
        axis-points (sr:offset-vertices axis stations start finish 0.0 0.0)
        valid T)
  (foreach edge edges
    (setq data (sr:edge-band (cdr (assoc 8 (entget edge))))
          marked (assoc -3 (entget edge '("SR-JUNCTION-EDIT"))))
    (cond
      ((and sr:trim-allowed data marked)
       (setq allowed (cons (list edge data) allowed)))
      ((and data (not marked)
            (setq points (if (equal "ARC" (cdr (assoc 0 (entget edge))))
                           (list (vlax-curve-getStartPoint edge) (vlax-curve-getEndPoint edge))
                           (sr:edge-vertices edge))))
       (setq candidates (cons (list edge data points) candidates)))
      (T (setq valid nil))))
  (foreach side '(0 1)
    (setq sign (if (= side 0) 1.0 -1.0) inner axis-points)
    (foreach pair (sr:pair-bands (nth side from) (nth side to) sign)
      (if valid
        (progn
          (setq expected (sr:offset-vertices axis stations start finish (car pair) (cadr pair))
                match (sr:matching-edge (caddr pair) expected candidates))
          (if (and sr-radius (not match))
            (setq match (sr:matching-arc axis start finish pair expected candidates)))
          (if (not match)
            (progn
              (if (not prior)
                (progn (setq sr:envelope nil prior (sr:stations axis start finish))
                       (setq sr:envelope (max (sr:profile-envelope from) (sr:profile-envelope to)))))
              (setq match (sr:matching-edge (caddr pair)
                            (sr:old-offset-points axis prior start finish pair nil) candidates))))
          (if (not match)
            (progn
              (if (not legacy) (setq legacy (sr:legacy-stations axis start finish)))
              (setq match (sr:matching-edge (caddr pair)
                            (sr:old-offset-points axis legacy start finish pair T) candidates))))
          (if (not match)
            (if (setq match (vl-some '(lambda (record)
                                      (if (equal (cadr record) (caddr pair)) record)) allowed))
              (setq allowed (vl-remove match allowed))))
          (if (and match (sr:strip-area inner expected sign))
            (setq inner expected
                  candidates (vl-remove-if '(lambda (record) (eq (car record) (car match))) candidates))
            (setq valid nil))))))
  (and valid (null candidates) (null allowed))
)

;; Presentation objects use separate ownership tags from corridor edges.
(defun sr:require-style-layer (name / existing)
  (if (and (setq existing (tblsearch "LAYER" name))
           (or (< (cdr (assoc 62 existing)) 0) (/= 0 (logand 5 (cdr (assoc 70 existing))))))
    (progn (princ (strcat "\nTurn on, thaw and unlock " name " before painting.")) (exit)))
)

(defun sr:style-layer (name rgb / existing true-color)
  (sr:require-style-layer name)
  (setq existing (tblsearch "LAYER" name)
        true-color (+ (* (car rgb) 65536) (* (cadr rgb) 256) (caddr rgb)))
  (cond
    ((not existing)
     (if (not (entmake (list '(0 . "LAYER") '(100 . "AcDbSymbolTableRecord")
                             '(100 . "AcDbLayerTableRecord") (cons 2 name)
                             '(70 . 0) '(62 . 7) (cons 420 true-color) '(6 . "Continuous"))))
       (exit))))
  name
)

(defun sr:style-track (/ entity tag)
  (setq entity (entlast) sr:new (cons entity sr:new))
  (if sr:appearance-owner
    (progn
      (setq tag (list "SR-ROAD-STYLE" (cons 1005 sr:appearance-owner)
                                     (cons 1000 sr:appearance-scheme)
                                     (cons 1040 (car sr:appearance-span))
                                     (cons 1040 (cadr sr:appearance-span))))
      (setq tag (append tag (mapcar '(lambda (value) (cons 1040 value)) sr:appearance-dimensions)))
      (if (not (entmod (append (entget entity) (list (list -3 tag))))) (exit))))
  entity
)

(defun sr:hatch-polyline-data (vertices external / has-bulge data vertex point)
  (setq has-bulge (vl-some '(lambda (vertex) (/= 0.0 (cdr vertex))) vertices))
  (foreach vertex vertices
    (setq point (car vertex) data (cons (list 10 (car point) (cadr point)) data))
    (if has-bulge (setq data (cons (cons 42 (cdr vertex)) data))))
  (append (list (cons 92 (if external 3 2)) (cons 72 (if has-bulge 1 0))
                '(73 . 1) (cons 93 (length vertices)))
          (reverse data) '((97 . 0)))
)

(defun sr:style-solid-loops (loops layer / outline vertices data entity)
  (setq outline (car loops)
        data (sr:hatch-polyline-data outline T))
  (foreach vertices (cdr loops)
    (setq data (append data (sr:hatch-polyline-data vertices nil))))
  (if (entmake
        (append
          (list '(0 . "HATCH") '(100 . "AcDbEntity") (cons 8 layer)
                '(100 . "AcDbHatch") (cons 10 (list 0.0 0.0 (caddr (caar outline))))
                '(210 0.0 0.0 1.0) '(2 . "SOLID") '(70 . 1) '(71 . 0) (cons 91 (length loops)))
          data '((75 . 0) (76 . 1) (98 . 0))))
    (progn
      (setq entity (sr:style-track))
      (if sr:appearance-hatches (ssadd entity sr:appearance-hatches))
      entity)
    (progn (princ "\nAutoCAD could not create a solid hatch.") (exit)))
)

(defun sr:style-solid (points layer / point unique)
  (foreach point points
    (if (not (equal point (car unique) (sr:tol 1e-8))) (setq unique (cons point unique))))
  (if (equal (car unique) (car points) (sr:tol 1e-8)) (setq unique (cdr unique)))
  (if (>= (length unique) 3)
    (sr:style-solid-loops
      (list (mapcar '(lambda (point) (cons point 0.0)) (reverse unique))) layer))
)

(defun sr:preview-path (points color / previous point vectors)
  (setq previous (trans (car points) 0 1))
  (foreach point (cdr points)
    (setq point (trans point 0 1)
          vectors (cons point (cons previous vectors))
          previous point))
  (if vectors (grvecs (cons color (reverse vectors))))
)

(defun sr:draft-offset-path (frames offset)
  (mapcar '(lambda (frame) (mapcar '+ (car frame) (srj:scaled (cadr frame) offset))) frames)
)

;; A sketch has one constant section. Built corridors may also have station-dependent offsets.
(defun sr:style-vertices (axis stations start finish first last)
  (if axis
    (sr:offset-vertices axis stations start finish first last)
    (sr:draft-offset-path sr:preview-frames first))
)

;; Vertices have the form (point . bulge). The width is constant even through
;; a change in the lateral offset of the marking.
(defun sr:style-line (vertices width layer linetype ltscale)
  (sr:write-style-line vertices width layer linetype ltscale nil)
)

(defun sr:write-style-line (vertices width layer linetype ltscale closed / vertex point data entity)
  (foreach vertex vertices
    (setq point (car vertex)
          data (cons (cons 42 (cdr vertex))
                     (cons (cons 10 (list (car point) (cadr point))) data))))
  (if (entmake (append
                 (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") (cons 8 layer))
                 (if linetype (list (cons 6 linetype) (cons 48 ltscale)))
                 (list '(100 . "AcDbPolyline") (cons 90 (length vertices))
                       (cons 70 (+ (if linetype 128 0) (if closed 1 0))) (cons 43 width)
                       (cons 38 (caddr (caar vertices))))
                 (reverse data)))
    (progn
      (setq entity (sr:style-track))
      (if sr:appearance-lines (ssadd entity sr:appearance-lines))
      entity)
    (progn (princ "\nAutoCAD could not create a road marking.") (exit)))
)

;; Keep the dash and gap in metres. An entity scale converts the whole pattern
;; into drawing coordinates. Reuse matching definitions without changing any
;; already used by another corridor.
(defun sr:marking-linetype (dash gap / name entity record index pattern)
  (setq index 1 pattern (list (cons 49 dash) (cons 49 (- gap)))
        name "SR-MARK-DASH-1")
  (while (and (setq entity (tblobjname "LTYPE" name)
                    record (if entity (entget entity)))
              (not (and (equal (cdr (assoc 73 record)) 2)
                        (equal (vl-remove-if-not '(lambda (item) (= (car item) 49)) record) pattern)
                        (not (vl-some '(lambda (item) (and (= (car item) 74) (/= (cdr item) 0))) record)))))
    (setq index (1+ index) name (strcat "SR-MARK-DASH-" (itoa index))))
  (if (or record
          (and (entmake
                 (list '(0 . "LTYPE") '(100 . "AcDbSymbolTableRecord")
                       '(100 . "AcDbLinetypeTableRecord") (cons 2 name) '(70 . 0)
                       '(3 . "Smart Road lane marking") '(72 . 65) '(73 . 2)
                       (cons 40 (+ dash gap)) (car pattern) '(74 . 0)
                       (cadr pattern) '(74 . 0)))
               (tblsearch "LTYPE" name)))
    name
    (progn (princ "\nAutoCAD could not create the Smart Road linetype.") (exit)))
)

(defun sr:style-material (kind)
  (cond ((member kind '("Lane" "Parking" "Shoulder")) '("ASPHALT" 57 61 65))
        ((member kind '("Walkway" "Curb" "Platform")) '("CONCRETE" 188 182 171))
        ((equal kind "Median") '("MEDIAN" 121 138 101))
        ((equal kind "Cycle") '("CYCLE" 73 134 100))
        ((member kind '("Bus" "BRT")) '("TRANSIT" 149 79 63)))
)

(defun sr:style-dash-ranges (start finish dash gap / period base first last ranges tolerance)
  (setq period (+ dash gap) base (* period (fix (/ start period)))
        tolerance (sr:tol 1e-6))
  (while (< base finish)
    (setq first (max start base) last (min finish (+ base dash)))
    (if (> (- last first) tolerance) (setq ranges (cons (list first last) ranges)))
    (setq base (+ base period)))
  (reverse ranges)
)

(defun sr:interpolate (a b ratio)
  (mapcar '(lambda (x y) (+ x (* ratio (- y x)))) a b)
)

;; The transient preview approximates the dashes and keeps their phase
;; between spans. Saved markings use native linetype generation.
(defun sr:style-dash-prelude (axis start finish first last yellow / origin offset previous data points total)
  (setq origin sr:appearance-original-start total 0.0)
  (if (and axis origin (> start origin))
    (progn
      (setq offset (+ first (* (- last first) (/ (- origin start) (float (- finish start)))))
            previous (assoc (list origin offset yellow) sr:dash-phases)
            total (if previous (cdr previous) 0.0)
            data (entget axis))
      (if (and (equal "ARC" (cdr (assoc 0 data))) (equal first last (sr:tol 1e-10)))
        (setq data (cdr (assoc 40 data))
              total (+ total (* (- start origin) (/ (- data first) data))))
        (progn
          (setq points (sr:offset-vertices axis (sr:stations axis origin start) origin start offset first))
          (while (cdr points)
            (setq total (+ total (distance (car points) (cadr points))) points (cdr points)))))))
  total
)

(defun sr:preview-dashed-stripe (axis stations start finish first last yellow points color
                               / scale lengths total pieces ranges dash gap a b len
                                 base lo hi path previous key radius factor interval remaining)
  (setq scale (sr:unit-scale)
        key (list start first yellow) previous (assoc key sr:dash-phases)
        base (if previous (cdr previous) (sr:style-dash-prelude axis start finish first last yellow))
        total base)
  (if (and axis (equal first last (sr:tol 1e-10)) (equal "ARC" (cdr (assoc 0 (entget axis)))))
    (setq radius (cdr (assoc 40 (entget axis))) factor (/ (- radius first) radius)))
  (setq lengths stations)
  (while (cdr points)
    (setq a (car points) b (cadr points)
          len (if factor (* factor (- (cadr lengths) (car lengths))) (distance a b)))
    (if (> len (* scale 1e-10))
      (setq pieces (cons (list total (+ total len) a b) pieces) total (+ total len)))
    (setq points (cdr points) lengths (cdr lengths)))
  (setq sr:dash-phases (cons (cons (list finish last yellow) total) sr:dash-phases)
        pieces (reverse pieces)
        dash (* (cadr sr:appearance-dimensions) scale)
        gap (* (caddr sr:appearance-dimensions) scale)
        ;; Keep cursor tracking responsive on long alignments.
        ranges (if (<= (- total base) (* 500 (+ dash gap)))
                 (sr:style-dash-ranges base total dash gap)))
  (foreach interval ranges
    (while (and pieces (<= (cadar pieces) (car interval))) (setq pieces (cdr pieces)))
    (setq path nil)
    (while (and pieces (< (caar pieces) (cadr interval)))
      (setq a (caddar pieces) b (nth 3 (car pieces)) base (caar pieces)
            len (- (cadar pieces) base)
            lo (max base (car interval)) hi (min (cadar pieces) (cadr interval)))
      (if (not path) (setq path (list (sr:interpolate a b (/ (- lo base) len)))))
      (setq path (cons (sr:interpolate a b (/ (- hi base) len)) path))
      (if (<= (cadar pieces) (cadr interval)) (setq pieces (cdr pieces))
        (setq remaining pieces pieces nil)))
    (if (cdr path) (sr:preview-path (reverse path) color))
    (if remaining (setq pieces remaining remaining nil)))
)

(defun sr:marking-vertices (axis stations start finish first last / radius angle middle)
  (if (and (equal first last (sr:tol 1e-10))
           (equal (cdr (assoc 0 (entget axis))) "ARC")
           (setq radius (cdr (assoc 40 (entget axis)))))
    (progn
      (setq angle (/ (- finish start) radius))
      ;; Split sweeps larger than a semicircle to keep the bulges bounded.
      (if (> angle pi)
        (progn
          (setq middle (* 0.5 (+ start finish)) angle (/ angle 8.0))
          (list (cons (sr:offset-at axis start first) (/ (sin angle) (cos angle)))
                (cons (sr:offset-at axis middle first) (/ (sin angle) (cos angle)))
                (cons (sr:offset-at axis finish last) 0.0)))
        (progn
          (setq angle (/ angle 4.0))
          (list (cons (sr:offset-at axis start first) (/ (sin angle) (cos angle)))
                (cons (sr:offset-at axis finish last) 0.0)))))
    (mapcar '(lambda (point) (cons point 0.0))
            (sr:style-vertices axis stations start finish first last)))
)

;; A run is (start finish layer reversed-vertices). Join only touching
;; station intervals whose marking endpoints also touch on the same layer.
(defun sr:collect-marking-run (start finish layer vertices / previous tolerance)
  (setq tolerance (sr:tol 1e-7)
        previous (vl-some
          '(lambda (run)
             (if (and (= (cadr run) start) (equal (caddr run) layer)
                      (equal (caar vertices) (caar (cadddr run)) tolerance))
               run))
          sr:marking-runs))
  (setq sr:marking-runs
    (if previous
      (cons (list (car previous) finish layer
                  (append (reverse vertices) (cdr (cadddr previous))))
            (vl-remove previous sr:marking-runs))
      (cons (list start finish layer (reverse vertices)) sr:marking-runs)))
)

(defun sr:style-stripe (axis stations start finish first last dashed yellow / color layer)
  (if sr:appearance-preview
    (progn
      (setq color (if yellow 2 7))
      (if dashed
        (sr:preview-dashed-stripe axis stations start finish first last yellow
          (sr:style-vertices axis stations start finish first last) color)
        (sr:preview-path (sr:style-vertices axis stations start finish first last) color)))
    (progn
      (setq layer (if yellow
                    (sr:style-layer "SR-MARK-YELLOW" '(244 192 54))
                    (sr:style-layer "SR-MARK-WHITE" '(248 247 240))))
      (if dashed
        (sr:collect-marking-run start finish layer
          (sr:marking-vertices axis stations start finish first last))
        (sr:style-line
          (mapcar '(lambda (point) (cons point 0.0)) (sr:style-vertices axis stations start finish first last))
          (* (car sr:appearance-dimensions) (sr:unit-scale)) layer nil nil))))
)

(defun sr:render-marking-runs (runs / linetype scale width run sr:appearance-span)
  (if runs
    (progn
      (setq linetype (sr:marking-linetype (cadr sr:appearance-dimensions) (caddr sr:appearance-dimensions))
            scale (/ (sr:unit-scale) (getvar "LTSCALE"))
            width (* (car sr:appearance-dimensions) (sr:unit-scale)))
      (foreach run (reverse runs)
        (setq sr:appearance-span (list (car run) (cadr run)))
        (sr:style-line (reverse (cadddr run)) width (caddr run) linetype scale))))
)

(defun sr:style-road-band-p (kind)
  (member kind '("Lane" "Bus" "BRT"))
)

(defun sr:road-group-end (pairs / boundary)
  (while (and pairs (sr:style-road-band-p (caddar pairs)))
    (setq boundary (car pairs) pairs (cdr pairs)))
  boundary
)

;; Both sides of a taper are linear in station. Testing both ends bounds the stripe throughout.
(defun sr:stripe-fits-p (offset inner outer half)
  (and (>= (- offset half) (- (min inner outer) (sr:tol 1e-8)))
       (<= (+ offset half) (+ (max inner outer) (sr:tol 1e-8))))
)

(defun sr:bounded-stripe (axis stations start finish first last dashed yellow bounds-from bounds-to half)
  (if (and (sr:stripe-fits-p first (car bounds-from) (cadr bounds-from) half)
           (sr:stripe-fits-p last (car bounds-to) (cadr bounds-to) half))
    (sr:style-stripe axis stations start finish first last dashed yellow)
    (setq sr:style-skipped T))
)

(defun sr:style-center (axis stations span from to half / start finish left right bounds-from bounds-to shift)
  (if (and (not (equal sr:appearance-scheme "NoCenter"))
           (vl-every '(lambda (side) (sr:style-road-band-p (caar side))) from)
           (vl-every '(lambda (side) (sr:style-road-band-p (caar side))) to))
    (progn
      (setq start (car span) finish (cadr span)
            left (sr:road-group-end (sr:pair-bands (car from) (car to) 1.0))
            right (sr:road-group-end (sr:pair-bands (cadr from) (cadr to) -1.0))
            bounds-from (list (car right) (car left))
            bounds-to (list (cadr right) (cadr left)))
      (if (equal sr:appearance-scheme "DoubleYellow")
        (progn
          (setq shift (+ half (* 0.5 (cadddr sr:appearance-dimensions) (sr:unit-scale))))
          (if (and (sr:stripe-fits-p shift 0.0 (cadr bounds-from) half)
                   (sr:stripe-fits-p shift 0.0 (cadr bounds-to) half)
                   (sr:stripe-fits-p (- shift) (car bounds-from) 0.0 half)
                   (sr:stripe-fits-p (- shift) (car bounds-to) 0.0 half))
            (progn
              (sr:style-stripe axis stations start finish shift shift nil T)
              (sr:style-stripe axis stations start finish (- shift) (- shift) nil T))
            (setq sr:style-skipped T)))
        (sr:bounded-stripe axis stations start finish 0.0 0.0 T
                          (not (equal sr:appearance-scheme "WhiteDash")) bounds-from bounds-to half))))
)

;; Suppress only the outer solid stripe opening into the taper, keeping all
;; other carriageway markings and the pavement below the through lanes.
(defun srj:ramp-outer-stripe (axis stations span first last bounds-from bounds-to half side
                              / start finish masks range clipped piece a b factor sr:appearance-span)
  (setq start (car span) finish (cadr span) masks (cdr (assoc side sr:ramp-masks))
        sr:appearance-span (list start finish))
  (foreach range masks
    (if (sr:ranges-overlap-p range span)
      (setq clipped (cons (list (max start (car range)) (min finish (cadr range))) clipped))))
  (if (null clipped)
    (sr:bounded-stripe axis stations start finish first last nil nil bounds-from bounds-to half)
    (if (and (sr:stripe-fits-p first (car bounds-from) (cadr bounds-from) half)
             (sr:stripe-fits-p last (car bounds-to) (cadr bounds-to) half))
      (progn
        (setq factor (/ (- last first) (- finish start)))
        (foreach piece (sr:span-without-ranges span clipped)
          (setq a (car piece) b (cadr piece) sr:appearance-span (list a b))
          (sr:style-stripe axis (sr:stations axis a b) a b
            (+ first (* factor (- a start))) (+ first (* factor (- b start))) nil nil)))
      (setq sr:style-skipped T)))
)

(defun sr:style-spans (axis spans / span start finish from to stations index sign points pairs edge material
                                  current next inner outer sr:dash-phases sr:envelope previous
                                  inner-first inner-last opposite sr:appearance-span sr:appearance-original-start sr:style-skipped
                                  half inset group-end bounds-from bounds-to shift)
  (setq half (* 0.5 (car sr:appearance-dimensions) (sr:unit-scale)))
  (foreach span spans
    (setq start (car span) finish (cadr span) from (caddr span)
          to (if (cadddr span) (cadddr span) from)
          sr:appearance-span (list start finish)
          sr:appearance-original-start (nth 4 span)
          sr:style-skipped nil
          sr:envelope (max (sr:profile-envelope from) (sr:profile-envelope to))
          stations (if axis (sr:stations axis start finish))
          points (sr:style-vertices axis stations start finish 0.0 0.0))
    (foreach index '(0 1)
      (setq sign (if (= index 0) 1.0 -1.0) inner points previous nil inner-first 0.0 inner-last 0.0
            opposite (sr:pair-bands (nth (- 1 index) from) (nth (- 1 index) to) (- sign))
            pairs (sr:pair-bands (nth index from) (nth index to) sign))
      (while pairs
        (setq edge (car pairs) current (caddr edge) next (caddr (cadr pairs))
              outer (sr:style-vertices axis stations start finish (car edge) (cadr edge))
              material (sr:style-material current))
        (if material
          (cond
            (sr:appearance-preview
             (sr:preview-path (append inner (reverse outer) (list (car inner))) 9))
            ((sr:strip-area inner outer sign)
             (sr:style-solid (append inner (reverse outer))
               (sr:style-layer (strcat "SR-FILL-" (car material)) (cdr material))))))
        (if (sr:style-road-band-p current)
          (progn
            (setq inset (* sign half))
            (if (not (sr:style-road-band-p previous))
              (progn
                (setq group-end (sr:road-group-end pairs)
                      bounds-from (list inner-first (car group-end))
                      bounds-to (list inner-last (cadr group-end)))
                (if (or previous (not (sr:style-road-band-p (caddar opposite))))
                  (sr:bounded-stripe axis stations start finish (+ inner-first inset) (+ inner-last inset)
                                    nil nil bounds-from bounds-to half))))
            (setq shift (if (sr:style-road-band-p next) 0.0 inset))
            (if (and axis sr:ramp-masks (null (cdr pairs)))
              (srj:ramp-outer-stripe axis stations span (- (car edge) shift) (- (cadr edge) shift)
                bounds-from bounds-to half (if (= index 0) 1 -1))
              (sr:bounded-stripe axis stations start finish (- (car edge) shift) (- (cadr edge) shift)
                (sr:style-road-band-p next) nil bounds-from bounds-to half))))
        (setq inner outer previous current inner-first (car edge) inner-last (cadr edge) pairs (cdr pairs))))
    (sr:style-center axis stations span from to half)
    (if (and sr:style-skipped (not sr:appearance-preview))
      (princ (strcat "\nMarking omitted where it does not fit on pavement, stations "
                     (sr:length-summary start) " to " (sr:length-summary finish) "."))))
)

(defun sr:style-owned (owner / set index entity data result)
  (if (setq set (ssget "_X" '((410 . "Model") (-3 ("SR-ROAD-STYLE")))))
    (progn
      (setq index 0.0)
      (repeat (sslength set)
        (setq entity (ssname set index) index (1+ index)
              data (cdadr (assoc -3 (entget entity '("SR-ROAD-STYLE")))))
        (if (equal owner (cdr (assoc 1005 data))) (setq result (cons entity result))))))
  result
)

(defun sr:paintable-spans (axis model owner)
  (cdr (sr:paintable-plan axis model owner))
)

;; A verified plan may contain no remaining paint after a complete trim.
(defun sr:paintable-plan (axis model owner / span spans groups edges good invalid marker signature ranges edge pieces sr:trim-allowed)
  (setq spans (srj:tee-spans axis model)
        groups (sr:span-inventory axis spans (sr:old-edges owner)))
  (if groups
    (foreach span spans
      (setq edges (cdr (assoc span groups)) ranges nil sr:trim-allowed nil)
      (foreach edge edges
        (if (setq marker (cdadr (assoc -3 (entget edge '("SR-JUNCTION-EDIT")))))
          (if (and (setq signature (cdr (assoc 1000 marker)))
                   (not (equal signature (srj:trim-signature edge))))
            (setq invalid T)
            (setq ranges (append ranges (srj:read-ranges marker (list (car span) (cadr span))))
                  sr:trim-allowed T))))
      (setq pieces (if ranges (sr:span-without-ranges span ranges) (list span)))
      (cond
        ((null pieces) (princ "\nSkipping the fully trimmed span."))
        ((sr:span-boundaries-valid-p axis span edges) (setq good (append good pieces)))
        (T (setq invalid T)))))
  (if (and groups (not invalid)) (cons T good))
)

(defun sr:check-paint-layers (spans scheme / span profile side band material)
  (if (= (getvar "FILLMODE") 0)
    (progn (princ "\nSet FILLMODE to 1 and REGEN before painting.") (exit)))
  (foreach span spans
    (foreach profile (list (caddr span) (cadddr span))
      (foreach side profile
        (foreach band side
          (if (setq material (sr:style-material (car band)))
            (sr:require-style-layer (strcat "SR-FILL-" (car material))))
          (if (sr:style-road-band-p (car band)) (sr:require-style-layer "SR-MARK-WHITE")))))
    (if (and (member scheme '("YellowDash" "DoubleYellow"))
             (vl-every '(lambda (side) (sr:style-road-band-p (caar side))) (caddr span))
             (or (not (cadddr span))
                 (vl-every '(lambda (side) (sr:style-road-band-p (caar side))) (cadddr span))))
      (sr:require-style-layer "SR-MARK-YELLOW")))
)

(defun sr:style-render (axis spans owner scheme sr:appearance-dimensions
                        / sr:appearance-owner sr:appearance-scheme sr:appearance-hatches sr:appearance-lines
                          sr:marking-runs sr:ramp-masks)
  (setq sr:appearance-owner owner sr:appearance-scheme scheme sr:appearance-hatches (ssadd) sr:appearance-lines (ssadd)
        sr:ramp-masks (srj:ramp-masks owner))
  (sr:check-paint-layers spans scheme)
  (regapp "SR-ROAD-STYLE")
  (sr:style-spans axis spans)
  (sr:render-marking-runs sr:marking-runs)
  (if (> (sslength sr:appearance-hatches) 0)
    (vl-cmdf "_.DRAWORDER" sr:appearance-hatches "" "_Front"))
  (if (> (sslength sr:appearance-lines) 0)
    (vl-cmdf "_.DRAWORDER" sr:appearance-lines "" "_Front"))
  (srj:ramp-front-marks owner)
)

(defun sr:style-scheme (entity)
  (cdr (assoc 1000 (cdadr (assoc -3 (entget entity '("SR-ROAD-STYLE"))))))
)

(defun sr:style-dimensions (entity / dimensions)
  (if entity
    (setq dimensions (cddr (sr:extent (cdadr (assoc -3 (entget entity '("SR-ROAD-STYLE"))))))))
  (if (sr:marking-dimensions-valid-p dimensions)
    dimensions
    (mapcar 'sr:default-m sr:marking-keys))
)

(defun sr:prompt-marking-dimensions (dimensions)
  (list (sr:style-dimension-input "Stripe width" (car dimensions))
        (sr:style-dimension-input "Dash length" (cadr dimensions))
        (sr:style-dimension-input "Gap between dashes" (caddr dimensions))
        (sr:style-dimension-input "Clear gap between double stripes" (cadddr dimensions)))
)

(defun sr:style-dimension-input (label current / unit value)
  (setq unit (sr:display-unit)
        value (sr:ask-length label (* current (sr:unit-factor unit)) nil unit))
  (if value (sr:display-to-m value) current)
)

(defun sr:style-change (axis model scheme dimensions / *error* doc undo sr:new old erased entity owner paintable
                                                          old-width)
  (defun *error* (msg)
    (foreach entity sr:new (if (entget entity) (entdel entity)))
    (foreach entity erased (if (not (entget entity)) (entdel entity)))
    (if undo (vla-EndUndoMark doc))
    (if (and msg (not (wcmatch (strcase msg) "*CANCEL*,*QUIT*,*BREAK*"))) (princ (strcat "\nSmart Road: " msg)))
    (princ))
  (setq owner (cdr (assoc 5 (entget axis))) old (sr:style-owned owner))
  (cond
    ((not (vl-every 'sr:writable-p old))
     (princ "\nUnlock the Smart Road fill and marking layers first."))
    ((and (not scheme) (srj:ramp-links owner))
     (princ "\nUse Junction Layout > RampClear before clearing a linked road's appearance."))
    ((and scheme (not (srj:ramp-editable-p axis model))) nil)
    ((and scheme (not (setq paintable (sr:paintable-spans axis model owner))))
     (princ "\nAppearance needs complete corridor boundaries. Rebuild or repair the affected edges first."))
    (T
     (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)))
     (setq undo (sr:begin-undo doc))
     (if scheme
       (progn
         (setq old-width (car (sr:style-dimensions (car old))))
         (if (not (equal old-width (car dimensions) 1e-9))
           (setq old (append (srj:ramp-update-tapers owner (car dimensions)) old)))
         (sr:style-render axis paintable owner scheme dimensions)))
     (foreach entity old
       (if (entdel entity) (setq erased (cons entity erased)) (exit)))
     (if undo (vla-EndUndoMark doc))
     (setq undo nil sr:new nil erased nil)
     (princ (if scheme "\nRoad surfaces and markings updated." "\nRoad appearance cleared."))))
  (princ)
)

(defun sr:corridor-source (entity / data owner)
  (setq data (cdr (assoc -3 (entget entity '("SR-CORRIDOR-EDGE" "SR-ROAD-STYLE" "SR-TRANSIT-ANCHOR"))))
        owner (cdr (assoc 1005 (cdar data))))
  (if owner (handent owner) entity)
)

(defun sr:pick-corridor (/ hit)
  (if (setq hit (entsel "\nSelect a corridor alignment, edge or painted surface: "))
    (sr:corridor-source (car hit)))
)

;; Ramp transitions are independent of corridor edges and their normal styling.
;; Each generated entity carries the two source handles and the same stations.
(defun srj:ramp-data (entity)
  (cdadr (assoc -3 (entget entity '("SR-RAMP"))))
)

(defun srj:ramp-records (/ selection index entity records)
  (if (and (tblsearch "APPID" "SR-RAMP")
           (setq selection (ssget "_X" '((410 . "Model") (-3 ("SR-RAMP"))))))
    (progn
      (setq index 0.0)
      (repeat (sslength selection)
        (setq entity (ssname selection index) index (1+ index)
              records (cons (cons entity (srj:ramp-data entity)) records)))))
  records
)

(defun srj:ramp-values (code data)
  (mapcar 'cdr (vl-remove-if-not '(lambda (item) (= (car item) code)) data))
)

(defun srj:ramp-pair (data)
  (srj:ramp-values 1005 data)
)

(defun srj:ramp-links (owner)
  (if owner
    (vl-remove-if-not '(lambda (record) (member owner (srj:ramp-pair (cdr record)))) (srj:ramp-records)))
)

(defun srj:ramp-front-marks (owner / record entity marks)
  (foreach record (srj:ramp-links owner)
    (setq entity (car record))
    (if (equal "SR-RAMP-MARK" (strcase (cdr (assoc 8 (entget entity)))))
      (progn
        (if (null marks) (setq marks (ssadd)))
        (ssadd entity marks))))
  (if marks (vl-cmdf "_.DRAWORDER" marks "" "_Front"))
)

(defun srj:ramp-current-p (data / pair signatures main ramp)
  (setq pair (srj:ramp-pair data) signatures (srj:ramp-values 1000 data))
  (and (= 2 (length pair)) (= 3 (length signatures))
       (setq main (handent (car pair)))
       (setq ramp (handent (cadr pair)))
       (entget main) (entget ramp)
       (equal (cadr signatures) (sr:axis-signature main))
       (equal (caddr signatures) (sr:axis-signature ramp)))
)

(defun srj:ramp-masks (owner / record data side stations masks existing range)
  (foreach record (srj:ramp-links owner)
    (setq data (cdr record))
    (if (and (equal owner (car (srj:ramp-pair data)))
             (setq side (cdr (assoc 1070 data))
                   stations (srj:ramp-values 1040 data))
             (= 3 (length stations)))
      (progn
        (setq existing (assoc side masks)
              range (list (min (car stations) (cadr stations)) (max (car stations) (cadr stations))))
        (if (not (member range (cdr existing)))
          (setq masks (cons (cons side (cons range (cdr existing))) (vl-remove existing masks)))))))
  masks
)

(defun srj:ramp-editable-p (axis proposed-model / links record)
  (foreach record (srj:ramp-links (cdr (assoc 5 (entget axis))))
    (if (not (member (cdr record) links)) (setq links (cons (cdr record) links))))
  (cond
    ((null links) T)
    ((and (equal proposed-model (sr:model axis))
          (vl-every 'srj:ramp-current-p links)) T)
    (T (princ "\nUse Junction Layout > RampClear before changing a linked ramp or main road.") nil))
)

(defun srj:ramp-axis (axis / data first last length direction tolerance)
  (setq data (entget axis))
  (if (and (or (equal "LINE" (cdr (assoc 0 data))) (and (equal "LWPOLYLINE" (cdr (assoc 0 data))) (srj:straight-poly-p data)))
           (droad:planar-center-p axis)
           (not (vlax-curve-isClosed axis))
           (setq first (vlax-curve-getStartPoint axis)
                 last (vlax-curve-getEndPoint axis)
                 length (distance first last))
           (> length (sr:tol 1e-6))
           (equal length (sr:length axis) (setq tolerance (sr:tol 1e-7)))
           (setq direction (droad:unit-vec (mapcar '- last first)))
           (vl-every '(lambda (point)
                        (<= (abs (srj:cross direction (mapcar '- point first))) tolerance))
                     (srj:points data)))
    (list first direction length))
)

(defun srj:ramp-select (prompt / hit axis model frame owner edges)
  (if (setq hit (entsel prompt))
    (cond
      ((and (setq axis (sr:corridor-source (car hit)))
            (setq model (sr:model axis))
            (sr:model-valid-p model)
            (null (cadr model))
            (equal "Model" (cdr (assoc 410 (entget axis))))
            (setq frame (srj:ramp-axis axis)
                  owner (cdr (assoc 5 (entget axis)))
                  edges (sr:old-edges owner))
            (not (vl-some '(lambda (edge) (assoc -3 (entget edge '("SR-JUNCTION-EDIT")))) edges))
            (sr:paintable-spans axis model owner))
       (list axis owner (car model) frame (sr:station-at-pick axis (cadr hit))))
      (T (princ "\nPick a straight Smart Road corridor with a constant section and intact, untrimmed edges.") nil)))
)

;; Coordinates increase along each stored alignment. RAMP-DIR points from its
;; attached end toward the separated ramp. Taper and gore use the actual lane edges.
(defun srj:ramp-layout (main direction length profile taper joint ramp-dir widths gore tolerance
                       / side main-side edge-width left right near far ramp-out tail nose-station tail-station
                         start projected-nose projected-tail flow tol gap tip-gap)
  (setq side (if (< (srj:cross direction (mapcar '- joint main)) 0.0) -1 1)
        main-side (nth (if (= side 1) 0 1) profile)
        edge-width (* side (apply '+ (cons 0.0 (mapcar 'cadr main-side))))
        left (sr:local joint ramp-dir 0.0 (car widths))
        right (sr:local joint ramp-dir 0.0 (- (cadr widths)))
        near (if (< (* side (srj:cross direction (mapcar '- left right))) 0.0) left right)
        far (if (equal near left) right left)
        ramp-out (droad:unit-vec (mapcar '- far near))
        nose-station (srj:dot (mapcar '- near main) direction)
        tail (mapcar '+ near (srj:scaled ramp-dir gore))
        tail-station (srj:dot (mapcar '- tail main) direction)
        gap (- (* side (srj:cross direction (mapcar '- near main))) (abs edge-width))
        tip-gap (- (* side (srj:cross direction (mapcar '- tail main))) (abs edge-width))
        flow (if (> nose-station taper) 1 -1)
        tol (sr:tol 1e-6))
  (if (and main-side (vl-every '(lambda (band) (equal "Lane" (car band))) main-side)
           (>= taper 0.0) (<= taper length)
           (>= nose-station 0.0) (<= nose-station length)
           (>= tail-station 0.0) (<= tail-station length)
           (>= gap (- tol)) (<= gap tolerance) (> tip-gap (+ gap tol))
           (> (* flow (- tail-station nose-station)) tol)
           (> (* flow (- (srj:dot (mapcar '- far main) direction) taper)) tol))
    (progn
      (setq start (sr:local main direction taper edge-width)
            projected-nose (sr:local main direction nose-station edge-width)
            projected-tail (sr:local main direction tail-station edge-width))
      (if (<= gap tol) (setq near projected-nose))
      ;; Coincident vertices are removed by the hatch writer.
      (list (cons 'side side) (cons 'stations (list taper nose-station tail-station))
            (cons 'taper (list start projected-nose near far))
            (cons 'gore (list projected-nose projected-tail tail near))
            (cons 'edge (list start far))
            (cons 'main-direction (srj:scaled direction flow))
            (cons 'main-outward (sr:local '(0.0 0.0 0.0) direction 0.0 side))
            (cons 'ramp-direction ramp-dir)
            (cons 'ramp-reach gore)
            (cons 'ramp-outward ramp-out)
            (cons 'lane-widths (list (cadr (last main-side)) (+ (car widths) (cadr widths))))
            (cons 'triangle (list (sr:interpolate near projected-nose 0.5) projected-tail tail)))))
)

;; Shrink about the incenter so strokes of the requested width stay inside.
(defun srj:ramp-inset (points clearance / a b c p q r perimeter radius center)
  (setq a (car points) b (cadr points) c (caddr points)
        p (distance b c) q (distance a c) r (distance a b)
        perimeter (+ p q r))
  (if (> perimeter 0.0)
    (progn
      (setq radius (/ (abs (sr:cross-product a b c)) perimeter))
      (if (> radius clearance)
        (progn
          (setq center (mapcar '+ a (srj:scaled (mapcar '- b a) (/ q perimeter))
                                    (srj:scaled (mapcar '- c a) (/ r perimeter))))
          (mapcar '(lambda (point) (sr:interpolate point center (/ clearance radius))) points)))))
)

;; Chevron apexes point toward the nose. Each pair lies inside the triangle.
;; The caller controls stroke width and orientation relative to traffic.
(defun srj:ramp-chevrons (nose main-tip ramp-tip spacing
                         / midpoint length main-side ramp-side step index ratio apex lines)
  (setq midpoint (sr:interpolate main-tip ramp-tip 0.5)
        length (distance nose midpoint)
        main-side (mapcar '- main-tip nose)
        ramp-side (mapcar '- ramp-tip nose))
  (if (and (> length (sr:tol 1e-8))
           (> (distance nose main-tip) (sr:tol 1e-8))
           (> (distance nose ramp-tip) (sr:tol 1e-8))
           (< (abs (srj:dot (droad:unit-vec main-side) (droad:unit-vec ramp-side)))
              (- 1.0 1e-12))
           (>= spacing (/ length 500.0)))
    (progn
      (setq step (/ (float spacing) length) index 1)
      (while (< (setq ratio (* index step)) (- 1.0 1e-10))
        (setq apex (sr:interpolate nose midpoint (- ratio (* 0.5 step)))
              lines (cons (list apex (sr:interpolate nose ramp-tip ratio))
                          (cons (list (sr:interpolate nose main-tip ratio) apex) lines))
              index (1+ index)))
      (reverse lines)))
)

(defun srj:ramp-style (axis / owner model current spans)
  (setq owner (cdr (assoc 5 (entget axis))) model (sr:model axis) current (car (sr:style-owned owner)))
  (if (and (sr:model-valid-p model) (not (srj:tee-record axis)) (srj:ramp-editable-p axis model)
           (setq spans (sr:paintable-spans axis model owner)))
    (list axis spans owner (if current (sr:style-scheme current) "NoCenter") (sr:style-dimensions current)))
)

(defun srj:ramp-render (plan width tag / sr:owner sr:previewing sr:appearance-owner sr:appearance-hatches sr:appearance-lines
                                             fill marks taper-width line entity)
  (setq fill (sr:style-layer "SR-FILL-ASPHALT" '(57 61 65))
        marks (sr:style-layer "SR-RAMP-MARK" '(248 247 240))
        taper-width (cdr (assoc 'taper-mark-width plan)))
  (if (not (and (sr:style-solid (cdr (assoc 'taper plan)) fill)
                (sr:style-solid (cdr (assoc 'gore plan)) fill)))
    (progn (princ "\nThe ramp pavement could not be created.") (exit)))
  (sr:poly (cdr (assoc 'edge plan)) nil (sr:layer "SR-RAMP-EDGE" 3))
  (foreach line (cdr (assoc 'markings plan))
    (sr:style-line (mapcar '(lambda (point) (cons point 0.0)) line)
      (if taper-width taper-width width) marks nil nil)
    (setq taper-width nil))
  (foreach entity sr:new
    (if (not (entmod (append (entget entity) (list (list -3 tag))))) (exit)))
)

(defun srj:ramp-commit (pair records plan width tag / *error* sr:new erased entity doc undo
                                                     axis owner old styles style affected repainted)
  (defun *error* (msg)
    (foreach entity sr:new (if (entget entity) (entdel entity)))
    (foreach entity erased (if (not (entget entity)) (entdel entity)))
    (if undo (vla-EndUndoMark doc))
    (if (and msg (not (wcmatch (strcase msg) "*CANCEL*,*QUIT*,*BREAK*")))
      (princ (strcat "\nSmart Road: " msg)))
    (princ))
  (setq affected (mapcar 'car records))
  (foreach owner pair
    (if (setq axis (handent owner))
      (progn
        (setq style (sr:style-owned owner) old (append style old))
        (if (or plan style) (setq styles (cons axis styles))))))
  (if (not (vl-every 'sr:writable-p (append affected old)))
    (progn (princ "\nUnlock existing ramp, fill and marking layers before applying the change.") (exit)))
  (if (= 0 (getvar "FILLMODE"))
    (progn (princ "\nSet FILLMODE to 1 and REGEN before painting.") (exit)))
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)) undo (sr:begin-undo doc))
  (if plan
    (progn
      (if (and (not (tblsearch "APPID" "SR-RAMP")) (not (regapp "SR-RAMP"))) (exit))
      (srj:ramp-render plan width tag)))
  (foreach entity affected
    (if (entdel entity) (setq erased (cons entity erased)) (exit)))
  (foreach axis styles
    (if (setq style (srj:ramp-style axis))
      (progn (apply 'sr:style-render style) (setq repainted (cons (caddr style) repainted)))
      (if plan (exit)
        (princ "\nRebuild or repair the road to repaint its restored edge marking."))))
  ;; Erase only paint successfully regenerated, preserving other paint on a stale Clear.
  (foreach entity old
    (if (member (cdr (assoc 1005 (cdadr (assoc -3 (entget entity '("SR-ROAD-STYLE"))))))
                repainted)
      (if (entdel entity) (setq erased (cons entity erased)) (exit))))
  (if undo (vla-EndUndoMark doc))
  (setq undo nil sr:new nil erased nil)
  T
)

(defun srj:ramp-conflict-p (pair side stations records / a)
  (setq a (list (apply 'min stations) (apply 'max stations)))
  (vl-some
    '(lambda (record / other data b)
       (setq data (cdr record) other (srj:ramp-pair data) b (srj:ramp-values 1040 data))
       (and (not (equal pair other))
            (or (member (cadr pair) other) (equal (car pair) (cadr other))
                (and (equal (car pair) (car other)) (= side (cdr (assoc 1070 data)))
                     (= 3 (length b)) (sr:ranges-overlap-p a (list (apply 'min b) (apply 'max b)))))))
    records)
)

(defun srj:ramp-preview (plan / path line)
  (foreach path (list (cdr (assoc 'taper plan)) (cdr (assoc 'gore plan)))
    (sr:preview-path (append path (list (car path))) 3))
  (sr:preview-path (list (car (cdr (assoc 'taper plan))) (car (cdr (assoc 'gore plan)))) 6)
  (foreach line (cdr (assoc 'markings plan)) (sr:preview-path line 7))
)

;; Join the inset taper stripe to the existing main and ramp stripe centerlines.
;; The gore markings are inset independently because they never cross a seam.
(defun srj:ramp-edge-marking (plan width ramp-width / edge widths main-dir main-out ramp-dir ramp-out
                              taper-dir taper-out start finish main-mark ramp-mark join-a join-b tolerance miter-limit taper-width)
  (setq widths (cdr (assoc 'lane-widths plan)))
  (if (and (<= width (car widths)) (<= ramp-width (cadr widths)))
    (progn
      (setq edge (cdr (assoc 'edge plan))
            main-dir (cdr (assoc 'main-direction plan)) main-out (cdr (assoc 'main-outward plan))
            ramp-dir (cdr (assoc 'ramp-direction plan)) ramp-out (cdr (assoc 'ramp-outward plan))
            taper-dir (droad:unit-vec (mapcar '- (cadr edge) (car edge)))
            taper-out (sr:local '(0.0 0.0 0.0) taper-dir 0.0 (if (< (srj:cross taper-dir main-out) 0.0) -1.0 1.0))
            taper-width (min width ramp-width)
            start (mapcar '- (car edge) (srj:scaled taper-out (* 0.5 taper-width)))
            finish (mapcar '- (cadr edge) (srj:scaled taper-out (* 0.5 taper-width)))
            main-mark (mapcar '- (car edge) (srj:scaled main-out (* 0.5 width)))
            ramp-mark (mapcar '- (cadr edge) (srj:scaled ramp-out (* 0.5 ramp-width)))
            join-a (srj:intersection start finish main-mark (mapcar '+ main-mark main-dir))
            join-b (srj:intersection start finish ramp-mark (mapcar '+ ramp-mark ramp-dir))
            tolerance (sr:tol 1e-8)
            miter-limit (min (* 2.0 (max width ramp-width)) (* 0.25 (distance start finish))))
      ;; Long support-line intersections near parallel joins are replaced by a short bevel.
      (if (or (null join-a) (> (distance join-a main-mark) miter-limit)
              (< (srj:dot (mapcar '- join-a main-mark) main-dir) 0.0))
        (setq join-a start))
      (cond
        ((or (null join-b) (> (distance join-b ramp-mark)
                              (min miter-limit (cdr (assoc 'ramp-reach plan)))))
         (setq join-b finish))
        ((>= (srj:dot (mapcar '- join-b ramp-mark) ramp-dir) 0.0) (setq ramp-mark join-b)))
      (if (> (srj:dot (mapcar '- join-b join-a) taper-dir) tolerance)
        (droad:dedupe-pts (list main-mark join-a join-b ramp-mark) tolerance))))
)

;; Recover the taper's fixed edge and orientation from the saved layout.
;; Older ramp layouts already record those references and stations.
(defun srj:ramp-saved-taper (main ramp edge data / main-frame ramp-frame points far ramp-at travel normal side
                                                   stations main-model ramp-model main-width projection start-at end-at)
  (if (and (setq main-frame (srj:ramp-axis main))
           (setq ramp-frame (srj:ramp-axis ramp))
           (setq points (srj:points (entget edge)))
           (= 2 (length points))
           (setq side (cdr (assoc 1070 data)) stations (srj:ramp-values 1040 data))
           (= 3 (length stations))
           (setq start-at (sr:station-at-wcs main (car points)))
           (setq end-at (sr:station-at-wcs main (cadr points)))
           (sr:model-valid-p (setq main-model (sr:model main)))
           (sr:model-valid-p (setq ramp-model (sr:model ramp))))
    (progn
      (if (< (abs (- end-at (car stations))) (abs (- start-at (car stations))))
        (setq points (reverse points)))
      (setq far (cadr points) ramp-at (sr:station-at-wcs ramp far))
      (if ramp-at
        (progn
          (setq travel (srj:scaled (cadr ramp-frame) (if (> ramp-at (* 0.5 (caddr ramp-frame))) -1.0 1.0))
                normal (sr:local '(0.0 0.0 0.0) (cadr main-frame) 0.0 side)
                main-width (cadr (last (nth (if (= side 1) 0 1) (car main-model))))
                projection (abs (srj:dot travel (cadr main-frame))))
          (if (and main-width (> projection 1e-10))
            (list (cons 'edge points)
                  (cons 'main-direction (srj:scaled (cadr main-frame) (if (< (car stations) (cadr stations)) 1.0 -1.0)))
                  (cons 'main-outward normal)
                  (cons 'ramp-direction travel)
                  (cons 'ramp-reach (/ (abs (- (caddr stations) (cadr stations))) projection))
                  (cons 'ramp-outward (sr:local '(0.0 0.0 0.0) travel 0.0
                                        (if (< (srj:cross travel normal) 0.0) -1.0 1.0)))
                  (cons 'lane-widths (list main-width (apply '+ (mapcar 'cadr (apply 'append (car ramp-model))))))))))))
)

(defun srj:ramp-taper-mark-p (entity main stations / flow nose)
  (setq flow (if (< (car stations) (cadr stations)) 1.0 -1.0) nose (cadr stations))
  (and (equal "SR-RAMP-MARK" (strcase (cdr (assoc 8 (entget entity)))))
       (vl-some '(lambda (point / station)
                   (setq station (sr:station-at-wcs main point))
                   (and station (> (* flow (- nose station)) (sr:tol 1e-6))))
         (list (vlax-curve-getStartPoint entity) (vlax-curve-getEndPoint entity))))
)

(defun srj:ramp-update-tapers (owner width / record records pairs pair members raw data main ramp sr:appearance-owner
                                            sr:appearance-lines plan stripe scale main-width ramp-width stations entity old)
  (setq records (srj:ramp-links owner) scale (sr:unit-scale))
  (foreach record records
    (setq pair (srj:ramp-pair (cdr record)))
    (if (not (member pair pairs)) (setq pairs (cons pair pairs))))
  (foreach pair pairs
    (setq members (vl-remove-if-not '(lambda (record) (equal pair (srj:ramp-pair (cdr record)))) records)
          raw (vl-some '(lambda (record)
                         (if (equal "SR-RAMP-EDGE" (strcase (cdr (assoc 8 (entget (car record)))))) record)) members)
          main (handent (car pair)) ramp (handent (cadr pair)))
    (if (not (and raw main ramp (setq data (cdr raw) plan (srj:ramp-saved-taper main ramp (car raw) data))))
      (progn (princ "\nThe linked taper cannot be refreshed. Reapply Diverge or Merge to restore its edge.") (exit)))
    (setq main-width (* scale (if (equal owner (car pair)) width (car (sr:style-dimensions (car (sr:style-owned (car pair)))))))
          ramp-width (* scale (if (equal owner (cadr pair)) width (car (sr:style-dimensions (car (sr:style-owned (cadr pair)))))))
          stations (srj:ramp-values 1040 data))
    (foreach record members
      (setq entity (car record))
      (if (srj:ramp-taper-mark-p entity main stations) (setq old (cons entity old))))
    (if (setq stripe (srj:ramp-edge-marking plan main-width ramp-width))
      (progn
        (setq entity (sr:style-line (mapcar '(lambda (point) (cons point 0.0)) stripe)
                        (min main-width ramp-width) (sr:style-layer "SR-RAMP-MARK" '(248 247 240)) nil nil))
        (if (not (entmod (append (entget entity) (list (list -3 (cons "SR-RAMP" data)))))) (exit)))
      (princ "\nThe outside stripe does not fit in the taper at this width.")))
  old
)

(defun srj:ramp-markings (plan width ramp-width spacing / edge triangle chevrons)
  (setq edge (srj:ramp-edge-marking plan width ramp-width))
  (if (and (> spacing 0.0)
           (setq triangle (srj:ramp-inset (cdr (assoc 'triangle plan)) (* 0.5 width))))
    (setq chevrons (apply 'srj:ramp-chevrons (append triangle (list spacing)))))
  (if (not edge)
    (princ "\nThe outside stripe does not fit in the taper at this width."))
  (if (and (> spacing 0.0) (null chevrons))
    (princ "\nNo chevrons fit at this spacing and stripe width. Preview shows the unstriped gore."))
  (cons (cons 'markings (if edge (cons edge chevrons) chevrons))
        (cons (cons 'taper-mark-width (if edge (min width ramp-width))) plan))
)

(defun srj:ramp-tag (mode main ramp side stations)
  (append (list "SR-RAMP" (cons 1005 (cdr (assoc 5 (entget main))))
                          (cons 1005 (cdr (assoc 5 (entget ramp))))
                          (cons 1000 mode) (cons 1000 (sr:axis-signature main))
                          (cons 1000 (sr:axis-signature ramp)) (cons 1070 side))
          (mapcar '(lambda (station) (cons 1040 (float station))) stations))
)

(defun srj:ramp-command (mode / *error* main ramp ma ra mp rp pick taper gore joint
                                      widths rlen backwards direction plan stations side pair records old
                                      painted width ramp-width spacing tag)
  (defun *error* (msg)
    (redraw)
    (if (and msg (not (wcmatch (strcase msg) "*CANCEL*,*QUIT*,*BREAK*")))
      (princ (strcat "\nSmart Road: " msg)))
    (princ))
  (cond
    ((/= 0 (logand 2 (getvar "UNDOCTL"))) (princ "\nEnable UNDO (All) first."))
    ((equal mode "RampClear")
     (if (and (setq pick (entsel "\nSelect ramp pavement, taper edge or a gore marking to remove the ramp layout: "))
              (setq pair (srj:ramp-pair (srj:ramp-data (car pick)))))
       (progn
         (setq old (vl-remove-if-not '(lambda (record) (equal pair (srj:ramp-pair (cdr record)))) (srj:ramp-records)))
         (if (srj:ramp-commit pair old nil nil nil) (princ "\nRamp layout removed.")))))
    ((and (setq main (srj:ramp-select "\nSelect the main-road corridor: "))
          (setq ramp (srj:ramp-select "\nSelect the one-lane ramp corridor near its end at the gore nose: ")))
     (setq ma (car main) ra (car ramp) mp (nth 3 main) rp (nth 3 ramp)
           pair (list (cadr main) (cadr ramp)) rlen (caddr rp)
           backwards (> (nth 4 ramp) (* 0.5 rlen))
           joint (if backwards (vlax-curve-getEndPoint ra) (car rp))
           direction (srj:scaled (cadr rp) (if backwards -1.0 1.0))
           widths (list (sr:side-width (caddr ramp) 0) (sr:side-width (caddr ramp) 1)))
     (cond
       ((or (eq ma ra) (not (equal (caddr (car mp)) (caddr joint) (sr:tol 1e-7))))
        (princ "\nUse different roads at the same elevation."))
       ((not (equal (mapcar 'car (append (car (caddr ramp)) (cadr (caddr ramp)))) '("Lane")))
        (princ "\nThe ramp section must contain one Lane band, on either side."))
       ((and (setq pick (getpoint (if (equal mode "Diverge")
                                   "\nPick the start of the exit taper on the main road: "
                                   "\nPick the end of the merge taper on the main road: "))
                   taper (sr:station-at-pick ma pick))
             (setq pick (getpoint "\nPick the end of the painted gore on the separated ramp: ")
                   gore (sr:station-at-pick ra pick)))
        (if (setq plan (srj:ramp-layout (car mp) (cadr mp) (caddr mp) (caddr main) taper joint direction
                          (if backwards (reverse widths) widths) (if backwards (- rlen gore) gore)
                          (sr:default 'centerline-tolerance)))
          (progn
            (setq stations (cdr (assoc 'stations plan)) side (cdr (assoc 'side plan))
                  records (srj:ramp-records)
                  old (vl-remove-if-not '(lambda (record) (equal pair (srj:ramp-pair (cdr record)))) records))
            (if (srj:ramp-conflict-p pair side stations records)
              (princ "\nThis area or ramp is already linked to a different ramp layout. Use RampClear first.")
              (progn
                (setq painted (car (sr:style-owned (car pair)))
                      width (* (car (sr:style-dimensions painted)) (sr:unit-scale))
                      ramp-width (* (car (sr:style-dimensions (car (sr:style-owned (cadr pair))))) (sr:unit-scale))
                      spacing (sr:number "Gore chevron spacing (0 skips chevrons)" (sr:default 'gore-spacing) T))
                (setq plan (srj:ramp-markings plan width ramp-width spacing)
                      tag (srj:ramp-tag mode ma ra side stations))
                (srj:ramp-preview plan)
                (princ (strcat "\nPurple shows the main-road edge stripe interruption, stations "
                               (sr:length-summary (apply 'min (list (car stations) (cadr stations)))) " to "
                               (sr:length-summary (apply 'max (list (car stations) (cadr stations)))) "."))
                (initget "Build Cancel")
                (setq pick (getkword "\nRamp layout [Build/Cancel] <Cancel>: "))
                (redraw)
                (if (and (equal pick "Build") (srj:ramp-commit pair old plan width tag))
                  (princ (strcat "\n" mode " ramp pavement and markings built."))))))
          (princ "\nThe ramp's near edge must meet the main-road lane edge at the nose and lead away. Check taper and gore picks."))))))
  (princ)
)

(defun sr:prompt-appearance (appearance / scheme dimensions)
  (initget "Edges YellowDash DoubleYellow WhiteDash NoCenter")
  (setq scheme (getkword (strcat "\nAppearance [Edges/YellowDash/DoubleYellow/WhiteDash/NoCenter] <"
                                (car appearance) ">: ")))
  (if (null scheme) (setq scheme (car appearance)))
  (if (not (equal scheme "Edges"))
    (progn
      (initget "Keep Defaults Set")
      (setq dimensions
        (cond
          ((equal "Set" (setq dimensions (getkword "\nMarking dimensions [Keep/Defaults/Set] <Keep>: ")))
           (sr:prompt-marking-dimensions (sr:selected-marking-dimensions appearance)))
          ((equal "Defaults" dimensions) nil)
          (T (cadr appearance)))))
    (setq dimensions (cadr appearance)))
  (list scheme dimensions)
)

(defun c:SRSTYLE (/ axis model current appearance result scheme)
  (if (and (sr:ready-p)
           (or (= 0 (logand 2 (getvar "UNDOCTL")))
               (progn (princ "\nEnable UNDO (All) first.") nil))
           (setq axis (sr:pick-corridor)))
    (if (sr:model-valid-p (setq model (sr:model axis)))
      (progn
        (setq current (car (sr:style-owned (cdr (assoc 5 (entget axis)))))
              appearance (if current
                           (list (sr:style-scheme current) (sr:style-dimensions current))
                           (cadr (sr:active-cross-section))))
        (if (not (sr:selected-style appearance))
          (setq appearance (list "YellowDash" (cadr appearance))))
        (setq result (sr:configure-dialog nil appearance))
        (if (eq result 'unavailable)
          (setq result (list nil (sr:prompt-appearance appearance))))
        (if result
          (progn
            (setq appearance (cadr result) scheme (sr:selected-style appearance))
            (sr:style-change axis model scheme (sr:selected-marking-dimensions appearance)))))
      (princ "\nSelect the source alignment of a Smart Road corridor.")))
  (princ)
)

;; A draft segment holds its WCS endpoints, endpoint tangents and signed bulge.
(defun sr:draft-segment (start finish tangent / chord along turn end-tangent bulge)
  (setq chord (droad:unit-vec (mapcar '- finish start)))
  (if tangent
    (progn
      (setq along (srj:dot tangent chord) turn (srj:cross tangent chord))
      ;; The endpoint must be within the forward half-plane (up to a semicircle).
      (if (>= along -1e-10)
        (progn
          (setq bulge (/ turn (+ 1.0 (max 0.0 along)))
                end-tangent (droad:unit-vec (mapcar '- (srj:scaled chord (* 2.0 along)) tangent)))
          (if (< (abs bulge) 1e-8)
            (list start finish chord chord 0.0)
            (list start finish tangent end-tangent bulge)))))
    (list start finish chord chord 0.0))
)

(defun sr:draft-radius (segment / bulge)
  (setq bulge (abs (nth 4 segment)))
  (if (> bulge 0.0)
    (/ (* (distance (car segment) (cadr segment)) (+ 1.0 (* bulge bulge)))
       (* 4.0 bulge)))
)

(defun sr:draft-vertices (segments)
  (append
    (mapcar '(lambda (segment) (cons (car segment) (nth 4 segment))) segments)
    (list (cons (cadr (last segments)) 0.0)))
)

(defun sr:draft-arc-frame (start tangent normal signed-radius angle / along across)
  (setq along (sin angle) across (sin (* 0.5 angle)))
  (list (mapcar '+ start (srj:scaled tangent (* signed-radius along))
                        (srj:scaled normal (* 2.0 signed-radius across across)))
        (mapcar '+ (srj:scaled normal (cos angle)) (srj:scaled tangent (- along))))
)

;; Aim along the chord from START. Its angle is half the signed arc sweep.
;; Pointing past the normal on either side stops at a semicircle.
(defun sr:draft-radius-segment (start aim tangent radius / chord across sweep frame normal quarter)
  (setq chord (mapcar '- aim start) across (srj:cross tangent chord))
  (if (/= across 0.0)
    (setq sweep (* 2.0 (atan across (max 0.0 (srj:dot tangent chord))))))
  (if (and sweep (> (abs sweep) 4e-8))
    (progn
      (setq frame (sr:draft-arc-frame start tangent (sr:offset-direction nil tangent)
                    (if (< sweep 0.0) (- radius) radius) sweep)
            normal (cadr frame) quarter (* 0.25 sweep))
      (list start (car frame) tangent (list (cadr normal) (- (car normal)) 0.0)
            (/ (sin quarter) (cos quarter)))))
)

(defun sr:draft-arc-frames (segment radius envelope tolerance limit
                            / start tangent normal sweep signed-radius count slice index angle frames)
  (setq start (car segment) tangent (caddr segment)
        normal (sr:offset-direction nil tangent)
        sweep (* 4.0 (atan (nth 4 segment)))
        signed-radius (if (< sweep 0.0) (- radius) radius)
        count 1
        slice (sin (* 0.25 sweep)))
  ;; Subdivide by the sagitta of the outermost offset. Cap cursor preview work.
  (while (and (< count limit) (> (* 2.0 (+ radius envelope) slice slice) tolerance))
    (setq count (* 2 count) slice (sin (/ sweep (* 4.0 count)))))
  (setq index 1)
  (while (< index count)
    (setq angle (* sweep (/ (float index) count))
          frames (cons (sr:draft-arc-frame start tangent normal signed-radius angle) frames)
          index (1+ index)))
  frames
)

(defun sr:draft-geometry (segments profile limit / envelope tolerance left right incoming frames problem segment
                                                  start finish direction radius bulge arc-frames)
  (setq envelope (sr:profile-envelope profile) tolerance (sr:default 'chord-tolerance)
        left (sr:side-width profile 0) right (sr:side-width profile 1))
  (foreach segment segments
    (setq start (car segment) finish (cadr segment)
          direction (sr:offset-direction incoming (caddr segment))
          incoming (cadddr segment)
          radius (sr:draft-radius segment) bulge (nth 4 segment)
          arc-frames (if radius (sr:draft-arc-frames segment radius envelope tolerance limit))
          frames (append arc-frames (cons (list start direction) frames)))
    (if (null problem)
      (cond
        ((null direction)
         (setq problem (list "The highlighted bend is too sharp for the cross section." (list start finish))))
        ((and radius (<= radius (+ (if (> bulge 0.0) left right) (sr:tol 1e-8))))
         (setq problem (list "The highlighted arc is too tight for the inside road width."
                             (cons start (append (mapcar 'car (reverse arc-frames)) (list finish)))))))))
  (list (reverse (cons (list finish (sr:offset-direction incoming nil)) frames)) problem)
)

(defun sr:draft-strip-problem (frames profile / spine previous inner outer edge offset problem left right outline)
  (setq spine (mapcar 'car frames) previous 0.0 inner spine)
  (foreach edge (sr:profile-offsets profile)
    (if (null problem)
      (progn
        (setq offset (car edge)
              inner (if (< (* previous offset) 0.0) spine inner)
              outer (sr:draft-offset-path frames offset))
        (if (not (sr:strip-area inner outer (if (> offset 0.0) 1.0 -1.0)))
          (setq problem (list "The highlighted road boundaries overlap or fold."
                              (append inner (reverse outer) (list (car inner))))))
        (if (> offset 0.0) (setq left outer) (setq right outer))
        (setq previous offset inner outer))))
  (cond
    (problem)
    ((and left right
          (not (sr:outline-simple-p (setq outline (append left (reverse right))))))
     (list "The highlighted road outline crosses itself." (append outline (list (car outline))))))
)

(defun sr:road-sketch-preview (segments profile scheme dimensions verify
                              / geometry problem sr:preview-frames edge)
  (setq geometry (sr:draft-geometry segments profile (if verify 4096 128))
        sr:preview-frames (car geometry)
        problem (cond
                  ((cadr geometry))
                  (verify (sr:draft-strip-problem sr:preview-frames profile))))
  (sr:preview-path (mapcar 'car sr:preview-frames) (if problem 8 3))
  (if problem
    (sr:preview-path (cadr problem) 1)
    (progn
      (foreach edge (sr:profile-offsets profile)
        (sr:preview-path (sr:draft-offset-path sr:preview-frames (car edge)) 3))
      (if scheme
        (sr:road-style-preview nil (list (list 0.0 0.0 profile nil)) scheme dimensions))))
  problem
)

;; Sample bulges only for transient graphics. The saved HATCH and edge
;; markings retain exact arcs for printing and subsequent native CAD editing.
;; Junction footprint loops are closed implicitly. Each vertex is (point . bulge).
(defun srj:finish-vertex (origin direction x y bulge)
  (cons (sr:local origin direction x y) bulge)
)

(defun srj:template-corner-path (origin direction half stem corner inset quadrant
                                / sx sy inside tangent corner-bulge points index point vertices)
  (setq sx (car quadrant) sy (cadr quadrant) inside (- half inset) tangent (+ half corner)
        corner-bulge (- 1.0 (sqrt 2.0)))
  (setq points
    (append
      (list (list (* sx stem) (* sy inside)))
      (if (> corner 0.0)
        (list (list (* sx tangent) (* sy inside)) (list (* sx inside) (* sy tangent)))
        (list (list (* sx inside) (* sy inside))))
      (list (list (* sx inside) (* sy stem)))))
  ;; The four paths run counterclockwise overall; their corner arcs turn clockwise.
  (if (/= sx sy) (setq points (reverse points)))
  (setq index 0)
  (foreach point points
    (setq vertices
      (cons (srj:finish-vertex origin direction (car point) (cadr point)
              (if (and (> corner 0.0) (= index 1)) corner-bulge 0.0))
            vertices)
          index (1+ index)))
  (reverse vertices)
)

(defun srj:template-paths (kind origin direction half stem corner inset / quadrants bottom paths)
  (setq quadrants (if (equal kind "Cross") '((1 1) (-1 1) (-1 -1) (1 -1)) '((1 1) (-1 1)))
        paths (mapcar '(lambda (quad) (srj:template-corner-path origin direction half stem corner inset quad))
                      quadrants))
  (if (equal kind "Tee")
    (progn
      (setq bottom (- inset half))
      (append paths (list (list (srj:finish-vertex origin direction (- stem) bottom 0.0)
                                (srj:finish-vertex origin direction stem bottom 0.0)))))
    paths)
)

(defun srj:template-finish (kind origin direction width approach corner stripe-width / half stem stripes)
  (if (and (member kind '("Tee" "Cross")) (> width 0.0) (> approach 0.0)
           (>= corner 0.0) (< corner approach))
    (progn
      (setq half (* 0.5 width) stem (+ half approach))
      (if (and (> stripe-width 0.0) (< stripe-width half))
        (setq stripes (mapcar '(lambda (path) (cons nil path))
                        (srj:template-paths kind origin direction half stem corner (* 0.5 stripe-width)))))
      (list (cons 'loops (list (apply 'append (srj:template-paths kind origin direction half stem corner 0.0))))
            (cons 'stripes stripes))))
)

(defun srj:roundabout-paths (origin direction radius half stem / reach angle bulge next paths)
  (setq reach (sqrt (- (* radius radius) (* half half)))
        angle (/ (- (/ pi 2.0) (* 2.0 (atan half reach))) 4.0)
        bulge (/ (sin angle) (cos angle)))
  (repeat 4
    (setq next (list (- (cadr direction)) (car direction) 0.0)
          paths (cons
                  (list (srj:finish-vertex origin direction stem half 0.0)
                        (srj:finish-vertex origin direction reach half bulge)
                        (srj:finish-vertex origin next reach (- half) 0.0)
                        (srj:finish-vertex origin next stem (- half) 0.0))
                  paths)
          direction next))
  (reverse paths)
)

(defun srj:roundabout-island-loop (origin direction radius / bulge)
  (setq bulge (- 1.0 (sqrt 2.0)))
  (list (srj:finish-vertex origin direction radius 0.0 bulge)
        (srj:finish-vertex origin direction 0.0 (- radius) bulge)
        (srj:finish-vertex origin direction (- radius) 0.0 bulge)
        (srj:finish-vertex origin direction 0.0 radius bulge))
)

(defun srj:roundabout-finish (origin direction radius width opening approach stripe-width / half stem island inset stripes)
  (if (and (> radius 0.0) (> width 0.0) (> opening 0.0) (> approach 0.0)
           (sr:roundabout-fits-p radius width opening))
    (progn
      (setq half (* 0.5 opening) stem (+ radius approach) island (- radius width) inset (* 0.5 stripe-width))
      (if (and (> stripe-width 0.0) (< stripe-width half) (< stripe-width (* 0.5 width)))
        (setq stripes (append (mapcar '(lambda (path) (cons nil path))
                               (srj:roundabout-paths origin direction (- radius inset) (- half inset) stem))
                              (list (cons T (srj:roundabout-island-loop origin direction (+ island inset)))))))
      (list (cons 'loops (list (apply 'append (srj:roundabout-paths origin direction radius half stem))
                              (srj:roundabout-island-loop origin direction island)))
            (cons 'stripes stripes))))
)

(defun srj:turn-lane-finish (origin direction signed-width length approach stripe-width
                             / width sign end inset rise normal start join-offset join clipped loop stripe)
  (setq width (abs signed-width) sign (if (> signed-width 0.0) 1.0 -1.0) end (+ approach length))
  (if (and (> width 0.0) (> length 0.0) (> approach 0.0))
    (progn
      (setq loop (list (srj:finish-vertex origin direction 0.0 0.0 0.0)
                       (srj:finish-vertex origin direction end 0.0 0.0)
                       (srj:finish-vertex origin direction end signed-width 0.0)
                       (srj:finish-vertex origin direction approach signed-width 0.0)))
      ;; Paint only the outside. Keep the junction with a through lane unmarked.
      (if (and (> stripe-width 0.0) (< stripe-width width))
        (progn
          (setq inset (* 0.5 stripe-width)
                rise (/ width (float approach))
                normal (sqrt (+ 1.0 (* rise rise)))
                start (/ (* inset (+ 1.0 normal)) rise)
                join-offset (/ (* inset (- normal 1.0)) rise)
                join (+ approach join-offset))
          (if (> end (+ join join-offset))
            (setq stripe (list (srj:finish-vertex origin direction start (* sign inset) 0.0)
                               (srj:finish-vertex origin direction join (* sign (- width inset)) 0.0)
                               (srj:finish-vertex origin direction end (* sign (- width inset)) 0.0)))
            (progn
              ;; An angled stroke must end shy of the approach cap by its X overshoot.
              (setq clipped (- end (* inset (/ rise normal))))
              (if (> clipped start)
                (setq stripe (list (srj:finish-vertex origin direction start (* sign inset) 0.0)
                                   (srj:finish-vertex origin direction clipped
                                     (* sign (- (* rise clipped) (* inset normal))) 0.0))))))))
      (list (cons 'loops (list (if (> sign 0.0) loop (reverse loop))))
            (cons 'stripes (if stripe (list (cons nil stripe)))))))
)

(defun srj:finish-preview-points (vertices closed / start finish bulge chord turn tangent segment result frame)
  (if closed (setq vertices (append vertices (list (car vertices)))))
  (while (cdr vertices)
    (setq start (caar vertices) finish (caadr vertices) bulge (cdar vertices)
          result (cons start result))
    (if (/= bulge 0.0)
      (progn
        (setq chord (droad:unit-vec (mapcar '- finish start))
              turn (* -2.0 (atan bulge))
              tangent (sr:local '(0.0 0.0 0.0) chord (cos turn) (sin turn))
              segment (list start finish tangent nil bulge))
        (foreach frame (reverse (sr:draft-arc-frames segment (sr:draft-radius segment) 0.0
                                  (sr:default 'chord-tolerance) 128))
          (setq result (cons (car frame) result)))))
    (setq vertices (cdr vertices)))
  (reverse (cons (caar vertices) result))
)

(defun srj:finish-preview (plan / loop stripe)
  (foreach loop (cdr (assoc 'loops plan))
    (sr:preview-path (srj:finish-preview-points loop T) 3))
  (foreach stripe (cdr (assoc 'stripes plan))
    (sr:preview-path (srj:finish-preview-points (cdr stripe) (car stripe)) 7))
  (if (null (cdr (assoc 'stripes plan)))
    (princ "\nThe selected width does not fit these edges. The preview shows pavement only."))
)

(defun srj:finish-write (plan width / stripes stripe fill-layer mark-layer
                                   sr:appearance-owner sr:appearance-hatches sr:appearance-lines)
  (if (= 0 (getvar "FILLMODE"))
    (progn (princ "\nSet FILLMODE to 1 and REGEN before painting.") (exit)))
  (setq stripes (cdr (assoc 'stripes plan))
        fill-layer (sr:style-layer "SR-FILL-ASPHALT" '(57 61 65))
        mark-layer (if stripes (sr:style-layer "SR-JUNCTION-MARK" '(248 247 240)))
        sr:appearance-lines (if stripes (ssadd)))
  (sr:style-solid-loops (cdr (assoc 'loops plan)) fill-layer)
  (foreach stripe stripes
    (sr:write-style-line (cdr stripe) width mark-layer nil nil (car stripe)))
  (if sr:appearance-lines (vl-cmdf "_.DRAWORDER" sr:appearance-lines "" "_Front"))
)

(defun sr:road-style-preview (axis spans sr:appearance-scheme sr:appearance-dimensions
                              / sr:appearance-preview)
  (setq sr:appearance-preview T)
  (sr:style-spans axis spans)
)

(defun sr:draft-snap-modes (mask / item modes)
  (if (= 0 (logand mask 16384))
    (foreach item '((1 . "_end") (2 . "_mid") (4 . "_cen") (8 . "_nod")
                    (16 . "_qua") (32 . "_int") (64 . "_ins") (2048 . "_app"))
      (if (/= 0 (logand mask (car item)))
        (setq modes (if modes (strcat modes "," (cdr item)) (cdr item))))))
  modes
)

(defun sr:draft-point (point elevation / mask modes snapped)
  (setq mask (getvar "OSMODE")
        modes (sr:draft-snap-modes mask)
        snapped (cond
                  ((if modes (osnap point modes)))
                  ((= 512 (logand mask (+ 16384 512))) (osnap point "_nea")))
        point (trans (if snapped snapped point) 1 0))
  (list (car point) (cadr point) elevation)
)

(defun sr:road-sketch (section)
  (sr:sketch-alignment section nil)
)

(defun sr:sketch-alignment (section lane-mode / profile appearance scheme dimensions
                        start current end pending event key arc segment shown problem done tolerance moving radius tangent updated)
  (setq profile (car section)
        appearance (cadr section)
        scheme (sr:selected-style appearance)
        dimensions (sr:selected-marking-dimensions appearance))
  (if (setq start (getpoint "\nStart of alignment: "))
    (progn
      (setq start (trans start 1 0) end start tolerance (sr:tol 1e-6))
      (princ "\nClick to add segments. [A]rc/[L]ine, [P]rofile, Backspace to remove, Enter to review, Esc to cancel.")
      (while (not done)
        (setq event (grread T 15 0) key (cadr event))
        (cond
          ((member (car event) '(3 5))
           (setq current (sr:draft-point key (caddr start))
                 moving (> (distance end current) tolerance)
                 tangent (if arc (cadddr (car pending)))
                 segment (if moving
                           (if radius
                             (sr:draft-radius-segment end current tangent radius)
                             (sr:draft-segment end current tangent))))
           (if (and segment radius (<= (distance end (cadr segment)) tolerance))
             (setq segment nil))
           (setq shown (if segment (cons segment pending) pending))
           (redraw)
           (setq problem (if shown (sr:road-sketch-preview (reverse shown) profile scheme dimensions nil)))
           (cond
             ((and arc moving (not segment))
              (sr:preview-path (list end current) 1)
              (if (= 3 (car event))
                (princ (if radius
                         "\nAim to either side of the starting tangent to set an arc sweep."
                         "\nPick an arc endpoint ahead of the starting tangent (up to a semicircle)."))))
             ((and segment (= 3 (car event)))
              (if (and radius problem)
                (princ (strcat "\n" (car problem) " Pick the other side or press R to change the radius."))
                (setq pending shown end (cadr segment))))))
          ((= 2 (car event))
           (cond
             ((member key '(13 32))
              (redraw)
              (if (null pending)
                (princ "\nAdd at least one segment before reviewing the road.")
                (if (setq problem (sr:road-sketch-preview (reverse pending) profile scheme dimensions T))
                  (princ (strcat "\n" (car problem) " Press P to revise the cross section or Backspace to revise the alignment."))
                  (setq done T))))
             ((= key 27) (setq pending nil done T) (redraw))
             ((and (= key 8) pending)
              (setq pending (cdr pending) end (if pending (cadar pending) start)
                    arc (and arc pending))
              (if (and radius (not arc)) (progn (grtext) (setq radius nil)))
              (redraw)
              (if pending (sr:road-sketch-preview (reverse pending) profile scheme dimensions nil)))
             ((member key '(65 97))
              (if radius (grtext))
              (setq radius nil)
              (if pending
                (progn (setq arc T) (princ "\nArc: pick an endpoint or press R for a fixed radius."))
                (princ "\nDraw a line first to set the starting tangent.")))
             ((member key '(82 114))
              (if arc
                (progn
                  (redraw)
                  (if (setq radius (sr:number "Arc radius" radius nil))
                    (progn
                      (grtext -1 (strcat "Radius " (sr:length-summary radius)))
                      (princ (strcat "\nRadius " (sr:length-summary radius)
                        ". Aim to choose the side and sweep. Click to place, A for endpoint mode."))))
                  (sr:road-sketch-preview (reverse pending) profile scheme dimensions nil))
                (princ "\nSwitch to Arc with A before entering a radius.")))
             ((member key '(80 112))
              (redraw)
              (if (setq updated (if lane-mode (sr:lane-configure section) (sr:configure-section profile appearance)))
                (progn
                  (setq section updated profile (car section) appearance (cadr section)
                        scheme (sr:selected-style appearance)
                        dimensions (sr:selected-marking-dimensions appearance))
                  (princ "\nCross section updated for this road.")))
              (if radius (grtext -1 (strcat "Radius " (sr:length-summary radius))))
              (if (and pending (setq problem (sr:road-sketch-preview (reverse pending) profile scheme dimensions T)))
                (princ (strcat "\n" (car problem) " Press P to revise the cross section or Backspace to revise the alignment."))))
             ((member key '(76 108))
              (if radius (grtext))
              (setq arc nil radius nil)
              (princ "\nLine: pick the next point."))))))
      (if radius (grtext))
      (if pending (list (reverse pending) section))))
)

(defun sr:create-road-section (mode / active choice)
  (if (and (not (equal mode "Draw")) (setq active (sr:active-cross-section)))
    (progn
      (princ "\nActive cross section:")
      (sr:profile-summary (car active))
      (princ (strcat "\nAppearance: " (car (cadr active))))
      (initget "Configure Active")
      (setq choice (getkword "\nCross section [Configure/Active] <Active>: "))
      (if (equal choice "Configure")
        (sr:configure-section (car active) (cadr active))
        active))
    (sr:configure-current-section))
)

(defun sr:create-road (mode / *error* section profile appearance filter selection axes skipped sketch draft
                             scheme dimensions total axis sr:previewing)
  (defun *error* (msg)
    (if (equal mode "Draw") (grtext))
    (redraw)
    (if (and msg (not (wcmatch (strcase msg) "*CANCEL*,*QUIT*,*BREAK*")))
      (princ (strcat "\nCreate Road: " msg)))
    (princ))
  (if (and (sr:ready-p) (= 0 (logand 2 (getvar "UNDOCTL"))))
    (progn
      (setq filter '((0 . "LINE,ARC,LWPOLYLINE") (410 . "Model")))
      (if (not (equal mode "Draw")) (setq selection (ssget "_I" filter)))
      (if (setq section (sr:create-road-section mode))
        (progn
          (if (null mode)
            (progn
              (initget "Draw Select")
              (setq mode (getkword "\nAlignment [Draw/Select] <Select>: "))))
          (if (not (equal mode "Draw"))
            (if (or selection (setq selection (ssget filter)))
              (setq axes (sr:quick-axes selection)
                    skipped (- (sslength selection) (length axes)))))
          (if (and skipped (> skipped 0))
            (princ (strcat "\nSkipped " (itoa skipped) " managed, locked or unsuitable alignments.")))
          (if (or (equal mode "Draw") axes)
            (progn
              (if (and (equal mode "Draw") (setq sketch (sr:road-sketch section)))
                (setq draft (car sketch) section (cadr sketch)))
              (setq profile (car section) appearance (cadr section)
                    scheme (sr:selected-style appearance)
                    dimensions (sr:selected-marking-dimensions appearance))
              (if (or draft axes)
                (progn
                  (setq total (+ (sr:side-width profile 0) (sr:side-width profile 1)))
                  (princ (strcat "\n" (itoa (if draft 1 (length axes)))
                    " road(s), total width per road " (sr:length-summary total) "."))
                  (if (null draft)
                    (progn
                      (setq sr:previewing T)
                      (foreach axis axes
                        (sr:render axis (list profile nil))
                        (if scheme
                          (sr:road-style-preview axis (sr:spans axis (list profile nil)) scheme dimensions)))
                      (setq sr:previewing nil)))
                  (initget "Build Cancel")
                  (if (equal "Build" (getkword "\n[Build/Cancel] <Cancel>: "))
                    (progn
                      (redraw)
                      (if (sr:build-roads axes draft profile scheme dimensions)
                        (progn
                          (sr:remember-cross-section section)
                          (princ (strcat "\nCreated " (itoa (if draft 1 (length axes))) " road corridor(s)."))))))
                  (redraw)))))))))
  (princ)
)

(defun c:SRDRAWROAD () (sr:create-road "Draw"))
(defun c:SRBUILDROAD () (sr:create-road "Select"))
(defun c:SRCREATEROAD () (sr:create-road nil))

;; The existing renderer uses offsets from an alignment. Two equal halves form
;; one lane centered on the alignment; omit the stripe at their shared center.
(defun sr:lane-section (width appearance / half)
  (setq half (list (list "Lane" (* 0.5 width))))
  (list (list half half)
        (list (if (sr:selected-style appearance) "NoCenter" "Edges") (cadr appearance)))
)

(defun sr:lane-configure (section / width)
  (setq width (+ (sr:side-width (car section) 0) (sr:side-width (car section) 1)))
  (sr:lane-section (sr:number "Lane width" width nil) (cadr section))
)

(defun sr:lane-template-section (/ active band)
  (setq active (sr:current-cross-section)
        band (assoc "Lane" (append (caar active) (cadar active))))
  (sr:lane-section (if band (cadr band) (sr:default 'lane-width)) (cadr active))
)

(defun sr:lane-data (axis)
  (if axis (cdadr (assoc -3 (entget axis '("SR-LANE")))))
)

(defun sr:lane-link-width (axis / model profile left right)
  (if (and (equal "Link" (cdr (assoc 1000 (sr:lane-data axis))))
           (not (srj:tee-record axis))
           (sr:model-valid-p (setq model (sr:model axis)))
           (null (cadr model)))
    (progn
      (setq profile (car model) left (car profile) right (cadr profile))
      (if (and (= 1 (length left) (length right))
               (equal "Lane" (caar left)) (equal (car left) (car right) (sr:tol 1e-8)))
        (* 2.0 (cadar left)))))
)

;; An attachment is (axis station side band-index). Side -1 denotes a
;; standalone Draw Lane centerline; old connectors omit side and band-index.
(defun sr:lane-attachment-section (attachment / axis model span bands band index offset)
  (setq axis (car attachment) index (cadddr attachment))
  (cond
    ((or (null (caddr attachment)) (= -1 (caddr attachment)))
     (if (setq band (sr:lane-link-width axis))
       (list band 0.0)))
    ((and (sr:model-valid-p (setq model (sr:model axis)))
          (setq span (sr:span-at-station (srj:tee-spans axis model) (cadr attachment)))
          (setq bands (nth (caddr attachment) (sr:profile-at-station span (cadr attachment))))
          (setq band (nth index bands)) (equal "Lane" (car band)))
     (setq offset (* 0.5 (cadr band)))
     (repeat index
       (setq offset (+ offset (cadar bands)) bands (cdr bands)))
     (list (cadr band) (if (= 0 (caddr attachment)) offset (- offset)))))
)

(defun sr:lane-nearest (axis station pick / model span profile side bands index offset band center gap best attachment)
  (if (and (sr:model-valid-p (setq model (sr:model axis)))
           (setq span (sr:span-at-station (srj:tee-spans axis model) station)))
    (progn
      (setq profile (sr:profile-at-station span station))
      (foreach side '(0 1)
        (setq bands (nth side profile) offset 0.0 index 0)
        (foreach band bands
          (if (equal "Lane" (car band))
            (progn
              (setq center (+ offset (* 0.5 (cadr band)))
                    gap (distance pick (sr:offset-at axis station (if (= 0 side) center (- center)))))
              (if (or (null best) (< gap best))
                (setq best gap attachment (list axis station side index)))))
          (setq offset (+ offset (cadr band)) index (1+ index))))))
  attachment
)

(defun sr:lane-pick (prompt / hit axis station attachment)
  (while (and (not attachment) (setq hit (entsel prompt)))
    (if (and (setq axis (sr:corridor-source (car hit)))
             (sr:model-valid-p (sr:model axis))
             (not (equal "Connector" (cdr (assoc 1000 (sr:lane-data axis)))))
             (droad:planar-center-p axis)
             (not (vlax-curve-isClosed axis))
             (setq station (sr:station-at-pick axis (cadr hit))))
      (setq attachment
        (if (sr:lane-link-width axis)
          (list axis station -1 -1)
          (sr:lane-nearest axis station (trans (cadr hit) 1 0)))))
    (if (not attachment)
      (princ "\nSelect a Draw Lane link or click on a Lane band of an open Smart Road corridor.")))
  attachment
)

;; At a vertex, use the arriving segment on the source and the departing
;; segment on the destination. Both vectors point in increasing station order.
(defun sr:lane-frame (attachment source / axis station length parameter endpoint derivative section)
  (setq axis (car attachment) station (cadr attachment) length (sr:length axis))
  (if (and (<= 0.0 station length) (setq section (sr:lane-attachment-section attachment)))
    (progn
      (setq parameter (vlax-curve-getParamAtDist axis station)
            endpoint (vlax-curve-getEndParam axis)
            parameter (cond
                        ((equal station 0.0 (sr:tol 1e-8)) (min endpoint 1e-8))
                        ((equal station length (sr:tol 1e-8)) (max 0.0 (- endpoint 1e-8)))
                        (source (max 0.0 (- parameter 1e-8)))
                        (T (min endpoint (+ parameter 1e-8))))
            derivative (vlax-curve-getFirstDeriv axis parameter))
      (if (and derivative (> (srj:dot derivative derivative) 1e-20))
        (list (sr:offset-at axis station (cadr section)) (droad:unit-vec derivative)))))
)

(defun sr:lane-handle-length (direction chord distance)
  ;; MULTRA's circular-arc approximation h = 2d/[3(1+cos(alpha))].
  ;; Cap the reach at its 120-degree value to avoid unbounded handles.
  (/ (* 2.0 distance) (* 3.0 (max 0.5 (+ 1.0 (srj:dot direction chord)))))
)

;; Return endpoints of accepted subcurves; the caller supplies the first point.
;; Testing both control points also catches S curves whose midpoint lies on the chord.
(defun sr:lane-bezier-tail (a b c d tolerance depth minimum-splits / ab bc cd abc bcd midpoint left right)
  (cond
    ((and (<= minimum-splits 0) (<= (distance b (sr:interpolate a d (/ 1.0 3.0))) tolerance)
          (<= (distance c (sr:interpolate a d (/ 2.0 3.0))) tolerance))
     (list d))
    ((> depth 0)
     (setq ab (sr:interpolate a b 0.5) bc (sr:interpolate b c 0.5) cd (sr:interpolate c d 0.5)
           abc (sr:interpolate ab bc 0.5) bcd (sr:interpolate bc cd 0.5)
           midpoint (sr:interpolate abc bcd 0.5))
     (if (and (setq left (sr:lane-bezier-tail a ab abc midpoint tolerance (1- depth) (1- minimum-splits)))
              (setq right (sr:lane-bezier-tail midpoint bcd cd d tolerance (1- depth) (1- minimum-splits))))
       (append left right))))
)

(defun sr:lane-tangent-ends (start points finish entry leaving / first-stub last-stub)
  ;; Match the two link directions exactly at the footprint's two seams.
  ;; There are at least four sampled segments, so the two stubs are distinct.
  (setq first-stub (srj:dot (mapcar '- (car points) start) entry)
        last-stub (srj:dot (mapcar '- finish (cadr (reverse points))) leaving))
  (if (and (> first-stub (sr:tol 1e-6)) (> last-stub (sr:tol 1e-6)))
    (append (list (mapcar '+ start (srj:scaled entry first-stub)))
            (srj:prefix (cdr points) (- (length points) 3))
            (list (mapcar '- finish (srj:scaled leaving last-stub)) finish)))
)

(defun sr:lane-connector-draft (entry departure / a d chord gap b c points previous point draft valid)
  (setq a (car entry) d (car departure)
        chord (mapcar '- d a) gap (distance a d))
  (if (and (> gap (sr:tol 1e-6)) (equal (caddr a) (caddr d) (sr:tol 1e-8)))
    (progn
      (setq chord (srj:scaled chord (/ 1.0 gap))
            b (mapcar '+ a (srj:scaled (cadr entry) (sr:lane-handle-length (cadr entry) chord gap)))
            c (mapcar '- d (srj:scaled (cadr departure) (sr:lane-handle-length (cadr departure) chord gap)))
            points (sr:lane-bezier-tail a b c d (* 0.25 (sr:default 'chord-tolerance)) 10 2)
            points (if points (sr:lane-tangent-ends a points d (cadr entry) (cadr departure)))
            previous a valid T)
      (foreach point points
        (if (> (distance previous point) (sr:tol 1e-6))
          (setq draft (cons (sr:draft-segment previous point nil) draft))
          (setq valid nil))
        (setq previous point))
      (if valid (reverse draft))))
)

(defun sr:lane-side-and-band (attachment)
  (if (cddr attachment) (cddr attachment) '(-1 -1))
)

(defun sr:lane-connector-tag (from to)
  (append (list "SR-LANE" '(1000 . "Connector")
                (cons 1005 (cdr (assoc 5 (entget (car from)))))
                (cons 1005 (cdr (assoc 5 (entget (car to)))))
                (cons 1040 (float (cadr from))) (cons 1040 (float (cadr to))))
          (mapcar '(lambda (value) (cons 1070 value))
                  (append (sr:lane-side-and-band from) (sr:lane-side-and-band to))))
)

(defun sr:lane-tag-bands (data / bands)
  (setq bands (srj:ramp-values 1070 data))
  (if (= 4 (length bands)) bands '(-1 -1 -1 -1))
)

(defun sr:lane-duplicate-p (tag replaced / selection index entity data found handles stations bands)
  (setq handles (srj:ramp-values 1005 (cdr tag))
        stations (sr:extent (cdr tag)) bands (sr:lane-tag-bands (cdr tag)))
  (if (and (tblsearch "APPID" "SR-LANE")
           (setq selection (ssget "_X" '((410 . "Model") (-3 ("SR-LANE"))))))
    (progn
      (setq index 0.0)
      (while (and (not found) (< index (sslength selection)))
        (setq entity (ssname selection index) index (1+ index) data (sr:lane-data entity))
        (if (and (not (eq replaced entity)) (equal "Connector" (cdr (assoc 1000 data)))
                 (equal handles (srj:ramp-values 1005 data))
                 (equal stations (sr:extent data) (sr:tol 1e-6))
                 (equal bands (sr:lane-tag-bands data)))
          (setq found T)))))
  found
)

(defun sr:lane-owned-corridor (axis / owner)
  (setq owner (cdr (assoc 5 (entget axis))))
  (cons axis (append (sr:old-edges owner) (sr:style-owned owner)))
)

(defun sr:lane-connector-build (from to replaced / width target-width entry departure appearance current
                                                   section profile draft scheme dimensions problem tag)
  (cond
    ((eq (car from) (car to))
     (princ "\nChoose two different lane links."))
    ((not (and (setq width (car (sr:lane-attachment-section from)))
               (setq target-width (car (sr:lane-attachment-section to)))))
     (princ "\nThe selected lane no longer exists at an attachment station. Select the lanes again."))
    ((not (equal width target-width (sr:tol 1e-6)))
     (princ "\nThe selected lanes have different widths. Choose two Lane bands of the same width."))
    ((not (and (setq entry (sr:lane-frame from T)) (setq departure (sr:lane-frame to nil))
               (setq draft (sr:lane-connector-draft entry departure))))
     (princ "\nCould not form a tangent connector. Use separated attachments on the same level and check both link directions."))
    ((sr:lane-duplicate-p (setq tag (sr:lane-connector-tag from to)) replaced)
     (princ "\nA connector already joins these links at the selected stations."))
    (T
     (setq appearance (cadr (sr:current-cross-section)))
     (if replaced
       (setq current (car (sr:style-owned (cdr (assoc 5 (entget replaced)))))
             appearance (if current (list "NoCenter" (sr:style-dimensions current)) '("Edges" nil))))
     (setq section (sr:lane-section width appearance)
           profile (car section) appearance (cadr section)
           scheme (sr:selected-style appearance) dimensions (sr:selected-marking-dimensions appearance)
           problem (sr:road-sketch-preview draft profile scheme dimensions T))
     (if problem
       (princ (strcat "\n" (car problem) " Pick stations farther apart or adjust the links."))
       (progn
         (initget "Build Cancel")
         (if (equal "Build" (getkword "\nConnector preview [Build/Cancel] <Cancel>: "))
           (progn
             (redraw)
             (if (sr:build-road-batch nil draft profile scheme dimensions tag
                    (if replaced (sr:lane-owned-corridor replaced)))
               (princ "\nLane connector built."))))))))
  (redraw)
)

(defun sr:lane-rebuild (/ axis owner data handles stations bands from to)
  (if (and (setq axis (sr:pick-corridor)) (equal "Connector" (cdr (assoc 1000 (setq data (sr:lane-data axis))))))
    (progn
      (setq owner (cdr (assoc 5 (entget axis)))
            handles (srj:ramp-values 1005 data) stations (sr:extent data) bands (sr:lane-tag-bands data)
            from (if (car handles) (handent (car handles)))
            to (if (cadr handles) (handent (cadr handles))))
      (cond
        ((or (srj:tee-record axis) (srj:ramp-links owner) (sr:transit-owned owner))
         (princ "\nClear the junction, ramp or transit attachments before replacing this connector."))
        ((and from to (= 2 (length stations)))
         (sr:lane-connector-build
           (list from (car stations) (car bands) (cadr bands))
           (list to (cadr stations) (caddr bands) (cadddr bands)) axis))
        (T (princ "\nThe original lane links are unavailable."))))
    (princ "\nSelect a Draw Lane connector."))
)

(defun c:SRDRAWLANE (/ *error* mode section sketch draft from to)
  (defun *error* (message)
    (grtext)
    (redraw)
    (if (and message (not (wcmatch (strcase message) "*CANCEL*,*QUIT*,*BREAK*")))
      (princ (strcat "\nDraw Lane: " message)))
    (princ))
  (if (and (sr:ready-p) (= 0 (logand 2 (getvar "UNDOCTL"))))
    (progn
      (initget "Link Connector Rebuild")
      (setq mode (getkword "\nDraw Lane [Link/Connector/Rebuild] <Link>: "))
      (cond
        ((equal mode "Rebuild") (sr:lane-rebuild))
        ((equal mode "Connector")
         (if (and (setq from (sr:lane-pick "\nPick the source lane at the departure point: "))
                  (setq to (sr:lane-pick "\nPick the destination lane at the arrival point: ")))
           (sr:lane-connector-build from to nil)))
        (T
         (setq section (sr:lane-configure (sr:lane-template-section)))
         (if (setq sketch (sr:sketch-alignment section T))
           (progn
             (setq draft (car sketch) section (cadr sketch))
             (initget "Build Cancel")
             (if (equal "Build" (getkword "\nLane preview [Build/Cancel] <Cancel>: "))
               (progn
                 (redraw)
                 (if (sr:build-road-batch nil draft (car section) (sr:selected-style (cadr section))
                        (sr:selected-marking-dimensions (cadr section)) '("SR-LANE" (1000 . "Link")) nil)
                   (princ "\nLane link built."))))
             (redraw)))))))
  (princ)
)

(vl-catch-all-apply 'droad:toolbar (list nil))
(vl-catch-all-apply 'droad:hide-toolbar nil)
(princ "\nSmart Road loaded. Use the Smart Road ribbon or SRDRAWROAD, SRBUILDROAD, SRPROFILE.")
(princ)
