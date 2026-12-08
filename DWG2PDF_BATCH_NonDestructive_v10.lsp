;;; ---------------------------------------------------------------------------
;;; DWG2PDF - Detect all pages of the open drawing and make ONE black & white
;;;           multi-page PDF (one PDF page per detected drawing page)
;;;
;;; ALSO (same file): Setup1 (monochrome.ctb, A3 full bleed) can be applied
;;;   to generated page layouts. User-created layouts, including Layout1, are kept.
;;;
;;; Usage : open the drawing (it must be saved once), type DWG2PDF
;;; Output: <drawing name>.pdf  in the folder of the DWG file
;;;
;;; How pages are detected (automatic; sizes / gaps may differ). Candidates:
;;;   R) outermost rectangular polylines (frame drawn with lines, not a block)
;;;      - the candidate that covers the largest area wins
;;;   A) objects on a layer whose name contains BORDER, FRAME, SHEET, TITLE
;;;      or PAGE are taken as page frames;
;;;   B) otherwise the block that is inserted most often / covers the largest
;;;      area (the title-block frame, any scale or position) is used;
;;;   C) otherwise all objects are merged and separated by empty gaps;
;;;   D) if nothing is found you are asked to pick ONE frame object, and all
;;;      objects on its layer are used.
;;;   Pages are ordered in rows (top to bottom), left to right in each row.
;;;
;;; How the PDF is made:
;;;   one generated layout per page (viewport fitted exactly on the page,
;;;   monochrome plot style; paper size selection follows the settings below).
;;;   Existing valid generated layouts are reused; user layouts are preserved.
;;; ---------------------------------------------------------------------------

(vl-load-com)

;; APPLOAD does not expose a reliable source pathname to AutoLISP.
;; For each batch run, the command therefore asks the user to select this LSP
;; again after choosing the root folder.

;; ---- setting ---------------------------------------------------------------
;; "A3" (or A4 / A2 / A1 / A0) : ALL pages are printed on this paper size.
;; nil : proportional - the smallest page on A3, bigger pages on bigger paper.
(setq p2p:paper "A3")
;; T  : generated layouts stay in the drawing and are reused on later runs.
;; nil: only layouts created during the current run are deleted after plotting;
;;      pre-existing layouts are never deleted.
(setq p2p:keep T)
;; Plot style used ONLY while the PDF is made. It is built into this file (the
;; settings of your monochrome.ctb: every colour -> black, line weight 0.05 mm,
;; screening 100 %). It is written to the AutoCAD "Plot Styles" folder under this
;; name for the time of the plot and deleted afterwards; the layouts of the drawing
;; get their original plot style back, so the drawing is not changed by it.
(setq p2p:ctbname "P2P_monochrome.ctb")
;; ---------------------------------------------------------------------------

;; ---------------------------------------------------------------- helpers --

(defun p2p:bs (p) (vl-string-translate "/" "\\" p))

(defun p2p:del (p) (if (findfile p) (vl-file-delete p)))

(defun p2p:restore ()
  (if p2p:oe (setvar "cmdecho" p2p:oe))
  (if p2p:oo (setvar "osmode" p2p:oo))
  (if p2p:of (setvar "filedia" p2p:of))
  (if p2p:ob (setvar "backgroundplot" p2p:ob))
  (setq p2p:oe nil p2p:oo nil p2p:of nil p2p:ob nil)
)

;; delete the temporary layouts
(defun p2p:cleanup (/ doc lays)
  (if p2p:made
    (progn
      (vl-catch-all-apply
        '(lambda ()
           (setq doc  (vla-get-ActiveDocument (vlax-get-acad-object))
                 lays (vla-get-Layouts doc))
           (setvar "ctab" "Model")
           (foreach ln p2p:made
             (vl-catch-all-apply
               '(lambda () (vla-Delete (vla-Item lays ln))) nil)
           )
         ) nil)
      (setq p2p:made nil)
    )
  )
)

(defun p2p:err (msg / k)
  (setq k 0)
  (if p2p:ctbfile (progn (p2p:del p2p:ctbfile) (setq p2p:ctbfile nil)))
  (while (and (> (getvar "cmdactive") 0) (< k 5))
    (command)
    (setq k (1+ k))
  )
  (p2p:cleanup)
  (p2p:restore)
  (if (not (member msg '("Function cancelled" "quit / exit abort")))
    (princ (strcat "\nError: " msg))
  )
  (setq *error* p2p:olderr)
  (princ)
)

;; ------------------------------------------------------- page detection ----

;; names (upper case) of layers that are off or frozen
(defun p2p:hidden (/ d r)
  (setq d (tblnext "layer" T))
  (while d
    (if (or (< (cdr (assoc 62 d)) 0)
            (= 1 (logand 1 (cdr (assoc 70 d)))))
      (setq r (cons (strcase (cdr (assoc 2 d))) r))
    )
    (setq d (tblnext "layer"))
  )
  r
)

;; ---- bounding boxes in pure AutoLISP (no ActiveX needed) -------------------

(defun p2p:ptsbox (pts)
  (if pts
    (list (apply 'min (mapcar 'car pts))
          (apply 'min (mapcar 'cadr pts))
          (apply 'max (mapcar 'car pts))
          (apply 'max (mapcar 'cadr pts)))
  )
)

;; bounding box of the geometry of a block definition (cached)
(defun p2p:blkbox (name depth / c bd e ty bx boxes)
  (if (setq c (assoc name p2p:bc))
    (cdr c)
    (progn
      (if (and (< depth 4) (setq bd (tblsearch "block" name)))
        (progn
          (setq e (cdr (assoc -2 bd)))
          (while e
            (setq ty (cdr (assoc 0 (entget e))))
            (if (not (member ty '("ATTDEF" "ATTRIB" "ENDBLK" "SEQEND")))
              (if (setq bx (p2p:ebox e (1+ depth)))
                (setq boxes (cons bx boxes))
              )
            )
            (setq e (entnext e))
          )
          (if boxes (setq bx (p2p:union boxes)) (setq bx nil))
        )
        (setq bx nil)
      )
      (setq p2p:bc (cons (cons name bx) p2p:bc))
      bx
    )
  )
)

;; bounding box of an INSERT (scale, rotation and block base point applied)
(defun p2p:insbox (ed depth / name bb bd base ins sx sy rot ca sa pts dx dy c)
  (setq name (cdr (assoc 2 ed))
        bb   (p2p:blkbox name depth))
  (if bb
    (progn
      (setq bd   (tblsearch "block" name)
            base (cdr (assoc 10 bd))
            ins  (cdr (assoc 10 ed))
            sx   (if (assoc 41 ed) (cdr (assoc 41 ed)) 1.0)
            sy   (if (assoc 42 ed) (cdr (assoc 42 ed)) 1.0)
            rot  (if (assoc 50 ed) (cdr (assoc 50 ed)) 0.0)
            ca   (cos rot)
            sa   (sin rot))
      (foreach c (list (list (car bb) (cadr bb)) (list (caddr bb) (cadr bb))
                       (list (caddr bb) (nth 3 bb)) (list (car bb) (nth 3 bb)))
        (setq dx (* (- (car c) (car base)) sx)
              dy (* (- (cadr c) (cadr base)) sy)
              pts (cons (list (+ (car ins) (- (* dx ca) (* dy sa)))
                              (+ (cadr ins) (+ (* dx sa) (* dy ca))))
                        pts))
      )
      (p2p:ptsbox pts)
    )
  )
)

;; bounding box (minx miny maxx maxy) of one entity, nil if unknown
(defun p2p:ebox (en depth / ed ty pts c r v)
  (setq ed (entget en)
        ty (cdr (assoc 0 ed)))
  (cond
    ((= ty "LINE")
     (setq pts (list (cdr (assoc 10 ed)) (cdr (assoc 11 ed)))))
    ((= ty "LWPOLYLINE")
     (setq pts (mapcar 'cdr (vl-remove-if-not '(lambda (x) (= (car x) 10)) ed))))
    ((member ty '("CIRCLE" "ARC"))
     (setq c (cdr (assoc 10 ed)) r (cdr (assoc 40 ed))
           pts (list (list (- (car c) r) (- (cadr c) r))
                     (list (+ (car c) r) (+ (cadr c) r)))))
    ((= ty "ELLIPSE")
     (setq c (cdr (assoc 10 ed)) v (cdr (assoc 11 ed))
           r (sqrt (+ (* (car v) (car v)) (* (cadr v) (cadr v))))
           pts (list (list (- (car c) r) (- (cadr c) r))
                     (list (+ (car c) r) (+ (cadr c) r)))))
    ((member ty '("SOLID" "TRACE"))
     (setq pts (mapcar 'cdr (vl-remove-if-not
                  '(lambda (x) (member (car x) '(10 11 12 13))) ed))))
    ((= ty "SPLINE")
     (setq pts (mapcar 'cdr (vl-remove-if-not '(lambda (x) (= (car x) 10)) ed))))
    ((= ty "POLYLINE")
     (setq v (entnext en))
     (while (and v (= (cdr (assoc 0 (entget v))) "VERTEX"))
       (setq pts (cons (cdr (assoc 10 (entget v))) pts))
       (setq v (entnext v))
     ))
    ((= ty "POINT")
     (setq pts (list (cdr (assoc 10 ed)))))
    ((and (= depth 0) (member ty '("TEXT" "MTEXT")))
     (setq pts (list (cdr (assoc 10 ed)))))
    ((= ty "INSERT")
     (setq pts nil)
     (setq r (p2p:insbox ed depth)))
  )
  (if (= ty "INSERT") r (p2p:ptsbox pts))
)

;; ---- page frames drawn as rectangles (closed polylines) ---------------------

;; box of a closed, axis-parallel rectangular LWPOLYLINE (4 corners), else nil
(defun p2p:rectbox (ed / pts n bx w h tol x0 y0 x1 y1 combos ok ix iy)
  (setq pts (mapcar 'cdr (vl-remove-if-not '(lambda (z) (= (car z) 10)) ed))
        n   (length pts))
  ;; 5 points with first = last : drop the last one
  (if (and (= n 5) (equal (car pts) (nth 4 pts) 1e-6))
    (setq pts (list (car pts) (nth 1 pts) (nth 2 pts) (nth 3 pts)) n 4)
    (if (and (= n 4) (= 1 (logand 1 (cdr (assoc 70 ed)))))
      nil
      (setq n 0)
    )
  )
  (if (= n 4)
    (progn
      (setq bx (p2p:ptsbox pts)
            x0 (car bx) y0 (cadr bx) x1 (caddr bx) y1 (nth 3 bx)
            w  (- x1 x0) h (- y1 y0)
            tol (* 1e-6 (max w h))
            ok T combos nil)
      (if (or (<= w 0.0) (<= h 0.0))
        (setq ok nil)
        (foreach p pts
          (setq ix (cond ((equal (car p) x0 tol) 0) ((equal (car p) x1 tol) 1))
                iy (cond ((equal (cadr p) y0 tol) 0) ((equal (cadr p) y1 tol) 1)))
          (if (and ix iy)
            (if (not (member (+ (* 2 ix) iy) combos))
              (setq combos (cons (+ (* 2 ix) iy) combos)))
            (setq ok nil)
          )
        )
      )
      (if (and ok (= (length combos) 4)) bx)
    )
  )
)

;; the outermost rectangles (not inside another one), without tiny / odd ones
(defun p2p:outer (rects / sorted kept amax lim good r1 r2 asp tol)
  (setq sorted (vl-sort rects
                 '(lambda (a b) (> (* (- (caddr a) (car a)) (- (nth 3 a) (cadr a)))
                                   (* (- (caddr b) (car b)) (- (nth 3 b) (cadr b)))))))
  (foreach r sorted
    (if (not (vl-some
               '(lambda (k)
                  (setq tol (* 1e-6 (max (- (caddr k) (car k)) (- (nth 3 k) (cadr k)))))
                  (and (>= (car r) (- (car k) tol)) (>= (cadr r) (- (cadr k) tol))
                       (<= (caddr r) (+ (caddr k) tol)) (<= (nth 3 r) (+ (nth 3 k) tol))))
               kept))
      (setq kept (cons r kept))
    )
  )
  (if kept
    (progn
      (setq amax 0.0)
      (foreach r kept
        (setq amax (max amax (* (- (caddr r) (car r)) (- (nth 3 r) (cadr r))))))
      ;; not tiny compared with the biggest page
      (foreach r kept
        (if (>= (* (- (caddr r) (car r)) (- (nth 3 r) (cadr r))) (* 0.05 amax))
          (setq lim (cons r lim))))
      ;; page-like shape (long side / short side between 1.1 and 2.2) if possible
      (foreach r lim
        (setq r1 (max (- (caddr r) (car r)) (- (nth 3 r) (cadr r)))
              r2 (min (- (caddr r) (car r)) (- (nth 3 r) (cadr r)))
              asp (/ r1 r2))
        (if (and (>= asp 1.1) (<= asp 2.2)) (setq good (cons r good))))
      (if good good lim)
    )
  )
)

(defun p2p:area (pages / a)
  (setq a 0.0)
  (foreach r pages
    (setq a (+ a (* (- (caddr r) (car r)) (- (nth 3 r) (cadr r))))))
  a
)

;; Find the page frames.  Returns (method . list-of-page-rectangles)
;; Candidates : A) layer named BORDER/FRAME/SHEET/TITLE/PAGE
;;              B) most-used block (frame block)
;;              R) outermost rectangular polylines (frame drawn with lines)
;; The candidate that covers the largest area wins (frames are the biggest
;; things in the drawing); C) all objects / gaps is the last resort.
(defun p2p:collect (layername / hid ss i en ed ty ly all cand boxes bx grp g best
                                nm area cands rects pg win wa)
  (setq hid (p2p:hidden) i 0 p2p:bc nil)
  (setq ss (if layername
             (ssget "_X" (list (cons 410 "Model") (cons 8 layername)))
             (ssget "_X" (list (cons 410 "Model")))))
  (if ss
    (while (< (setq i (1+ i)) (1+ (sslength ss)))
      (setq en (ssname ss (1- i))
            ed (entget en)
            ty (cdr (assoc 0 ed))
            ly (strcase (cdr (assoc 8 ed))))
      (if (and (not (member ly hid))
               (not (member ty '("XLINE" "RAY" "VIEWPORT" "ATTRIB"))))
        (progn
          (setq all (cons (list en ty ly) all))
          (if (wcmatch ly "*BORDER*,*FRAME*,*SHEET*,*TITLE*,*PAGE*")
            (setq cand (cons en cand)))
        )
      )
    )
  )
  (prompt (strcat "\n" (itoa (length all)) " visible object(s) scanned."))
  (if layername
    ;; the user picked one frame object : all objects of its layer
    (progn
      (foreach x all
        (if (setq bx (p2p:ebox (car x) 0)) (setq boxes (cons bx boxes))))
      (if boxes (setq cands (list (cons "picked layer" (p2p:pages boxes nil)))))
    )
    (progn
      ;; A) frame layer
      (foreach en cand
        (if (setq bx (p2p:ebox en 0)) (setq boxes (cons bx boxes))))
      (if boxes
        (setq cands (cons (cons "border layer" (p2p:pages boxes nil)) cands)))
      ;; B) most-used block
      (foreach x all
        (if (= (cadr x) "INSERT")
          (if (setq bx (p2p:ebox (car x) 0))
            (progn
              (setq nm (cdr (assoc 2 (entget (car x)))))
              (setq area (* (- (caddr bx) (car bx)) (- (nth 3 bx) (cadr bx))))
              (if (setq g (assoc nm grp))
                (setq grp (subst (list nm (+ (cadr g) area) (cons bx (caddr g))) g grp))
                (setq grp (cons (list nm area (list bx)) grp)))
            )
          )
        )
      )
      (setq area 0.0)
      (foreach g grp
        (if (> (cadr g) area) (setq best g area (cadr g))))
      (if best
        (setq cands (cons (cons "repeated frame block" (p2p:pages (caddr best) nil)) cands)))
      ;; R) rectangles
      (foreach x all
        (if (= (cadr x) "LWPOLYLINE")
          (if (setq bx (p2p:rectbox (entget (car x))))
            (setq rects (cons bx rects)))))
      (if (setq pg (p2p:outer rects))
        (setq cands (cons (cons "frame rectangles" pg) cands)))
    )
  )
  ;; the candidate with the largest total page area wins
  (setq wa 0.0)
  (foreach c (reverse cands)
    (if (and (cdr c) (> (p2p:area (cdr c)) wa))
      (setq win c wa (p2p:area (cdr c)))))
  (if (null win)
    (progn
      ;; C) all objects
      (setq boxes nil)
      (foreach x all
        (if (setq bx (p2p:ebox (car x) 0)) (setq boxes (cons bx boxes))))
      (if boxes (setq win (cons "all objects" (p2p:pages boxes T))))
    )
  )
  win
)

;; user picks one frame object -> all objects of its layer
(defun p2p:pick (/ sel)
  (setq sel (entsel "\nNo page frame found automatically. Select ONE page frame/border object: "))
  (if sel
    (p2p:collect (cdr (assoc 8 (entget (car sel)))))
  )
)

;; reading order : rows top to bottom, inside a row left to right
(defun p2p:order (pages / rows hit h1 h2 ov out)
  (foreach r (vl-sort pages '(lambda (a b) (> (nth 3 a) (nth 3 b))))
    (setq hit nil)
    (foreach row rows
      (if (null hit)
        (progn
          (setq h1 (- (nth 3 r) (cadr r))
                h2 (- (nth 3 (car row)) (cadr (car row)))
                ov (- (min (nth 3 r) (nth 3 (car row))) (max (cadr r) (cadr (car row)))))
          (if (> ov (* 0.3 (min h1 h2))) (setq hit row))
        )
      )
    )
    (if hit
      (setq rows (subst (cons (list (min (car (car hit)) (car r))
                                    (min (cadr (car hit)) (cadr r))
                                    (max (caddr (car hit)) (caddr r))
                                    (max (nth 3 (car hit)) (nth 3 r)))
                              (cons r (cdr hit)))
                        hit rows))
      (setq rows (cons (cons r (list r)) rows))
    )
  )
  ;; rows: (union . members) ; sort rows by top, members by minx
  (foreach row (vl-sort rows '(lambda (a b) (> (nth 3 (car a)) (nth 3 (car b)))))
    (setq out (append out (vl-sort (cdr row) '(lambda (a b) (< (car a) (car b))))))
  )
  out
)

;; lexicographic "less than" of two boxes (never treats different boxes as equal)
(defun p2p:lt (a b ord / r d)
  (foreach k ord
    (if (null d)
      (cond
        ((< (nth k a) (nth k b)) (setq r T d T))
        ((> (nth k a) (nth k b)) (setq r nil d T))
      )
    )
  )
  r
)

;; group boxes that overlap along one axis (ix = 0 for X, 1 for Y)
(defun p2p:cluster (boxes ix tol / ord sorted groups cur cmax)
  (setq ord (if (= ix 0) '(0 1 2 3) '(1 0 3 2)))
  (setq sorted (vl-sort boxes '(lambda (a b) (p2p:lt a b ord))))
  (foreach b sorted
    (if (and cur (<= (nth ix b) (+ cmax tol)))
      (setq cur  (cons b cur)
            cmax (max cmax (nth (+ ix 2) b)))
      (progn
        (if cur (setq groups (cons cur groups)))
        (setq cur (list b) cmax (nth (+ ix 2) b))
      )
    )
  )
  (if cur (setq groups (cons cur groups)))
  (reverse groups)
)

;; union rectangle of a list of boxes
(defun p2p:union (g)
  (list (apply 'min (mapcar 'car g))
        (apply 'min (mapcar 'cadr g))
        (apply 'max (mapcar 'caddr g))
        (apply 'max (mapcar '(lambda (b) (nth 3 b)) g)))
)

;; detect pages : list of (minx miny maxx maxy)
(defun p2p:pages (boxes drop / u tol xg yg cell col pages mw mh keep)
  (setq u   (p2p:union boxes)
        tol (* 1e-4 (- (caddr u) (car u))))
  (foreach g (p2p:cluster boxes 0 tol)
    (setq col nil)
    (foreach h (p2p:cluster g 1 tol)
      (setq col (cons (p2p:union h) col))
    )
    ;; inside a column : top to bottom
    (setq col (vl-sort col '(lambda (a b) (> (cadr a) (cadr b)))))
    (setq pages (append pages col))
  )
  ;; drop tiny stray groups (only when pages were found from all objects)
  (if (null drop) (setq keep (reverse pages)))
  (setq mw (apply 'max (mapcar '(lambda (r) (- (caddr r) (car r))) pages))
        mh (apply 'max (mapcar '(lambda (r) (- (nth 3 r) (cadr r))) pages)))
  (if drop
    (foreach r pages
      (if (or (>= (- (caddr r) (car r)) (* 0.2 mw))
              (>= (- (nth 3 r) (cadr r)) (* 0.2 mh)))
        (setq keep (cons r keep))
      )
    )
  )
  (reverse keep)
)

;; ---- plot style (CTB) built into this file ---------------------------------

(defun p2p:ctbdata ()
  (strcat
    "UElBRklMRVZFUlNJT05fMi4wLENUQlZFUjEsY29tcHJlc3MNCnBtemxpYmNvZGVjO3Q2IRRJAQBq"
    "EAAAeNrtnc1OJNkRhb2upyjN3laeyP8FC8sar7zyz7rE0GUbiwbU0GO1rXl338iGiDAxN57gLEZZ"
    "Dajy9BmIuB8N9X26vtx9uX9+vX96vPnhdHt3f3m9/enhern9+fb+QR/d/PXPf/vx9HJ3297499u7"
    "16cvN/jdcLp9fn749v6GP/7+T3/58XT39eX16fPl4f7x+u/r/T/++Xr5dP/y/HD77fL18f715Wbw"
    "p//v6Tzc/PCHp4enLxecznh/LKezvD8eT+fx/fF0Ok/vj+fTeX5/vJzOy/vj9XRe3x9vp/P2/ng/"
    "nXe719Bu5nfWW9u90W4Ouzva7WH3RwsAS4AWAZYBLQQsBVoMWA60ILAkaFFgWaRlEcsiLYt4D1qE"
    "ZZGWRSyLtCxiWaRlEcsiLYtYFmlZxLJIyyKWRVoWsSxjyzJalrFlGS3L2LKM/n9F/7dYlrFlGS3L"
    "2LKMlmVsWUbLMrYso2UZW5bRsowty2hZppZlsixTyzJZlqllmSzL1LJM/jminySWZWpZJssytSyT"
    "ZZlalsmyTC3LZFmmlmWyLHPLMluWuWWZLcvcssyWZW5ZZssytyyzf8bqp6xlmVuW2bLMLctsWeaW"
    "ZbYsc8syW5alZVksy9KyLJZlaVkWy7K0LItlWVqWxbIsLcviXz/6BWRZlpZlsSxLy7JYlqVlWSzL"
    "2rKslmVtWVbLsrYsq2VZW5bVsqwty2pZ1pZltSxry7L6V7N+OVuWtWVZLcvasqyWZWtZNsuytSyb"
    "Zdlals2ybC3LZlm2lmWzLFvLslmWrWXZLMvWsmw+W3S4WJatZdksy96y7JZlb1l2y7K3LLtl2VuW"
    "3bLsLctuWfaWZbcse8uyW5a9Zdkty96y7D7pdNSFWXcMO592g467wefdoANv8Ik36MgbfOYNOvQG"
    "n3qDjr3B596gg2/wyTfo6Bt89g06/AaffoOOv8HzHcM4TuNjHHu+YyCHiXyM5DCTj6EcpvIxlsNc"
    "PgZzmMzHaA6z+RjOYTof49nnM3RAwyc0dERDwr44Fobn0zENn9PQQQ2f1NBRDZ/V0GENn9bQcQ2f"
    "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"
  )
)

;; write the CTB (base64 text) to a binary file
(defun p2p:writeb64 (b64 path / dom el stm bytes)
  (setq dom (vlax-create-object "MSXML2.DOMDocument"))
  (setq el  (vlax-invoke-method dom 'createElement "b64"))
  (vlax-put-property el 'dataType "bin.base64")
  (vlax-put-property el 'text b64)
  (setq bytes (vlax-get-property el 'nodeTypedValue))
  (setq stm (vlax-create-object "ADODB.Stream"))
  (vlax-put-property stm 'Type 1)
  (vlax-invoke-method stm 'Open)
  (vlax-invoke-method stm 'Write bytes)
  (vlax-invoke-method stm 'SaveToFile path 2)
  (vlax-invoke-method stm 'Close)
  (vlax-release-object stm)
  (vlax-release-object el)
  (vlax-release-object dom)
  T
)

(defun p2p:instyle (lay name / names)
  (setq names (vl-catch-all-apply
                '(lambda ()
                   (vla-RefreshPlotDeviceInfo lay)
                   (vlax-safearray->list
                     (vlax-variant-value (vla-GetPlotStyleTableNames lay)))) nil))
  (if (vl-catch-all-error-p names)
    nil
    (vl-some '(lambda (n) (= (strcase n) (strcase name))) names)
  )
)

;; create the plot style file, returns the style name to use
(defun p2p:ctbensure (lay / dir res)
  (setq dir (vl-catch-all-apply
              '(lambda ()
                 (vla-get-PrinterStyleSheetPath
                   (vla-get-Files
                     (vla-get-Preferences (vlax-get-acad-object))))) nil))
  (if (and (not (vl-catch-all-error-p dir)) (= (type dir) 'STR))
    (progn
      (if (vl-string-search ";" dir) (setq dir (substr dir 1 (vl-string-search ";" dir))))
      (setq p2p:ctbfile (strcat (vl-string-right-trim "/" (vl-string-translate "\\" "/" dir))
                                "/" p2p:ctbname))
      (p2p:del p2p:ctbfile)
      (setq res (vl-catch-all-apply 'p2p:writeb64
                  (list (p2p:ctbdata) (vl-string-translate "/" "\\" p2p:ctbfile))))
      (if (vl-catch-all-error-p res) (setq p2p:ctbfile nil))
    )
  )
  (if (and p2p:ctbfile (findfile p2p:ctbfile) (p2p:instyle lay p2p:ctbname))
    p2p:ctbname
    (progn
      (prompt "\n** Built-in plot style could not be created - using AutoCAD's standard monochrome.ctb")
      "monochrome.ctb"
    )
  )
)

;; give the layouts their original plot style back and remove the temporary CTB
(defun p2p:resetstyle (/ doc lays)
  (if p2p:made
    (vl-catch-all-apply
      '(lambda ()
         (setq doc  (vla-get-ActiveDocument (vlax-get-acad-object))
               lays (vla-get-Layouts doc))
         (foreach ln p2p:made
           (vla-put-StyleSheet (vla-Item lays ln) (if p2p:defsty p2p:defsty ""))
         )) nil)
  )
  (if p2p:ctbfile (progn (p2p:del p2p:ctbfile) (setq p2p:ctbfile nil)))
)

;; ------------------------------------------------------------ PDF section --

;; media name like ISO_full_bleed_A3_(420.00_x_297.00_MM) : the "full bleed"
;; sizes have no unprintable margins, so the whole sheet can be used.
;; Falls back to the normal ISO_A3_(...) size.
(defun p2p:media (lay sz / names r u pass)
  (setq names (vlax-safearray->list
                (vlax-variant-value (vla-GetCanonicalMediaNames lay))))
  (foreach pass '(1 2)
    (foreach n names
      (setq u (strcase n))
      (if (and (null r)
               (vl-string-search (strcat "_" sz "_(") u)
               (not (vl-string-search "EXPAND" u))
               (not (vl-string-search "ARCH" u))
               (if (= pass 1)
                 (vl-string-search "FULL_BLEED" u)
                 (not (vl-string-search "FULL_BLEED" u))))
        (setq r n)
      )
    )
  )
  r
)

;; width / height (mm) written inside a media name, e.g. ISO_A0_(841.00_x_1189.00_MM)
(defun p2p:mediadims (m / u a b w h)
  (setq u (strcase m)
        a (vl-string-search "(" u)
        b (vl-string-search "_X_" u))
  (if (and a b)
    (list (atof (substr u (+ a 2) (- b a 1)))
          (atof (substr u (+ b 4))))
  )
)

;; best PDF plotter available
(defun p2p:plotter (lay / names r)
  (setq names (vlax-safearray->list
                (vlax-variant-value (vla-GetPlotDeviceNames lay))))
  (foreach pat '("AUTOCAD PDF (HIGH QUALITY PRINT).PC3" "DWG TO PDF.PC3")
    (foreach n names
      (if (and (null r) (= (strcase n) pat)) (setq r n))
    )
  )
  r
)

 ;; Non-destructive: never purge user layouts or layouts from earlier runs.
(defun p2p:purgeold () nil)

;; Convert legacy program-created P2P_### tabs to the requested 001, 002, ... names.
;; User layouts such as Layout1 and all non-numbered tabs are not touched.
(defun p2p:normalize-legacy-layouts (/ doc lays lay old target existing res)
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object))
        lays (vla-get-Layouts doc))
  (vlax-for lay lays
    (setq old (vla-get-Name lay))
    (if (wcmatch (strcase old) "P2P_[0-9][0-9][0-9]")
      (progn
        (setq target (substr old 5 3)
              existing (vl-catch-all-apply 'vla-Item (list lays target)))
        (if (vl-catch-all-error-p existing)
          (progn
            (setq res (vl-catch-all-apply 'vla-put-Name (list lay target)))
            (if (vl-catch-all-error-p res)
              (prompt (strcat "\n** Could not rename legacy layout " old " to " target))
              (prompt (strcat "\nRenamed generated layout " old " to " target))
            )
          )
        )
      )
    )
  )
)

(defun p2p:layout-valid-p (lay nm / ss sty)
  (setq ss (ssget "_X" (list '(0 . "VIEWPORT") (cons 410 nm)))
        sty (strcase (vla-get-StyleSheet lay)))
  (and ss
       (>= (sslength ss) 2)
       (/= (vla-get-ConfigName lay) "")
       (= (vla-get-PlotType lay) 1)
       (= (vla-get-StandardScale lay) 0)
       (= (vla-get-CenterPlot lay) :vlax-true)
       (= (vla-get-PlotWithPlotStyles lay) :vlax-true)
       (= (vla-get-PlotWithLineweights lay) :vlax-true)
       (or (= sty "MONOCHROME.CTB") (= sty "P2P_MONOCHROME.CTB"))
  )
)

(defun p2p:remove-extra-generated-layouts (pagecount / doc lays lay nm doomed)
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object))
        lays (vla-get-Layouts doc)
        doomed nil)
  (vlax-for lay lays
    (setq nm (vla-get-Name lay))
    (cond
      ((wcmatch (strcase nm) "[0-9][0-9][0-9]")
       (if (> (atoi nm) pagecount) (setq doomed (cons nm doomed))))
      ;; These are legacy names owned by earlier versions of this program.
      ((wcmatch (strcase nm) "P2P_[0-9][0-9][0-9]")
       (setq doomed (cons nm doomed)))
    )
  )
  (foreach nm doomed
    (vl-catch-all-apply
      '(lambda () (vla-Delete (vla-Item lays nm))) nil)
    (prompt (strcat "\nRemoved surplus generated layout: " nm))
  )
)

(defun p2p:layout-name (i)
  (strcat (if (< i 100) "0" "") (if (< i 10) "0" "") (itoa i))
)

;; one numbered layout per detected page. Existing valid layouts are reused;
;; invalid numbered layouts are rebuilt in place; surplus numbered layouts are removed.
(defun p2p:layouts (pages / doc lays tbl i w h lw lh rot sz pk lname lay media
                         sty pw ph e x1 y1 x2 y2 vw vh ps vp ss k ed minlw target bestd d md
                         created)
  (setq p2p:pubnames nil)
  (p2p:normalize-legacy-layouts)
  (setq minlw (apply 'min (mapcar '(lambda (r) (max (- (caddr r) (car r)) (- (nth 3 r) (cadr r)) 1e-6)) pages)))
  (setq doc  (vla-get-ActiveDocument (vlax-get-acad-object))
        lays (vla-get-Layouts doc)
        tbl  '(("A4" 297.0 210.0) ("A3" 420.0 297.0) ("A2" 594.0 420.0)
               ("A1" 841.0 594.0) ("A0" 1189.0 841.0))
        i    0)
  (setq sty (p2p:ctbensure (vla-get-ActiveLayout doc)))
  (prompt (strcat "\nPlot style: " sty))
  (if (= (getvar "pstylemode") 0)
    (prompt "\n** PSTYLEMODE = 0 (named plot styles): a CTB can not be used in this drawing."))

  (foreach r pages
    (setq lname (p2p:layout-name (1+ i))
          lay (vl-catch-all-apply 'vla-Item (list lays lname))
          created nil)
    (if (vl-catch-all-error-p lay)
      (progn
        (setq lay (vla-Add lays lname)
              created T)
        (prompt (strcat "\nCreated layout " lname))
      )
    )
    (if (p2p:layout-valid-p lay lname)
      (progn
        (prompt (strcat "\nExisting layout " lname " is valid; reused."))
        (setq p2p:pubnames (append p2p:pubnames (list lname)))
      )
      (progn
        (prompt (strcat "\nPreparing layout " lname " ..."))
        (if (null p2p:defsty)
          (setq p2p:defsty (vl-catch-all-apply 'vla-get-StyleSheet (list lay))))
        (if (vl-catch-all-error-p p2p:defsty) (setq p2p:defsty ""))
        (if (not (member lname p2p:made)) (setq p2p:made (cons lname p2p:made)))
        (setq p2p:pubnames (append p2p:pubnames (list lname)))
        (setvar "ctab" lname)

        ;; Clear only floating paper-space viewports created by earlier runs.
        ;; Keep viewport #1, the required paper-space viewport.
        (setq ss (ssget "_X" (list '(0 . "VIEWPORT") (cons 410 lname))))
        (if ss
          (progn
            (setq k 0)
            (while (< k (sslength ss))
              (setq ed (entget (ssname ss k)))
              (if (/= (cdr (assoc 69 ed)) 1) (entdel (ssname ss k)))
              (setq k (1+ k))
            )
          )
        )

        (setq w   (max (- (caddr r) (car r)) 1e-6)
              h   (max (- (nth 3 r) (cadr r)) 1e-6)
              lw  (max w h)
              lh  (min w h)
              rot (if (> h w) 1 0)
              pk  nil)
        ;; Retain the prior paper-selection algorithm; default is A3.
        (setq target (* 420.0 (/ lw minlw)) bestd nil)
        (foreach p tbl
          (setq d (abs (log (/ target (cadr p)))))
          (if (or (null bestd) (< d bestd)) (setq pk p bestd d)))
        (if (and p2p:paper (assoc p2p:paper tbl)) (setq pk (assoc p2p:paper tbl)))
        (setq sz (car pk))

        (vl-catch-all-apply 'vla-put-ConfigName (list lay p2p:cfg))
        (vla-RefreshPlotDeviceInfo lay)
        (setq media (p2p:media lay sz))
        (if (null media) (error (strcat "paper size " sz " not found in " p2p:cfg)))
        (vla-put-CanonicalMediaName lay media)
        (vla-put-PaperUnits lay 1)
        (setq md (p2p:mediadims media))
        (if (null md) (setq md (list (cadr pk) (caddr pk))))
        (setq rot (if (eq (>= (car md) (cadr md)) (>= w h)) 0 1))
        (if (= rot 0)
          (setq pw (car md) ph (cadr md))
          (setq pw (cadr md) ph (car md)))
        (vla-put-PlotRotation lay rot)
        (vla-put-PlotType lay 1)
        (vla-put-UseStandardScale lay :vlax-true)
        (vla-put-StandardScale lay 0)
        (vla-put-CenterPlot lay :vlax-true)
        (vl-catch-all-apply 'vla-put-PlotWithPlotStyles (list lay :vlax-true))
        (vl-catch-all-apply 'vla-put-StyleSheet (list lay sty))
        (vl-catch-all-apply 'vla-put-ShowPlotStyles (list lay :vlax-true))
        (vl-catch-all-apply 'vla-put-PlotWithLineweights (list lay :vlax-true))
        (vl-catch-all-apply 'vla-put-PlotViewportBorders (list lay :vlax-false))

        ;; One floating viewport, sized proportionally to the detected page.
        (setq e (* 0.003 (max w h))
              x1 (- (car r) e) y1 (- (cadr r) e)
              x2 (+ (caddr r) e) y2 (+ (nth 3 r) e)
              vw 1000.0
              vh (* vw (/ (- y2 y1) (- x2 x1)))
              ps (vla-get-PaperSpace doc)
              vp (vla-AddPViewport ps
                   (vlax-3d-point (/ vw 2.0) (/ vh 2.0) 0.0) vw vh))
        (vla-put-ViewportOn vp :vlax-true)
        (command "_.mspace")
        (command "_.zoom" "_w" (list x1 y1) (list x2 y2))
        (command "_.pspace")
        (command "_.zoom" "_e")
      )
    )
    (setq i (1+ i))
  )
  (setvar "ctab" "Model")
  (p2p:remove-extra-generated-layouts (length pages))
  T
)

;; publish all temporary layouts into ONE multi-page PDF (DSD file)
(defun p2p:publish (dwg pdf / dsd f)
  (setq dsd (strcat (vl-filename-directory pdf) "/" (vl-filename-base pdf) "_tmp.dsd"))
  (p2p:del dsd)
  (p2p:del pdf)
  (setq f (open dsd "w"))
  (write-line "[DWF6Version]" f)
  (write-line "Ver=1" f)
  (write-line "[DWF6MinorVersion]" f)
  (write-line "MinorVer=1" f)
  (foreach ln p2p:pubnames
    (write-line (strcat "[DWF6Sheet:" (vl-filename-base dwg) "-" ln "]") f)
    (write-line (strcat "DWG=" (p2p:bs dwg)) f)
    (write-line (strcat "Layout=" ln) f)
    (write-line "Setup=" f)
    (write-line (strcat "OriginalSheetPath=" (p2p:bs dwg)) f)
    (write-line "Has Plot Port=0" f)
    (write-line "Has3DDWF=0" f)
  )
  (write-line "[Target]" f)
  (write-line "Type=6" f)
  (write-line (strcat "DWF=" (p2p:bs pdf)) f)
  (write-line (strcat "OUT=" (p2p:bs (vl-filename-directory pdf)) "\\") f)
  (write-line "PWD=" f)
  (write-line "[PdfOptions]" f)
  (write-line "IncludeHyperlinks=FALSE" f)
  (write-line "CreateBookmarks=FALSE" f)
  (write-line "CaptureFontsInDocument=TRUE" f)
  (write-line "ConvertTextToGeometry=FALSE" f)
  (write-line "[AutoCAD Block Data]" f)
  (write-line "IncludeBlockInfo=0" f)
  (write-line "BlockTmplFilePath=" f)
  (write-line "BlockTmplFileName=" f)
  (close f)
  (command "_.-publish" (p2p:bs dsd))
  (p2p:del dsd)
  (findfile pdf)
)

;; fallback : one PDF file per page  <name>_page01.pdf ...
(defun p2p:single (dir base / doc plt k n)
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object))
        plt (vla-get-Plot doc)
        k   1
        n   0)
  (foreach ln p2p:pubnames
    (setvar "ctab" ln)
    (vla-PlotToFile plt
      (p2p:bs (strcat dir "/" base "_page" (if (< k 10) "0" "") (itoa k) ".pdf"))
      p2p:cfg)
    (setq n (1+ n) k (1+ k))
  )
  (setvar "ctab" "Model")
  n
)

;; ---------------------------------------------------------------------------
;; PAGE SETUP "Setup1" : monochrome.ctb, A3 full bleed, Extents, Fit, Centered
;;   - creates Setup1 if it does not exist yet (an existing Setup1 is kept, so
;;     your own edits of Setup1 are used)
;;   - applies Setup1 to ALL layouts (not Model); the paper rotation
;;     (portrait / landscape) chosen for each page is kept
;;   - preserves every existing layout; no layout is deleted
;;   - saves the drawing
;;   Can be run alone with the command APPLYSETUP; DWG2PDF does not rewrite
;;   user-created layouts.
;; ---------------------------------------------------------------------------
(defun p2p:applysetup (/ doc lays pcs setup lay name rot res)
  (setq doc  (vla-get-ActiveDocument (vlax-get-acad-object))
        lays (vla-get-Layouts doc)
        pcs  (vla-get-PlotConfigurations doc))
  (vl-catch-all-apply 'setvar (list "ctab" "Model"))

  ;; --- find or create Setup1 ---
  (setq setup (vl-catch-all-apply 'vla-Item (list pcs "Setup1")))
  (if (vl-catch-all-error-p setup)
    (progn
      (setq setup (vl-catch-all-apply 'vla-Add (list pcs "Setup1" :vlax-false)))
      (if (vl-catch-all-error-p setup)
        (prompt "\n** Setup1 could not be created.")
        (progn
          (vla-put-ConfigName setup "AutoCAD PDF (High Quality Print).pc3")
          (vla-RefreshPlotDeviceInfo setup)
          (vl-catch-all-apply 'vla-put-CanonicalMediaName
            (list setup "ISO_full_bleed_A3_(420.00_x_297.00_MM)"))
          (vl-catch-all-apply 'vla-put-PlotRotation (list setup 0))
          (vl-catch-all-apply 'vla-put-PlotType (list setup 1))
          (vl-catch-all-apply 'vla-put-UseStandardScale (list setup :vlax-true))
          (vl-catch-all-apply 'vla-put-StandardScale (list setup 0))
          (vl-catch-all-apply 'vla-put-CenterPlot (list setup :vlax-true))
          (vl-catch-all-apply 'vla-put-StyleSheet (list setup "monochrome.ctb"))
          (vl-catch-all-apply 'vla-put-PlotWithPlotStyles (list setup :vlax-true))
          (vl-catch-all-apply 'vla-put-PlotWithLineweights (list setup :vlax-true))
          (vl-catch-all-apply 'vla-put-ScaleLineweights (list setup :vlax-false))
          (vl-catch-all-apply 'vla-put-PlotHidden (list setup :vlax-false))
          (prompt "\nSetup1 created.")
        )
      )
    )
    (prompt "\nSetup1 already exists - using it.")
  )

  ;; --- apply Setup1 to every layout except Model ---
  (if (not (vl-catch-all-error-p setup))
    (vlax-for lay lays
      (setq name (vla-get-Name lay))
      (if (and (/= (strcase name) "MODEL")
               (or (wcmatch name "[0-9][0-9][0-9]")
                   (wcmatch (strcase name) "P2P_[0-9][0-9][0-9]")))
        (progn
          (setq rot (vla-get-PlotRotation lay))
          (setq res (vl-catch-all-apply
                      '(lambda ()
                         (vla-CopyFrom lay setup)
                         (vla-put-PlotRotation lay rot))))
          (if (vl-catch-all-error-p res)
            (prompt (strcat "\n  ** failed: " name))
            (prompt (strcat "\n  Setup1 applied to: " name))
          )
        )
      )
    )
  )

  ;; Save through the document object; do not invoke COMMAND from a
  ;; vl-catch-all-apply call stack (this caused the v3 batch failure).
  (setq res (vl-catch-all-apply 'vla-Save (list doc)))
  (if (vl-catch-all-error-p res)
    (progn (prompt (strcat "\n** Drawing save failed: " (vl-catch-all-error-message res))) nil)
    T
  )
)

;; stand-alone command (same steps, without making the PDF)
(defun c:applysetup (/ oe)
  (setq oe (getvar "cmdecho"))
  (setvar "cmdecho" 0)
  (vl-catch-all-apply 'p2p:applysetup nil)
  (setvar "cmdecho" oe)
  (prompt "\nDone. (Check 'Plot paperspace last' in Page Setup Manager if needed.)")
  (princ)
)

;; -------------------------------------------------------------- main -------

(defun c:dwg2pdf (/ pages i dir base dwg pdf res oldtab lay0 n)

  (if (= (getvar "dwgtitled") 0)
    (prompt "\nSave the drawing first (it has no name / folder yet).")
    (progn
      (setq p2p:olderr *error*
            *error*    p2p:err
            p2p:oe     (getvar "cmdecho")
            p2p:oo     (getvar "osmode")
            p2p:of     (getvar "filedia")
            p2p:ob     (getvar "backgroundplot")
            p2p:made   nil
            p2p:defsty nil
            p2p:ctbfile nil
            oldtab     (getvar "ctab")
      )
      (setvar "cmdecho" 0)
      (setvar "osmode" 0)
      (setvar "filedia" 0)
      (setvar "backgroundplot" 0)
      (setvar "ctab" "Model")

      (prompt "\nScanning drawing, please wait ...")
      (setq res (p2p:collect nil))
      (if (and (or (null res) (null (cdr res))) (not p2p:batchmode))
        (setq res (p2p:pick))
      )
      (if (or (null res) (null (cdr res)))
        (prompt "\nNo page could be detected.")
        (progn
          (prompt (strcat "\nDetection method: " (car res)))
          (setq pages (p2p:order (cdr res)))
          (prompt (strcat "\n" (itoa (length pages)) " page(s) detected:"))
          (setq i 1)
          (foreach r pages
            (prompt (strcat "\n  " (itoa i) " : "
                            (rtos (- (caddr r) (car r)) 2 1) " x "
                            (rtos (- (nth 3 r) (cadr r)) 2 1)))
            (setq i (1+ i))
          )

          (setq dir  (vl-string-right-trim "/" (vl-string-translate "\\" "/" (getvar "dwgprefix")))
                base (vl-filename-base (getvar "dwgname"))
                dwg  (strcat dir "/" (getvar "dwgname"))
                pdf  (strcat dir "/" base ".pdf"))

          ;; plotter
          (setq lay0 (vla-get-ActiveLayout (vla-get-ActiveDocument (vlax-get-acad-object))))
          (setq p2p:cfg (p2p:plotter lay0))
          (if (null p2p:cfg)
            (prompt "\nNo PDF plotter (DWG To PDF.pc3) found.")
            (progn
              (prompt (strcat "\nPlotter: " p2p:cfg))

              ;; layouts
              (setq res (vl-catch-all-apply 'p2p:layouts (list pages)))
              (if (vl-catch-all-error-p res)
                (prompt (strcat "\n** Layout creation failed: "
                                (vl-catch-all-error-message res)))
                (progn
                  ;; save with layouts, then publish
                  (command "_.qsave")
                  (setq res (vl-catch-all-apply 'p2p:publish (list dwg pdf)))
                  (if (or (vl-catch-all-error-p res) (null res))
                    (progn
                      (prompt "\n** Multi-page publish failed, plotting page by page instead ...")
                      (setq res (vl-catch-all-apply 'p2p:single (list dir base)))
                      (if (vl-catch-all-error-p res)
                        (prompt (strcat "\n** Plot failed: " (vl-catch-all-error-message res)))
                        (prompt (strcat "\n" (itoa res) " separate PDF file(s) saved in " dir))
                      )
                    )
                    (prompt (strcat "\n[OK] " pdf))
                  )
                )
              )
            )
          )
          ;; the plot style was only for the PDF: give the layouts their own style
          ;; back, then keep the layouts or remove them, and save the drawing
          (if p2p:pubnames
            (progn
              (if p2p:keep
                (p2p:resetstyle)
                (progn (p2p:cleanup) (p2p:resetstyle))
              )
              (setq p2p:made nil)
              (command "_.qsave")
              ;; Apply Setup1 only to generated page layouts; custom user layouts remain untouched.
              (if p2p:keep (vl-catch-all-apply 'p2p:applysetup nil))
            )
          )
          (if p2p:ctbfile (progn (p2p:del p2p:ctbfile) (setq p2p:ctbfile nil)))
        )
      )
      (vl-catch-all-apply 'setvar (list "ctab" oldtab))
      (p2p:restore)
      (setq *error* p2p:olderr)
    )
  )
  (princ)
)

(princ "\nDWG2PDF loaded. Type DWG2PDF for one drawing, or DWG2PDFBATCH for a folder tree.")
(princ)


;; ===========================================================================
;; BATCH MODE v10 - KEEP DOCUMENTS OPEN UNTIL SCRIPT COMPLETES
;; IMPORTANT: Do not use vla-Open / vla-Activate to switch drawings here.
;; AutoCAD's MDI AutoLISP namespace does not support that switching safely.
;; Instead, generate one .SCR file which uses native OPEN commands.
;; Each target drawing loads this LSP in its own document namespace and saves
;; after processing. Drawings remain open until the whole script has finished;
;; this prevents CLOSE from terminating the active batch script mid-sequence.
;; Multi-DWG folders are then published via DSD.
;; ===========================================================================

(defun p2p:trimslash (s)
  (vl-string-right-trim "\\/" (vl-string-translate "/" "\\" s))
)

(defun p2p:join (a b)
  (strcat (p2p:trimslash a) "\\" b)
)

(defun p2p:sortdwgs (lst)
  (vl-sort lst
    '(lambda (a b / aa bb na nb)
       (setq aa (vl-filename-base a) bb (vl-filename-base b)
             na (atoi aa) nb (atoi bb))
       (if (and (> na 0) (> nb 0) (/= na nb))
         (< na nb)
         (vl-string-lessp (strcase aa) (strcase bb))
     )))
)

(defun p2p:folders (root / out subs s child res)
  (setq out (list root)
        subs (vl-catch-all-apply 'vl-directory-files (list root nil -1)))
  (if (not (vl-catch-all-error-p subs))
    (foreach s subs
      (if (and (/= s ".") (/= s ".."))
        (progn
          (setq child (p2p:join root s))
          (if (vl-file-directory-p child)
            (progn
              (setq res (vl-catch-all-apply 'p2p:folders (list child)))
              (if (not (vl-catch-all-error-p res))
                (setq out (append out res))
                (prompt (strcat "\n** Could not scan subfolder: " child))
              )
            )
          )
        )
      )
    )
    (prompt (strcat "\n** Could not list subfolders of: " root))
  )
  out
)

(defun p2p:normalize-path (s)
  (strcase (vl-string-right-trim "\\/" (vl-string-translate "/" "\\" s)))
)

;; Return paths currently open in this AutoCAD session, without activating them.
(defun p2p:open-doc-paths (/ acad docs d full out)
  (setq acad (vlax-get-acad-object)
        docs (vla-get-Documents acad)
        out nil)
  (vlax-for d docs
    (setq full (vl-catch-all-apply 'vla-get-FullName (list d)))
    (if (and (not (vl-catch-all-error-p full)) (/= full ""))
      (setq out (cons (p2p:normalize-path full) out))
    )
  )
  out
)

;; Stop instead of closing / modifying any drawing already open by the user.
(defun p2p:open-conflicts (folders / opened conflicts folder files nm full)
  (setq opened (p2p:open-doc-paths) conflicts nil)
  (foreach folder folders
    (setq files (vl-catch-all-apply 'vl-directory-files (list folder "*.dwg" 1)))
    (if (not (vl-catch-all-error-p files))
      (foreach nm files
        (setq full (p2p:normalize-path (p2p:join folder nm)))
        (if (member full opened)
          (setq conflicts (cons (p2p:join folder nm) conflicts))
        )
      )
    )
  )
  (reverse conflicts)
)

;; Apply plot settings to the special Model Layout property-by-property.
;; CopyFrom between a PlotConfiguration and Model failed on the user's AutoCAD
;; Electrical installation, so V10 avoids that COM operation entirely.
(defun p2p:model-put (model setter value label / res)
  (setq res (vl-catch-all-apply setter (list model value)))
  (if (vl-catch-all-error-p res)
    (progn
      (prompt (strcat "\n** Model plot setting failed [" label "]: "
                      (vl-catch-all-error-message res)))
      nil
    )
    T
  )
)

(defun p2p:ensure-model-setup
  (/ doc lays pcs setup model res config media sty paper rot ok save-res)
  (setq doc  (vla-get-ActiveDocument (vlax-get-acad-object))
        lays (vla-get-Layouts doc)
        pcs  (vla-get-PlotConfigurations doc))

  ;; Preserve/create Setup1 for paper layouts; Model is set directly below.
  (p2p:applysetup)
  (setq setup (vl-catch-all-apply 'vla-Item (list pcs "Setup1"))
        model (vla-Item lays "Model"))

  (if (vl-catch-all-error-p setup)
    (progn
      (prompt "\n** Setup1 is unavailable; Model settings were not changed.")
      nil
    )
    (progn
      ;; Read the stored Setup1 values before changing the Model layout.
      (setq res (vl-catch-all-apply 'vla-get-ConfigName (list setup)))
      (setq config (if (or (vl-catch-all-error-p res) (= res ""))
                     (p2p:plotter model) res))
      (setq res (vl-catch-all-apply 'vla-get-CanonicalMediaName (list setup)))
      (setq media (if (or (vl-catch-all-error-p res) (= res "")) nil res))
      (setq res (vl-catch-all-apply 'vla-get-StyleSheet (list setup)))
      (setq sty (if (or (vl-catch-all-error-p res) (= res ""))
                  "monochrome.ctb" res))
      (setq res (vl-catch-all-apply 'vla-get-PaperUnits (list setup)))
      (setq paper (if (vl-catch-all-error-p res) 1 res))
      (setq res (vl-catch-all-apply 'vla-get-PlotRotation (list setup)))
      (setq rot (if (vl-catch-all-error-p res) 0 res))

      (setq ok T)
      (if (or (null config) (= config ""))
        (progn
          (prompt "\n** No supported PDF plotter is available for Model.")
          (setq ok nil)
        )
        (if (not (p2p:model-put model 'vla-put-ConfigName config "ConfigName"))
          (setq ok nil)
        )
      )

      (if ok
        (progn
          (setq res (vl-catch-all-apply 'vla-RefreshPlotDeviceInfo (list model)))
          (if (vl-catch-all-error-p res)
            (progn
              (prompt (strcat "\n** Model plot device refresh failed: "
                              (vl-catch-all-error-message res)))
              (setq ok nil)
            )
          )
        )
      )

      ;; If Setup1's media name is not available, detect A3 on the refreshed device.
      (if (and ok (null media)) (setq media (p2p:media model "A3")))
      (if (and ok (null media))
        (progn
          (prompt "\n** A3 full-bleed paper size is unavailable for the Model PDF plotter.")
          (setq ok nil)
        )
      )

      (if (and ok (not (p2p:model-put model 'vla-put-CanonicalMediaName media "PaperSize")))
        (setq ok nil))
      (if (and ok (not (p2p:model-put model 'vla-put-PaperUnits paper "PaperUnits")))
        (setq ok nil))
      (if (and ok (not (p2p:model-put model 'vla-put-PlotRotation rot "PlotRotation")))
        (setq ok nil))
      ;; Extents + Fit to Paper + Center Plot.
      (if (and ok (not (p2p:model-put model 'vla-put-PlotType 1 "PlotArea=Extents")))
        (setq ok nil))
      (if (and ok (not (p2p:model-put model 'vla-put-UseStandardScale :vlax-true "UseStandardScale")))
        (setq ok nil))
      (if (and ok (not (p2p:model-put model 'vla-put-StandardScale 0 "Scale=FitToPaper")))
        (setq ok nil))
      (if (and ok (not (p2p:model-put model 'vla-put-CenterPlot :vlax-true "CenterPlot")))
        (setq ok nil))
      (if (and ok (not (p2p:model-put model 'vla-put-StyleSheet sty "PlotStyle")))
        (setq ok nil))
      (if (and ok (not (p2p:model-put model 'vla-put-PlotWithPlotStyles :vlax-true "PlotWithPlotStyles")))
        (setq ok nil))
      (if (and ok (not (p2p:model-put model 'vla-put-PlotWithLineweights :vlax-true "PlotWithLineweights")))
        (setq ok nil))
      (if (and ok (not (p2p:model-put model 'vla-put-ScaleLineweights :vlax-false "ScaleLineweights")))
        (setq ok nil))
      (if (and ok (not (p2p:model-put model 'vla-put-PlotHidden :vlax-false "PlotHiddenObjects")))
        (setq ok nil))

      ;; Optional presentation properties vary slightly across AutoCAD releases.
      (if ok
        (progn
          (vl-catch-all-apply 'vla-put-ShowPlotStyles (list model :vlax-true))
          (vl-catch-all-apply 'vla-put-PlotViewportBorders (list model :vlax-false))
          (prompt (strcat "\n[Model setup] Device=" config " | Media=" media
                          " | Style=" sty " | Area=Extents | Scale=Fit | Center=Yes"))
          (setq save-res (vl-catch-all-apply 'vla-Save (list doc)))
          (if (vl-catch-all-error-p save-res)
            (progn
              (prompt (strcat "\n** Model drawing save failed: "
                              (vl-catch-all-error-message save-res)))
              nil
            )
            T
          )
        )
        nil
      )
    )
  )
)

;; Called inside the target drawing after it has been opened by the SCR file.
(defun p2p:batch-single-current (/ dir base pdf bak res save-res)
  (setq dir (p2p:trimslash (getvar "dwgprefix"))
        base (vl-filename-base (getvar "dwgname"))
        pdf (p2p:join dir (strcat base ".pdf"))
        bak (strcat pdf ".dwg2pdf_backup"))
  (if (findfile bak) (vl-file-delete bak))
  (if (findfile pdf)
    (if (not (vl-file-rename pdf bak))
      (prompt "\n** Existing PDF cannot be backed up; this DWG is skipped.")
    )
  )
  (if (or (not (findfile pdf)) (findfile bak))
    (progn
      (setq p2p:batchmode T)
      ;; Call directly: C:DWG2PDF contains native COMMAND calls and must not
      ;; run inside VL-CATCH-ALL-APPLY (which caused bad order function: COMMAND).
      (c:dwg2pdf)
      (setq p2p:batchmode nil)
      (if (findfile pdf)
        (progn
          (if (findfile bak) (vl-file-delete bak))
          (prompt (strcat "\n[OK] Single DWG PDF: " pdf))
        )
        (progn
          (if (findfile bak) (vl-file-rename bak pdf))
          (prompt (strcat "\n** No PDF was created for: " base))
        )
      )
      (setq save-res (vl-catch-all-apply 'vla-Save
                      (list (vla-get-ActiveDocument (vlax-get-acad-object)))))
      (if (vl-catch-all-error-p save-res)
        (prompt (strcat "\n** Could not save DWG: " (vl-catch-all-error-message save-res))))
    )
  )
  (princ)
)

;; Called inside every DWG in a multi-file folder. No document activation.
(defun p2p:batch-prepare-model (flag / res save-res f)
  (setq res (vl-catch-all-apply 'p2p:ensure-model-setup nil))
  (if (or (vl-catch-all-error-p res) (not res))
    (progn
      (if (vl-catch-all-error-p res)
        (prompt (strcat "\n** Model setup error: " (vl-catch-all-error-message res)))
        (prompt (strcat "\n** Model setup failed: " (getvar "dwgname")))
      )
      (if (setq f (open flag "w"))
        (progn (write-line (strcat "FAILED: " (getvar "dwgname")) f) (close f))
      )
    )
    (prompt (strcat "\n[Model ready] " (getvar "dwgname")))
  )
  ;; Final explicit save before the script opens the next drawing.
  (setq save-res (vl-catch-all-apply 'vla-Save
                  (list (vla-get-ActiveDocument (vlax-get-acad-object)))))
  (if (vl-catch-all-error-p save-res)
    (progn
      (prompt (strcat "\n** Could not save drawing before next drawing: "
                      (vl-catch-all-error-message save-res)))
      (if (setq f (open flag "a"))
        (progn (write-line (strcat "SAVE FAILED: " (getvar "dwgname")) f) (close f))
      )
    )
  )
  (princ)
)

;; Create a DSD for the Model layouts after their drawings have been prepared.
;; Publish to a temporary PDF so an older successful PDF is not lost on failure.
(defun p2p:write-model-dsd (folder files / final tmp bak dsd flag f full nm)
  (setq final (p2p:join folder (strcat (vl-filename-base folder) ".pdf"))
        tmp   (p2p:join folder (strcat (vl-filename-base folder) "__DWG2PDF_TEMP.pdf"))
        bak   (strcat final ".dwg2pdf_backup")
        dsd   (p2p:join folder (strcat (vl-filename-base folder) "_model_tmp.dsd"))
        flag  (p2p:join folder (strcat (vl-filename-base folder) "_model_setup_failed.flag")))
  (if (findfile tmp) (vl-file-delete tmp))
  (if (findfile dsd) (vl-file-delete dsd))
  (if (findfile flag) (vl-file-delete flag))
  (setq f (open dsd "w"))
  (if (null f)
    (progn (prompt (strcat "\n** Cannot create DSD in: " folder)) nil)
    (progn
      (write-line "[DWF6Version]" f) (write-line "Ver=1" f)
      (write-line "[DWF6MinorVersion]" f) (write-line "MinorVer=1" f)
      (foreach nm files
        (setq full (p2p:join folder nm))
        (write-line (strcat "[DWF6Sheet:" (vl-filename-base nm) "-Model]") f)
        (write-line (strcat "DWG=" (p2p:bs full)) f)
        (write-line "Layout=Model" f)
        (write-line "Setup=" f)
        (write-line (strcat "OriginalSheetPath=" (p2p:bs full)) f)
        (write-line "Has Plot Port=0" f)
        (write-line "Has3DDWF=0" f)
      )
      (write-line "[Target]" f) (write-line "Type=6" f)
      (write-line (strcat "DWF=" (p2p:bs tmp)) f)
      (write-line (strcat "OUT=" (p2p:bs folder) "\\") f)
      (write-line "PWD=" f)
      (write-line "[PdfOptions]" f)
      (write-line "IncludeHyperlinks=FALSE" f)
      (write-line "CreateBookmarks=FALSE" f)
      (write-line "CaptureFontsInDocument=TRUE" f)
      (write-line "ConvertTextToGeometry=FALSE" f)
      (write-line "[AutoCAD Block Data]" f)
      (write-line "IncludeBlockInfo=0" f)
      (write-line "BlockTmplFilePath=" f)
      (write-line "BlockTmplFileName=" f)
      (close f)
      (list dsd tmp final bak flag)
    )
  )
)

(defun p2p:finalize-model-pdf (tmp final bak dsd / can moved ok)
  (setq can T moved nil ok nil)
  (if (findfile tmp)
    (progn
      (if (findfile bak) (vl-file-delete bak))
      (if (findfile final)
        (if (vl-file-rename final bak)
          (setq moved T)
          (setq can nil)
        )
      )
      (if can
        (if (vl-file-rename tmp final)
          (setq ok T)
          (if moved (vl-file-rename bak final))
        )
      )
      (if ok
        (progn
          (if (findfile bak) (vl-file-delete bak))
          (prompt (strcat "\n[OK] Combined Model PDF: " final))
        )
        (prompt (strcat "\n** Could not install combined PDF: " final))
      )
    )
    (prompt (strcat "\n** Publish did not create temporary PDF: " tmp))
  )
  (if (findfile dsd) (vl-file-delete dsd))
  ok
)

;; The batch command intentionally asks for the LSP path after the root folder
;; is selected. AutoCAD APPLOAD does not expose a reliable selected-file path
;; to AutoLISP; this explicit selection avoids unsupported filename functions
;; and allows each target DWG to load the same LSP in its own document context.
(defun p2p:write-open-block (f full lsp form / lspstr qfull)
  (setq lspstr (vl-string-translate "\\" "/" lsp)
        qfull (p2p:bs full))
  ;; Each drawing is opened and processed, but NOT closed here.
  ;; Closing the active drawing while one long SCRIPT is running can terminate
  ;; the remaining script sequence. Keep processed drawings saved/open until
  ;; the complete master script has finished.
  (write-line
    (strcat "(prompt \"\\n[START] " (vl-string-translate "\\" "/" full) "\")") f)
  (write-line "_.OPEN" f)
  (write-line (strcat "\"" qfull "\"") f)
  (write-line
    (strcat
      "(progn (prompt \"\\n[DWG2PDFBATCH V10] Drawing opened; processing started.\") "
      "(if (equal (load \"" lspstr "\" \"P2P_LOAD_FAILED\") \"P2P_LOAD_FAILED\") "
      "(prompt \"\\n** Could not load DWG2PDF LISP in this drawing.\") "
      form "))")
    f)
)

(defun p2p:write-batch-script (folders lsp scr oldecho olddia oldbg / f folder scan files nm full info)
  (setq f (open scr "w"))
  (if (null f)
    nil
    (progn
      ;; The command is launched only from an idle command prompt. Do not put
      ;; literal ^C^C records in SCR files: AutoCAD treats them as input text.
      (write-line "(setvar \"FILEDIA\" 0)" f)
      (write-line "(setvar \"CMDECHO\" 0)" f)
      (write-line "(setvar \"BACKGROUNDPLOT\" 0)" f)
      (write-line "(prompt \"\\n[DWG2PDFBATCH V10] Script started.\")" f)
      (foreach folder folders
        (setq scan (vl-catch-all-apply 'vl-directory-files (list folder "*.dwg" 1)))
        (if (not (vl-catch-all-error-p scan))
          (progn
            (setq files (p2p:sortdwgs scan))
            (cond
              ((= (length files) 1)
                (setq full (p2p:join folder (car files)))
                (p2p:write-open-block f full lsp "(p2p:batch-single-current)")
              )
              ((> (length files) 1)
                (setq info (p2p:write-model-dsd folder files))
                (if info
                  (progn
                    (foreach nm files
                      (setq full (p2p:join folder nm))
                      (p2p:write-open-block f full lsp
                        (strcat "(p2p:batch-prepare-model \""
                                (vl-string-translate "\\" "/" (nth 4 info)) "\")"))
                    )
                    (write-line
                      (strcat "(if (findfile \""
                              (vl-string-translate "\\" "/" (nth 4 info))
                              "\") (prompt \"\\n** Combined PDF skipped: one or more Model setups failed. Check the Model plot-setting errors above.\") "
                              "(progn (prompt \"\\n[DWG2PDFBATCH V10] Publishing Model sheets...\") "
                              "(command \"_.-publish\" \""
                              (vl-string-translate "\\" "/" (car info)) "\")))") f)
                    (write-line
                      (strcat "(if (not (findfile \""
                              (vl-string-translate "\\" "/" (nth 4 info))
                              "\")) (p2p:finalize-model-pdf \""
                              (vl-string-translate "\\" "/" (cadr info)) "\" \""
                              (vl-string-translate "\\" "/" (nth 2 info)) "\" \""
                              (vl-string-translate "\\" "/" (nth 3 info)) "\" \""
                              (vl-string-translate "\\" "/" (car info)) "\"))") f)
                    (write-line
                      (strcat "(if (findfile \""
                              (vl-string-translate "\\" "/" (nth 4 info))
                              "\") (vl-file-delete \""
                              (vl-string-translate "\\" "/" (nth 4 info)) "\"))") f)
                  )
                )
              )
            )
          )
        )
      )
      (write-line "(prompt \"\\n[DWG2PDFBATCH V10] All jobs have been sent. Processed drawings remain open and saved in AutoCAD.\")" f)
      (write-line (strcat "(setvar \"FILEDIA\" " (itoa olddia) ")") f)
      (write-line (strcat "(setvar \"CMDECHO\" " (itoa oldecho) ")") f)
      (write-line (strcat "(setvar \"BACKGROUNDPLOT\" " (itoa oldbg) ")") f)
      ;; Autodesk documents that the final line of a script should be blank.
      (write-line "" f)
      (close f)
      T
    )
  )
)

(defun c:dwg2pdfbatch (/ root folders oldecho olddia oldbg pick lsp conflicts scr)
  ;; Step 1: select the root folder.
  (setq pick (vl-catch-all-apply 'acet-ui-pickdir
              (list "Select root folder" (p2p:trimslash (getvar "dwgprefix")))))
  (if (vl-catch-all-error-p pick)
    (setq root (p2p:trimslash
      (getstring T (strcat "\nEnter full root folder path <"
                           (p2p:trimslash (getvar "dwgprefix")) ">: "))))
    (setq root (if pick (p2p:trimslash pick) nil))
  )
  (if (and root (= root "")) (setq root (p2p:trimslash (getvar "dwgprefix"))))
  (cond
    ((or (null root) (= root "") (not (vl-file-directory-p root)))
      (prompt "\nInvalid folder path.")
    )
    (T
      (progn
        ;; Step 2: intentionally reselect the LSP file, as requested.
        (setq lsp (getfiled
                    "Select DWG2PDF_BATCH_NonDestructive_v10.lsp"
                    (strcat root "\\DWG2PDF_BATCH_NonDestructive_v10.lsp") "lsp" 0))
        (cond
          ((null lsp)
            (prompt "\nBatch cancelled: LISP file was not selected.")
          )
          ((/= (strcase (vl-filename-base lsp))
               "DWG2PDF_BATCH_NONDESTRUCTIVE_V10")
            (prompt "\n** Please select DWG2PDF_BATCH_NonDestructive_v10.lsp.")
          )
          ((not (findfile lsp))
            (prompt "\n** Selected LISP file cannot be found.")
          )
          (T
            (progn
              (setq folders (p2p:folders root))
              (prompt (strcat "\nRoot folder: " root))
              (prompt (strcat "\nFolders to scan: " (itoa (length folders))))
              (setq conflicts (p2p:open-conflicts folders))
              (if conflicts
                (progn
                  (prompt "\n** Batch stopped. Close these DWG files in AutoCAD, then run again:")
                  (foreach full conflicts (prompt (strcat "\n   " full)))
                )
                (progn
                  (setq oldecho (getvar "cmdecho")
                        olddia (getvar "filedia")
                        oldbg   (getvar "backgroundplot")
                        scr (vl-filename-mktemp "DWG2PDF_BATCH_v10_" nil ".scr"))
                  (if (p2p:write-batch-script folders lsp scr oldecho olddia oldbg)
                    (progn
                      (prompt (strcat "\nBatch script created: " scr))
                      (prompt "\nProcessing drawings sequentially with native OPEN commands; drawings remain open until batch completion ...")
                      (command "_.SCRIPT" scr)
                      (prompt "\nDWG2PDFBATCH v10 script returned. Review the [DWG2PDFBATCH V10], [OK] and [FAILED] messages above.")
                    )
                    (prompt "\n** Could not create the batch script.")
                  )
                )
              )
            )
          )
        )
      )
    )
  )
  (princ)
)

(princ "\nDWG2PDFBATCH v10 loaded. Type DWG2PDFBATCH to process a folder tree.")
(princ)
