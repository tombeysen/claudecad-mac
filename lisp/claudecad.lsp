;;; claudecad.lsp -- bridge between Claude and AutoCAD for Mac
;;; Uses core AutoLISP only (no vla-/vlax-/vlr-, which do not exist on Mac).
;;;
;;; Commands defined:
;;;   CCRUN / CC     process the request Claude queued
;;;   CCLIST         list pending Claude changes
;;;   CCACCEPT       pick an object, accept its whole change
;;;   CCACCEPTALL    accept every pending change
;;;   CCREJECT       pick an object, reject its whole change
;;;   CCREJECTALL    reject every pending change
;;;
;;; Review model: Claude's new/modified geometry sits on _CLAUDE_REVIEW with
;;; xdata (role "new", change id, target layer, description). Originals that
;;; Claude modified or erased are kept as "ghost" copies on the locked layer
;;; _CLAUDE_ORIGINAL (the original object itself, so its handle and hatch /
;;; dimension associations survive). Accept: new -> target layer, originals deleted.
;;; Reject: new deleted, originals restored to their own layer untouched.

(setq cc:*version* "0.2.1")
(setq cc:*app* "CLAUDECAD")
(setq cc:*review* "_CLAUDE_REVIEW")
(setq cc:*orig* "_CLAUDE_ORIGINAL")
(if (not (boundp 'cc:*last-id*)) (setq cc:*last-id* nil))

;;; ------------------------------------------------------------------
;;; Basics
;;; ------------------------------------------------------------------

(defun cc:home (/ h)
  (setq h (getenv "HOME"))
  (if (or (not h) (= h ""))
    (setq h (strcat "/Users/" (getvar "LOGINNAME"))))
  h)

(defun cc:dir () (strcat (cc:home) "/ClaudeCAD/queue/"))

;; (cc:try 'fn args) -> (T result) or (nil "error message")
(defun cc:try (fn args / r)
  (if vl-catch-all-apply
    (progn
      (setq r (vl-catch-all-apply fn args))
      (if (vl-catch-all-error-p r)
        (list nil (vl-catch-all-error-message r))
        (list T r)))
    (list T (apply fn args))))

;; open a file as UTF-8 where supported, else default encoding
(defun cc:open (path mode / r)
  (setq r (cc:try 'open (list path mode "utf8")))
  (if (and (car r) (cadr r)) (cadr r) (open path mode)))

(defun cc:p (params key) (cdr (assoc key params)))

(defun cc:fail (msg) (list 'ERR msg))
(defun cc:failed-p (r) (and (listp r) (= (car r) 'ERR)))

(defun cc:p3 (pt)
  (list (float (car pt)) (float (cadr pt))
        (if (caddr pt) (float (caddr pt)) 0.0)))

(defun cc:p2 (pt) (list (float (car pt)) (float (cadr pt))))

(defun cc:d2r (d) (* pi (/ (float d) 180.0)))
(defun cc:r2d (r) (* 180.0 (/ r pi)))

(defun cc:trunc (s n)
  (cond ((not s) "")
        ((> (strlen s) n) (substr s 1 n))
        (T s)))

;; setvar that skips variables this AutoCAD does not have (getvar -> nil)
(defun cc:setv (v val) (if (and val (getvar v)) (setvar v val)))

;;; ------------------------------------------------------------------
;;; JSON writing
;;; ------------------------------------------------------------------

(defun cc:jstr (s / i n c out)
  (if (not s)
    "null"
    (progn
      (setq out "" i 1 n (strlen s))
      (while (<= i n)
        (setq c (substr s i 1))
        (setq out
          (strcat out
            (cond ((= c "\"") "\\\"")
                  ((= c "\\") "\\\\")
                  ((= c "\n") "\\n")
                  ((= c "\r") "\\r")
                  ((= c "\t") "\\t")
                  ((< (ascii c) 32) " ")
                  (T c))))
        (setq i (1+ i)))
      (strcat "\"" out "\""))))

(defun cc:jnum (x / s)
  (cond
    ((not x) "null")
    ((= (type x) 'INT) (itoa x))
    (T
      (setq s (rtos x 2 6))
      ;; strip trailing zeros
      (if (wcmatch s "*.*")
        (progn
          (while (= (substr s (strlen s) 1) "0")
            (setq s (substr s 1 (1- (strlen s)))))
          (if (= (substr s (strlen s) 1) ".")
            (setq s (substr s 1 (1- (strlen s)))))))
      ;; JSON needs a leading zero (DIMZIN may suppress it)
      (cond ((= (substr s 1 1) ".") (setq s (strcat "0" s)))
            ((= (substr s 1 2) "-.") (setq s (strcat "-0" (substr s 2)))))
      (if (or (= s "") (= s "-") (= s "-0")) "0" s))))

(defun cc:jbool (b) (if b "true" "false"))

(defun cc:jpt (p)
  (if p (strcat "[" (cc:jnum (car p)) "," (cc:jnum (cadr p)) "]") "null"))

(defun cc:join (lst sep / out first)
  (setq out "" first T)
  (foreach s lst
    (setq out (if first s (strcat out sep s)) first nil))
  out)

(defun cc:jarr (lst) (strcat "[" (cc:join lst ",") "]"))

;; pairs: list of (key . json-string); pairs with nil value are skipped
(defun cc:jobj (pairs / parts)
  (foreach pr pairs
    (if (cdr pr)
      (setq parts (cons (strcat (cc:jstr (car pr)) ":" (cdr pr)) parts))))
  (strcat "{" (cc:join (reverse parts) ",") "}"))

;;; ------------------------------------------------------------------
;;; Layers, xdata, entity helpers
;;; ------------------------------------------------------------------

(defun cc:ensure-layer (name color)
  (if (not (tblsearch "LAYER" name))
    (entmake (list '(0 . "LAYER") '(100 . "AcDbSymbolTableRecord")
                   '(100 . "AcDbLayerTableRecord") (cons 2 name) '(70 . 0)
                   (cons 62 color) '(6 . "Continuous") '(290 . 0)))))

(defun cc:set-lock (name on / e d f)
  (if (setq e (tblobjname "LAYER" name))
    (progn
      (setq d (entget e) f (cdr (assoc 70 d)))
      (setq f (if on (logior f 4) (logand f (~ 4))))
      (entmod (subst (cons 70 f) (assoc 70 d) d)))))

(defun cc:setup ()
  (if (not (tblsearch "APPID" cc:*app*)) (regapp cc:*app*))
  (cc:ensure-layer cc:*review* 6)
  (cc:ensure-layer cc:*orig* 8))

(defun cc:entset (e code val / d old)
  (setq d (entget e))
  (if (setq old (assoc code d))
    (setq d (subst (cons code val) old d))
    (setq d (append d (list (cons code val)))))
  ;; returns nil when AutoCAD refuses the change
  (if (entmod d) (progn (entupd e) e)))

;; xdata: (role change-id target-layer description)
(defun cc:xd-set (e role chg target desc)
  (entmod
    (append (entget e)
      (list (list -3 (list cc:*app*
                           (cons 1000 role)
                           (cons 1000 chg)
                           (cons 1000 (if target target ""))
                           (cons 1000 (cc:trunc desc 250))))))))

(defun cc:xd-get (e / x)
  (setq x (cdr (assoc -3 (entget e (list cc:*app*)))))
  (if x (mapcar 'cdr (cdr (car x)))))

(defun cc:xd-clear (e)
  (entmod (append (entget e) (list (list -3 (list cc:*app*))))))

(defun cc:layer-err (lay)
  (cond ((or (not lay) (= lay "")) "layer is required")
        ((not (tblsearch "LAYER" lay)) (strcat "Layer does not exist: " lay))
        ((member (strcase lay) (list cc:*review* cc:*orig*))
         "Use the real target layer, not a review layer")
        (T nil)))

;; top-level entities created after ename LAST (or all if LAST is nil)
(defun cc:ents-after (last / e out)
  (setq e (if last (entnext last) (entnext)))
  (while e
    (if (not (member (cdr (assoc 0 (entget e))) '("ATTRIB" "SEQEND" "VERTEX")))
      (setq out (cons e out)))
    (setq e (entnext e)))
  (reverse out))

(defun cc:copy-inplace (e / last made)
  (setq last (entlast))
  (command "_.COPY" e "" "_non" '(0.0 0.0 0.0) "_non" '(0.0 0.0 0.0))
  (while (> (getvar "CMDACTIVE") 0) (command ""))
  (setq made (cc:ents-after last))
  ;; exactly one new object of the same type, otherwise undo the copy
  (if (and (= (length made) 1) (= (cdr (assoc 0 (entget (car made)))) (cdr (assoc 0 (entget e)))))
    (car made)
    (progn (foreach x made (entdel x)) nil)))

(defun cc:mark-new (e chg target desc)
  (if (not (cc:entset e 8 cc:*review*))
    (command "_.CHPROP" e "" "_LA" cc:*review* ""))
  (cc:xd-set e "new" chg target desc)
  e)

;; true when E carries Claude's xdata with ROLE
(defun cc:has-role (e role / xd) (and (setq xd (cc:xd-get e)) (= (car xd) role)))

;; Before Claude modifies an existing object: the ORIGINAL object (same handle,
;; untouched geometry, hatch/dimension associations intact) is parked on the locked
;; layer _CLAUDE_ORIGINAL; Claude works on an in-place copy on _CLAUDE_REVIEW.
;; Reject puts the untouched original back on its layer; accept deletes it.
;; Returns the entity Claude should edit (the copy), or an ERR list.
(defun cc:prepare-modify (e chg desc / xd lay c)
  (setq xd (cc:xd-get e))
  (cond
    ((and xd (= (car xd) "new")) e)
    ((and xd (= (car xd) "ghost"))
     (cc:fail "That object is a kept original; accept or reject its change first"))
    (T
     (setq lay (cdr (assoc 8 (entget e))))
     (cc:set-lock cc:*orig* nil)
     (setq c (cc:copy-inplace e))
     (if (not c)
       (cc:fail (strcat "Could not copy object on layer " lay " (is the layer locked?)"))
       (progn
         (cc:mark-new c chg lay desc)
         (cond
           ((not (cc:has-role c "new"))
            (entdel c)
            (cc:fail (strcat "AutoCAD would not tag the working copy (layer " lay ")")))
           (T
            (if (not (cc:entset e 8 cc:*orig*)) (command "_.CHPROP" e "" "_LA" cc:*orig* ""))
            (cc:xd-set e "ghost" chg lay desc)
            c)))))))

(defun cc:handles->ents (hs / e out bad)
  (foreach h hs
    (setq e (handent h))
    (if (and e (entget e)) (setq out (cons e out)) (setq bad (cons h bad))))
  (if bad
    (cc:fail (strcat "Unknown or deleted handles: " (cc:join (reverse bad) ", ")))
    (reverse out)))

(defun cc:result-ents (chg ents / hs)
  (foreach e ents (setq hs (cons (cc:jstr (cdr (assoc 5 (entget e)))) hs)))
  (cc:jobj (list (cons "change_id" (cc:jstr chg))
                 (cons "handles" (cc:jarr (reverse hs)))
                 (cons "note" (cc:jstr "Placed on _CLAUDE_REVIEW; accept with CCACCEPT/CCACCEPTALL")))))

;;; ------------------------------------------------------------------
;;; Reading the drawing
;;; ------------------------------------------------------------------

(defun cc:units-name (u)
  (cond ((= u 0) "unitless") ((= u 1) "inches") ((= u 2) "feet")
        ((= u 4) "millimeters") ((= u 5) "centimeters") ((= u 6) "meters")
        (T (itoa u))))

;; Real name of a (possibly dynamic, anonymous *U) block reference
(defun cc:eff-name (d / n blk rec xd h e)
  (setq n (cdr (assoc 2 d)))
  (if (and n (wcmatch n "`*U*") (setq blk (tblobjname "BLOCK" n)))
    (progn
      (setq rec (cdr (assoc 330 (entget blk))))
      (setq xd (if rec (cdr (assoc -3 (entget rec '("AcDbBlockRepBTag"))))))
      (if (and xd
               (setq h (cdr (assoc 1005 (cdr (car xd)))))
               (setq e (handent h)))
        (cdr (assoc 2 (entget e)))
        n))
    n))

(defun cc:color (d / c)
  (setq c (cdr (assoc 62 d)))
  (cond ((not c) "\"bylayer\"") ((= c 256) "\"bylayer\"") ((= c 0) "\"byblock\"")
        (T (itoa c))))

(defun cc:attribs (e / a d out)
  (setq a (entnext e))
  (while (and a (= (cdr (assoc 0 (setq d (entget a)))) "ATTRIB"))
    (setq out (cons (cons (cdr (assoc 2 d)) (cc:jstr (cdr (assoc 1 d)))) out))
    (setq a (entnext a)))
  (cc:jobj (reverse out)))

(defun cc:mtext-string (d / s)
  (setq s "")
  (foreach g d (if (= (car g) 3) (setq s (strcat s (cdr g)))))
  (strcat s (cdr (assoc 1 d))))

(defun cc:lwverts (d / out pt)
  (foreach g d
    (cond ((= (car g) 10)
           (if pt (setq out (cons (list pt 0.0) out)))
           (setq pt (cdr g)))
          ((and (= (car g) 42) pt)
           (setq out (cons (list pt (cdr g)) out) pt nil))))
  (if pt (setq out (cons (list pt 0.0) out)))
  (reverse out))

(defun cc:ent-json (e / d typ base extra xd v)
  (setq d (entget e) typ (cdr (assoc 0 d)))
  (setq base (list (cons "handle" (cc:jstr (cdr (assoc 5 d))))
                   (cons "type" (cc:jstr typ))
                   (cons "layer" (cc:jstr (cdr (assoc 8 d))))
                   (cons "color" (cc:color d))
                   (cons "linetype" (if (assoc 6 d) (cc:jstr (cdr (assoc 6 d)))))))
  (setq extra
    (cond
      ((= typ "LINE")
       (list (cons "start" (cc:jpt (cdr (assoc 10 d))))
             (cons "end" (cc:jpt (cdr (assoc 11 d))))
             (cons "length" (cc:jnum (distance (cc:p2 (cdr (assoc 10 d))) (cc:p2 (cdr (assoc 11 d))))))))
      ((= typ "LWPOLYLINE")
       (setq v (cc:lwverts d))
       (list (cons "closed" (cc:jbool (= 1 (logand 1 (cdr (assoc 70 d))))))
             (cons "vertices" (cc:jarr (mapcar '(lambda (x) (cc:jpt (car x))) v)))
             (cons "bulges" (if (cc:any-bulge v)
                              (cc:jarr (mapcar '(lambda (x) (cc:jnum (cadr x))) v))))
             (cons "width" (if (and (assoc 43 d) (/= 0.0 (cdr (assoc 43 d)))) (cc:jnum (cdr (assoc 43 d)))))))
      ((= typ "CIRCLE")
       (list (cons "center" (cc:jpt (cdr (assoc 10 d))))
             (cons "radius" (cc:jnum (cdr (assoc 40 d))))))
      ((= typ "ARC")
       (list (cons "center" (cc:jpt (cdr (assoc 10 d))))
             (cons "radius" (cc:jnum (cdr (assoc 40 d))))
             (cons "start_angle" (cc:jnum (cc:r2d (cdr (assoc 50 d)))))
             (cons "end_angle" (cc:jnum (cc:r2d (cdr (assoc 51 d)))))))
      ((= typ "INSERT")
       (list (cons "block" (cc:jstr (cc:eff-name d)))
             (cons "insertion" (cc:jpt (cdr (assoc 10 d))))
             (cons "scale" (cc:jarr (list (cc:jnum (cdr (assoc 41 d))) (cc:jnum (cdr (assoc 42 d))))))
             (cons "rotation" (cc:jnum (cc:r2d (cdr (assoc 50 d)))))
             (cons "attributes" (if (= 1 (cdr (assoc 66 d))) (cc:attribs e)))))
      ((= typ "TEXT")
       (list (cons "text" (cc:jstr (cdr (assoc 1 d))))
             (cons "position" (cc:jpt (cdr (assoc 10 d))))
             (cons "height" (cc:jnum (cdr (assoc 40 d))))
             (cons "style" (cc:jstr (cdr (assoc 7 d))))
             (cons "rotation" (cc:jnum (cc:r2d (cdr (assoc 50 d)))))))
      ((= typ "MTEXT")
       (list (cons "text" (cc:jstr (cc:mtext-string d)))
             (cons "position" (cc:jpt (cdr (assoc 10 d))))
             (cons "height" (cc:jnum (cdr (assoc 40 d))))
             (cons "width" (cc:jnum (cdr (assoc 41 d))))
             (cons "style" (cc:jstr (cdr (assoc 7 d))))))
      ((= typ "DIMENSION")
       (list (cons "dimstyle" (cc:jstr (cdr (assoc 3 d))))
             (cons "measurement" (cc:jnum (cdr (assoc 42 d))))
             (cons "text_override" (if (/= "" (cdr (assoc 1 d))) (cc:jstr (cdr (assoc 1 d)))))
             (cons "p1" (cc:jpt (cdr (assoc 13 d))))
             (cons "p2" (cc:jpt (cdr (assoc 14 d))))
             (cons "dimline" (cc:jpt (cdr (assoc 10 d))))
             (cons "text_position" (cc:jpt (cdr (assoc 11 d))))))
      ((= typ "HATCH")
       (list (cons "pattern" (cc:jstr (cdr (assoc 2 d))))
             (cons "pattern_scale" (if (assoc 41 d) (cc:jnum (cdr (assoc 41 d)))))
             (cons "pattern_angle" (if (assoc 52 d) (cc:jnum (cc:r2d (cdr (assoc 52 d))))))
             (cons "solid" (cc:jbool (= 1 (cdr (assoc 70 d)))))))
      (T nil)))
  (setq xd (cc:xd-get e))
  (if xd
    (setq extra (append extra
      (list (cons "claude" (cc:jobj (list (cons "role" (cc:jstr (car xd)))
                                          (cons "change_id" (cc:jstr (cadr xd)))
                                          (cons "target_layer" (cc:jstr (caddr xd))))))))))
  (cc:jobj (append base extra)))

;; true if any vertex has a non-zero bulge (plain AutoLISP, no vl-some)
(defun cc:any-bulge (v / r)
  (foreach x v (if (/= 0.0 (cadr x)) (setq r T)))
  r)

;; representative points for the window test
(defun cc:ent-pts (d / typ c r out)
  (setq typ (cdr (assoc 0 d)))
  (cond
    ((member typ '("CIRCLE" "ARC"))
     (setq c (cdr (assoc 10 d)) r (cdr (assoc 40 d)))
     (list c (list (+ (car c) r) (cadr c)) (list (- (car c) r) (cadr c))
           (list (car c) (+ (cadr c) r)) (list (car c) (- (cadr c) r))))
    (T
     (foreach g d
       (if (and (member (car g) '(10 11 13 14)) (listp (cdr g)))
         (setq out (cons (cdr g) out))))
     out)))

(defun cc:in-window (d win / x1 y1 x2 y2 hit)
  (setq x1 (min (nth 0 win) (nth 2 win)) x2 (max (nth 0 win) (nth 2 win))
        y1 (min (nth 1 win) (nth 3 win)) y2 (max (nth 1 win) (nth 3 win)))
  (foreach p (cc:ent-pts d)
    (if (and (>= (car p) x1) (<= (car p) x2) (>= (cadr p) y1) (<= (cadr p) y2))
      (setq hit T)))
  hit)

(defun cc:op-ping (p)
  (cc:jobj (list (cons "version" (cc:jstr cc:*version*))
                 (cons "drawing" (cc:jstr (getvar "DWGNAME")))
                 (cons "folder" (cc:jstr (getvar "DWGPREFIX")))
                 (cons "units" (cc:jstr (cc:units-name (getvar "INSUNITS"))))
                 (cons "catch_all" (cc:jbool vl-catch-all-apply)))))

(defun cc:op-drawing-info (p / r out d e ss i lays types blocks n name key pr pending)
  ;; layers
  (setq r (tblnext "LAYER" T))
  (while r
    (setq e (entget (tblobjname "LAYER" (cdr (assoc 2 r)))))
    (setq lays (cons
      (cc:jobj (list (cons "name" (cc:jstr (cdr (assoc 2 r))))
                     (cons "color" (itoa (abs (cdr (assoc 62 r)))))
                     (cons "on" (cc:jbool (>= (cdr (assoc 62 r)) 0)))
                     (cons "frozen" (cc:jbool (= 1 (logand 1 (cdr (assoc 70 r))))))
                     (cons "locked" (cc:jbool (= 4 (logand 4 (cdr (assoc 70 r))))))
                     (cons "linetype" (cc:jstr (cdr (assoc 6 r))))
                     (cons "lineweight" (if (assoc 370 e) (itoa (cdr (assoc 370 e)))))
                     (cons "plot" (cc:jbool (/= 0 (if (assoc 290 e) (cdr (assoc 290 e)) 1))))))
      lays))
    (setq r (tblnext "LAYER")))
  ;; counts per layer / type / block (one pass)
  (setq ss (ssget "_X") i 0)
  (if ss
    (while (< i (sslength ss))
      (setq d (entget (ssname ss i)))
      (setq key (cdr (assoc 8 d)))
      (setq types (cc:tally (cdr (assoc 0 d)) types))
      (setq out (cc:tally key out))
      (if (= (cdr (assoc 0 d)) "INSERT")
        (setq blocks (cc:tally (cc:eff-name d) blocks)))
      (if (assoc -3 (entget (ssname ss i) (list cc:*app*))) (setq pending T))
      (setq i (1+ i))))
  ;; block definitions
  (setq r (tblnext "BLOCK" T) n nil)
  (while r
    (setq name (cdr (assoc 2 r)))
    (if (not (wcmatch name "`**"))
      (setq n (cons
        (cc:jobj (list (cons "name" (cc:jstr name))
                       (cons "xref" (cc:jbool (= 4 (logand 4 (cdr (assoc 70 r))))))
                       (cons "attributes" (cc:jarr (mapcar 'cc:jstr (cc:attdef-tags (cdr (assoc -2 r))))))
                       (cons "references" (itoa (if (setq pr (assoc name blocks)) (cdr pr) 0)))))
        n)))
    (setq r (tblnext "BLOCK")))
  (cc:jobj
    (list
      (cons "drawing" (cc:jstr (getvar "DWGNAME")))
      (cons "units" (cc:jstr (cc:units-name (getvar "INSUNITS"))))
      (cons "current_space" (cc:jstr (getvar "CTAB")))
      (cons "current_layer" (cc:jstr (getvar "CLAYER")))
      (cons "current_dimstyle" (cc:jstr (getvar "DIMSTYLE")))
      (cons "current_textstyle" (cc:jstr (getvar "TEXTSTYLE")))
      (cons "ltscale" (cc:jnum (getvar "LTSCALE")))
      (cons "dimscale" (cc:jnum (getvar "DIMSCALE")))
      (cons "extents" (cc:jarr (list (cc:jpt (getvar "EXTMIN")) (cc:jpt (getvar "EXTMAX")))))
      (cons "layers" (cc:jarr (reverse lays)))
      (cons "entities_per_layer" (cc:jobj (mapcar '(lambda (x) (cons (car x) (itoa (cdr x)))) out)))
      (cons "entities_per_type" (cc:jobj (mapcar '(lambda (x) (cons (car x) (itoa (cdr x)))) types)))
      (cons "blocks" (cc:jarr (reverse n)))
      (cons "dimstyles" (cc:jarr (cc:dimstyles)))
      (cons "textstyles" (cc:jarr (cc:textstyles)))
      (cons "linetypes" (cc:jarr (cc:tblnames "LTYPE")))
      (cons "pending_claude_changes" (cc:jbool pending)))))

(defun cc:tally (key lst / pr)
  (if (setq pr (assoc key lst))
    (subst (cons key (1+ (cdr pr))) pr lst)
    (cons (cons key 1) lst)))

(defun cc:attdef-tags (e / d out)
  (while e
    (setq d (entget e))
    (if (= (cdr (assoc 0 d)) "ATTDEF") (setq out (cons (cdr (assoc 2 d)) out)))
    (setq e (entnext e)))
  (reverse out))

(defun cc:tblnames (tbl / r out)
  (setq r (tblnext tbl T))
  (while r (setq out (cons (cc:jstr (cdr (assoc 2 r))) out) r (tblnext tbl)))
  (reverse out))

(defun cc:dimstyles (/ r out)
  (setq r (tblnext "DIMSTYLE" T))
  (while r
    (setq out (cons
      (cc:jobj (list (cons "name" (cc:jstr (cdr (assoc 2 r))))
                     (cons "dimscale" (if (assoc 40 r) (cc:jnum (cdr (assoc 40 r)))))
                     (cons "text_height" (if (assoc 140 r) (cc:jnum (cdr (assoc 140 r)))))
                     (cons "arrow_size" (if (assoc 41 r) (cc:jnum (cdr (assoc 41 r)))))
                     (cons "linear_factor" (if (assoc 144 r) (cc:jnum (cdr (assoc 144 r)))))
                     (cons "decimals" (if (assoc 271 r) (itoa (cdr (assoc 271 r)))))))
      out))
    (setq r (tblnext "DIMSTYLE")))
  (reverse out))

(defun cc:textstyles (/ r out)
  (setq r (tblnext "STYLE" T))
  (while r
    (if (/= 1 (logand 1 (cdr (assoc 70 r))))
      (setq out (cons
        (cc:jobj (list (cons "name" (cc:jstr (cdr (assoc 2 r))))
                       (cons "height" (cc:jnum (cdr (assoc 40 r))))
                       (cons "font" (cc:jstr (cdr (assoc 3 r))))))
        out)))
    (setq r (tblnext "STYLE")))
  (reverse out))

;; params: types, layer, block, window (x1 y1 x2 y2), handles, space, limit, offset
(defun cc:op-query (p / flt ss i e d lst win blk lim off total out hs)
  (setq lim (if (cc:p p "limit") (fix (cc:p p "limit")) 300)
        off (if (cc:p p "offset") (fix (cc:p p "offset")) 0)
        win (cc:p p "window")
        blk (cc:p p "block"))
  (if (setq hs (cc:p p "handles"))
    (progn
      (setq lst (cc:handles->ents hs)))
    (progn
      (if (cc:p p "types") (setq flt (cons (cons 0 (strcase (cc:p p "types"))) flt)))
      (if blk (setq flt (cons '(0 . "INSERT") flt)))
      (if (cc:p p "layer") (setq flt (cons (cons 8 (cc:p p "layer")) flt)))
      (if (/= (cc:p p "space") "any")
        (setq flt (cons (cons 410 (if (cc:p p "space") (cc:p p "space") "Model")) flt)))
      (setq ss (if flt (ssget "_X" flt) (ssget "_X")) i 0)
      (if ss
        (while (< i (sslength ss))
          (setq e (ssname ss i) d (entget e))
          (if (and (or (not win) (cc:in-window d win))
                   (or (not blk) (wcmatch (strcase (cc:eff-name d)) (strcase blk))))
            (setq lst (cons e lst)))
          (setq i (1+ i))))
      (setq lst (reverse lst))))
  (if (cc:failed-p lst)
    lst
    (cc:query-result lst off lim)))

(defun cc:query-result (lst off lim / total i out)
  (setq total (length lst) i 0)
  (foreach e lst
    (if (and (>= i off) (< i (+ off lim)))
      (setq out (cons (cc:ent-json e) out)))
    (setq i (1+ i)))
  (cc:jobj (list (cons "total" (itoa total))
                 (cons "returned" (itoa (length out)))
                 (cons "truncated" (cc:jbool (> total (+ off lim))))
                 (cons "entities" (cc:jarr (reverse out))))))

;; params: prompt (bool), message
(defun cc:op-selection (p / ss i out lim)
  (setq ss (ssget "_I"))
  (if (and (not ss) (cc:p p "prompt"))
    (progn
      (princ (strcat "\nClaude: " (if (cc:p p "message") (cc:p p "message") "select objects") ": "))
      (setq ss (ssget))))
  (setq i 0 lim 300)
  (if ss
    (while (and (< i (sslength ss)) (< i lim))
      (setq out (cons (cc:ent-json (ssname ss i)) out) i (1+ i))))
  (cc:jobj (list (cons "count" (itoa (if ss (sslength ss) 0)))
                 (cons "entities" (cc:jarr (reverse out))))))

;;; ------------------------------------------------------------------
;;; Creating geometry
;;; ------------------------------------------------------------------

;; entmake on the review layer, then tag. Returns entity or ERR.
(defun cc:make (data p / e)
  ;; layer right after the type code (order matters for LWPOLYLINE/MTEXT)
  (if (entmake (cons (car data) (cons (cons 8 cc:*review*) (cdr data))))
    (progn
      (setq e (entlast))
      (cc:xd-set e "new" (cc:p p "change_id") (cc:p p "layer") (cc:p p "description"))
      e)
    (cc:fail "AutoCAD refused to create the object (entmake failed)")))

(defun cc:create (p data / err e)
  (cond
    ((setq err (cc:layer-err (cc:p p "layer"))) (cc:fail err))
    ((cc:failed-p (setq e (cc:make data p))) e)
    (T (cc:result-ents (cc:p p "change_id") (list e)))))

(defun cc:op-line (p)
  (cc:create p (list '(0 . "LINE")
                     (cons 10 (cc:p3 (cc:p p "start")))
                     (cons 11 (cc:p3 (cc:p p "end"))))))

(defun cc:op-polyline (p / pts bul data i)
  (setq pts (cc:p p "points") bul (cc:p p "bulges") i 0)
  (if (< (length pts) 2)
    (cc:fail "polyline needs at least 2 points")
    (progn
      (setq data (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") '(100 . "AcDbPolyline")
                       (cons 90 (length pts))
                       (cons 70 (if (cc:p p "closed") 1 0))))
      (if (cc:p p "width") (setq data (append data (list (cons 43 (float (cc:p p "width")))))))
      (foreach pt pts
        (setq data (append data (list (cons 10 (cc:p2 pt))
                                      (cons 42 (if (and bul (nth i bul)) (float (nth i bul)) 0.0)))))
        (setq i (1+ i)))
      (cc:create p data))))

(defun cc:op-circle (p)
  (cc:create p (list '(0 . "CIRCLE")
                     (cons 10 (cc:p3 (cc:p p "center")))
                     (cons 40 (float (cc:p p "radius"))))))

(defun cc:op-arc (p)
  (cc:create p (list '(0 . "ARC")
                     (cons 10 (cc:p3 (cc:p p "center")))
                     (cons 40 (float (cc:p p "radius")))
                     (cons 50 (cc:d2r (cc:p p "start_angle")))
                     (cons 51 (cc:d2r (cc:p p "end_angle"))))))

(defun cc:op-text (p / s style h data)
  (setq s (cc:p p "text")
        style (if (cc:p p "style") (cc:p p "style") (getvar "TEXTSTYLE"))
        h (if (cc:p p "height") (float (cc:p p "height")) (getvar "TEXTSIZE")))
  (cond
    ((or (not s) (= s "")) (cc:fail "text is required"))
    ((not (tblsearch "STYLE" style)) (cc:fail (strcat "Text style does not exist: " style)))
    (T
     (setq data (list '(0 . "MTEXT") '(100 . "AcDbEntity") '(100 . "AcDbMText")
                      (cons 10 (cc:p3 (cc:p p "position")))
                      (cons 40 h)
                      (cons 41 (if (cc:p p "width") (float (cc:p p "width")) 0.0))
                      (cons 71 (if (cc:p p "attachment") (fix (cc:p p "attachment")) 1))
                      (cons 7 style)
                      (cons 50 (cc:d2r (if (cc:p p "rotation") (cc:p p "rotation") 0.0)))))
     ;; long strings: 250-char chunks in group 3, remainder in group 1
     (while (> (strlen s) 250)
       (setq data (append data (list (cons 3 (substr s 1 250)))) s (substr s 251)))
     (cc:create p (append data (list (cons 1 s)))))))

;;; command-based ops: run on current layer, then move result to review

(defun cc:op-insert (p / name err last e a d attrs sc rot)
  (setq name (cc:p p "block")
        sc (if (cc:p p "scale") (float (cc:p p "scale")) 1.0)
        rot (if (cc:p p "rotation") (float (cc:p p "rotation")) 0.0)
        attrs (cc:p p "attributes"))
  (cond
    ((setq err (cc:layer-err (cc:p p "layer"))) (cc:fail err))
    ((not (tblsearch "BLOCK" name)) (cc:fail (strcat "Block does not exist in this drawing: " name)))
    (T
     (setq last (entlast))
     (cc:setv "ATTREQ" 0)
     (command "_.-INSERT" name "_non" (cc:p3 (cc:p p "point")) sc sc rot)
     (while (> (getvar "CMDACTIVE") 0) (command ""))
     (setq e (entlast))
     (if (equal e last)
       (cc:fail "Insert failed")
       (progn
         (setq a (entnext e))
         (while (and a (= (cdr (assoc 0 (setq d (entget a)))) "ATTRIB"))
           (if (assoc (cdr (assoc 2 d)) attrs)
             (entmod (subst (cons 1 (cdr (assoc (cdr (assoc 2 d)) attrs))) (assoc 1 d) d)))
           (setq a (entnext a)))
         (entupd e)
         (cc:mark-new e (cc:p p "change_id") (cc:p p "layer") (cc:p p "description"))
         (cc:result-ents (cc:p p "change_id") (list e)))))))

;; params: p1 p2 dimline_point, aligned (bool), rotation, dimstyle, text, layer
(defun cc:op-dim (p / err style old last e)
  (setq style (cc:p p "dimstyle") old (getvar "DIMSTYLE"))
  (cond
    ((setq err (cc:layer-err (cc:p p "layer"))) (cc:fail err))
    ((and style (not (tblsearch "DIMSTYLE" style))) (cc:fail (strcat "Dimension style does not exist: " style)))
    (T
     (if (and style (/= (strcase style) (strcase old))) (command "_.-DIMSTYLE" "_R" style))
     (setq last (entlast))
     (cond
       ((cc:p p "aligned")
        (command "_.DIMALIGNED" "_non" (cc:p3 (cc:p p "p1")) "_non" (cc:p3 (cc:p p "p2"))
                 "_non" (cc:p3 (cc:p p "dimline_point"))))
       ((cc:p p "rotation")
        (command "_.DIMLINEAR" "_non" (cc:p3 (cc:p p "p1")) "_non" (cc:p3 (cc:p p "p2"))
                 "_R" (cc:p p "rotation") "_non" (cc:p3 (cc:p p "dimline_point"))))
       (T
        (command "_.DIMLINEAR" "_non" (cc:p3 (cc:p p "p1")) "_non" (cc:p3 (cc:p p "p2"))
                 "_non" (cc:p3 (cc:p p "dimline_point")))))
     (while (> (getvar "CMDACTIVE") 0) (command ""))
     (setq e (entlast))
     (if (and style (/= (strcase style) (strcase old))) (command "_.-DIMSTYLE" "_R" old))
     (if (equal e last)
       (cc:fail "Dimension was not created")
       (progn
         (if (cc:p p "text") (cc:entset e 1 (cc:p p "text")))
         (cc:mark-new e (cc:p p "change_id") (cc:p p "layer") (cc:p p "description"))
         (cc:result-ents (cc:p p "change_id") (list e)))))))

;;; ------------------------------------------------------------------
;;; Modifying existing geometry
;;; ------------------------------------------------------------------

;; resolve handles and prepare each for modification. Returns list or ERR.
(defun cc:prepare-handles (p / ents r out)
  (setq ents (cc:handles->ents (cc:p p "handles")))
  (if (cc:failed-p ents)
    ents
    (progn
      (foreach e ents
        (if (not (cc:failed-p r))
          (progn
            (setq r (cc:prepare-modify e (cc:p p "change_id") (cc:p p "description")))
            (if (not (cc:failed-p r)) (setq out (cons r out))))))
      (cc:set-lock cc:*orig* T)
      (if (cc:failed-p r) r (reverse out)))))

(defun cc:ss-of (ents / ss)
  (setq ss (ssadd))
  (foreach e ents (ssadd e ss))
  ss)

(defun cc:op-move (p / ents)
  (setq ents (cc:prepare-handles p))
  (if (cc:failed-p ents)
    ents
    (progn
      (command "_.MOVE" (cc:ss-of ents) "" "_non" '(0.0 0.0 0.0) "_non" (cc:p3 (cc:p p "displacement")))
      (cc:result-ents (cc:p p "change_id") ents))))

(defun cc:op-rotate (p / ents)
  (setq ents (cc:prepare-handles p))
  (if (cc:failed-p ents)
    ents
    (progn
      (command "_.ROTATE" (cc:ss-of ents) "" "_non" (cc:p3 (cc:p p "base")) (cc:p p "angle"))
      (cc:result-ents (cc:p p "change_id") ents))))

(defun cc:op-copy (p / ents last new lay err xd)
  (setq ents (cc:handles->ents (cc:p p "handles")))
  (cond
    ((cc:failed-p ents) ents)
    ((and (cc:p p "layer") (setq err (cc:layer-err (cc:p p "layer")))) (cc:fail err))
    (T
     (setq last (entlast))
     (command "_.COPY" (cc:ss-of ents) "" "_non" '(0.0 0.0 0.0) "_non" (cc:p3 (cc:p p "displacement")))
     (while (> (getvar "CMDACTIVE") 0) (command ""))
     (setq new (cc:ents-after last))
     (foreach e new
       (setq xd (cc:xd-get e))
       ;; a copy of a pending Claude object targets that object's real layer, never the review layer
       (setq lay (cond ((cc:p p "layer"))
                       ((and xd (= (car xd) "new")) (caddr xd))
                       (T (cdr (assoc 8 (entget e))))))
       (cc:xd-clear e)
       (cc:mark-new e (cc:p p "change_id") lay (cc:p p "description")))
     (cc:result-ents (cc:p p "change_id") new))))

(defun cc:op-erase (p / ents xd out lay)
  (setq ents (cc:handles->ents (cc:p p "handles")))
  (if (cc:failed-p ents)
    ents
    (progn
      (cc:set-lock cc:*orig* nil)
      (foreach e ents
        (setq xd (cc:xd-get e))
        (cond
          ((and xd (= (car xd) "new")) (entdel e))
          ((and xd (= (car xd) "ghost")) nil)
          (T
           (setq lay (cdr (assoc 8 (entget e))))
           (cc:entset e 8 cc:*orig*)
           (cc:xd-set e "ghost" (cc:p p "change_id") lay (cc:p p "description"))
           (setq out (cons e out)))))
      (cc:set-lock cc:*orig* T)
      (cc:jobj (list (cons "change_id" (cc:jstr (cc:p p "change_id")))
                     (cons "marked_for_deletion" (itoa (length out)))
                     (cons "note" (cc:jstr "Originals kept on _CLAUDE_ORIGINAL until accepted")))))))

(defun cc:op-set-layer (p / err ents)
  (if (setq err (cc:layer-err (cc:p p "layer")))
    (cc:fail err)
    (progn
      (setq ents (cc:prepare-handles p))
      (if (cc:failed-p ents)
        ents
        (progn
          (foreach e ents
            (cc:xd-set e "new" (cc:p p "change_id") (cc:p p "layer") (cc:p p "description")))
          (cc:result-ents (cc:p p "change_id") ents))))))

;; params: handle, distance, side_point, layer (optional)
(defun cc:op-offset (p / e last new lay err)
  (setq e (handent (cc:p p "handle")))
  (cond
    ((not (and e (entget e))) (cc:fail "Unknown handle"))
    ((and (cc:p p "layer") (setq err (cc:layer-err (cc:p p "layer")))) (cc:fail err))
    (T
     (setq lay (if (cc:p p "layer") (cc:p p "layer") (cdr (assoc 8 (entget e)))))
     (setq last (entlast))
     (cc:setv "OFFSETERASE" 0)
     (command "_.OFFSET" (float (cc:p p "distance")) e "_non" (cc:p3 (cc:p p "side_point")) "")
     (while (> (getvar "CMDACTIVE") 0) (command ""))
     (setq new (cc:ents-after last))
     (if (not new)
       (cc:fail "Offset produced nothing")
       (progn
         (foreach n new
           (cc:xd-clear n)
           (cc:mark-new n (cc:p p "change_id") lay (cc:p p "description")))
         (cc:result-ents (cc:p p "change_id") new))))))

;; params: window (x1 y1 x2 y2), displacement. Stretches everything the
;; crossing window touches (like the STRETCH command), keeping ghosts.
(defun cc:op-stretch (p / win p1 p2 m ss i ents r copies)
  (setq win (cc:p p "window")
        p1 (list (min (nth 0 win) (nth 2 win)) (min (nth 1 win) (nth 3 win)) 0.0)
        p2 (list (max (nth 0 win) (nth 2 win)) (max (nth 1 win) (nth 3 win)) 0.0)
        m (max (- (car p2) (car p1)) (- (cadr p2) (cadr p1)) 50.0))
  (if (/= (getvar "CTAB") "Model") (setvar "CTAB" "Model"))
  (command "_.ZOOM" "_W" (list (- (car p1) m) (- (cadr p1) m)) (list (+ (car p2) m) (+ (cadr p2) m)))
  (cc:set-lock cc:*orig* T)
  (setq ss (ssget "_C" p1 p2) i 0)
  (if (not ss)
    (progn (command "_.ZOOM" "_P") (cc:fail "Nothing inside the stretch window"))
    (progn
      (while (< i (sslength ss)) (setq ents (cons (ssname ss i) ents) i (1+ i)))
      (foreach e ents
        (if (not (cc:failed-p r))
          (progn
            (setq r (cc:prepare-modify e (cc:p p "change_id") (cc:p p "description")))
            (if (not (cc:failed-p r)) (setq copies (cons r copies))))))
      ;; originals are now on the locked layer, so the crossing window only
      ;; catches the copies
      (cc:set-lock cc:*orig* T)
      (if (cc:failed-p r)
        (progn (command "_.ZOOM" "_P") r)
        (progn
          (command "_.STRETCH" "_C" p1 p2 "" "_non" '(0.0 0.0 0.0) "_non" (cc:p3 (cc:p p "displacement")))
          (command "_.ZOOM" "_P")
          (cc:result-ents (cc:p p "change_id") (reverse copies)))))))

;; params: handle, vertices ((x y) ...), bulges (optional), closed (optional T/nil; omitted = keep)
;; Replaces the vertex list of an LWPOLYLINE (works on a copy if it is an original).
(defun cc:op-set-vertices (p / ents e d head tail seen pts bul i data closed)
  (setq ents (cc:prepare-handles (list (cons "handles" (list (cc:p p "handle")))
                                       (assoc "change_id" p) (assoc "description" p))))
  (cond
    ((cc:failed-p ents) ents)
    ((/= (cdr (assoc 0 (entget (car ents)))) "LWPOLYLINE") (cc:fail "set_vertices only works on LWPOLYLINE"))
    ((< (length (cc:p p "vertices")) 2) (cc:fail "need at least 2 vertices"))
    (T
     (setq e (car ents) d (entget e) pts (cc:p p "vertices") bul (cc:p p "bulges") i 0)
     ;; header = groups before the first vertex, tail = non-vertex groups after
     (foreach g d
       (cond ((= (car g) 10) (setq seen T))
             ((member (car g) '(40 41 42 91)) (if (not seen) (setq head (cons g head))))
             ((= (car g) 90) nil)
             ((not seen) (setq head (cons g head)))
             ((not (member (car g) '(-1 5 330))) (setq tail (cons g tail)))))
     (setq head (vl-remove-if-cc '(lambda (g) (member (car g) '(-1 5 330 40 41 42 91))) (reverse head)))
     (setq closed (if (assoc "closed" p) (if (cc:p p "closed") 1 0) (logand 1 (cdr (assoc 70 d)))))
     (setq closed (logior (logand (cdr (assoc 70 d)) (~ 1)) closed))
     ;; DXF order is ... 100 AcDbPolyline, 90 count, 70 flags ...: drop 70 from the header and
     ;; put 90 + 70 together (70 before 90 made AutoCAD drop the closed flag)
     (setq head (vl-remove-if-cc '(lambda (g) (= (car g) 70)) head))
     (setq data (append head (list (cons 90 (length pts)) (cons 70 closed))))
     (foreach pt pts
       (setq data (append data (list (cons 10 (cc:p2 pt))
                                     (cons 42 (if (and bul (nth i bul)) (float (nth i bul)) 0.0)))))
       (setq i (1+ i)))
     (setq data (append (list (assoc -1 d)) data (reverse tail)))
     (if (entmod data)
       (progn
         (entupd e)
         ;; belt and braces: make sure the closed flag really took
         (if (/= (logand 1 (cdr (assoc 70 (entget e)))) (logand 1 closed))
           (cc:entset e 70 closed))
         (if (/= (logand 1 (cdr (assoc 70 (entget e)))) (logand 1 closed))
           (cc:fail "Vertices changed, but AutoCAD would not set the closed flag")
           (cc:result-ents (cc:p p "change_id") (list e))))
       (cc:fail "AutoCAD refused the new vertex list (entmod failed)")))))

(defun vl-remove-if-cc (fn lst / out)
  (foreach x lst (if (not (apply fn (list x))) (setq out (cons x out))))
  (reverse out))

;; params: handles (closed boundary objects), pattern, scale, angle, layer
;; Creates one associative hatch per boundary with the existing pattern definition.
(defun cc:op-hatch (p / err ents last e made bad)
  (setq ents (cc:handles->ents (cc:p p "handles")))
  (cond
    ((setq err (cc:layer-err (cc:p p "layer"))) (cc:fail err))
    ((cc:failed-p ents) ents)
    (T
     (cc:setv "HPNAME" (cc:p p "pattern"))
     (if (/= (strcase (getvar "HPNAME")) (strcase (cc:p p "pattern")))
       (cc:fail (strcat "Hatch pattern not available on this Mac: " (cc:p p "pattern")))
       (progn
         (cc:setv "HPSCALE" (float (if (cc:p p "scale") (cc:p p "scale") 1.0)))
         (cc:setv "HPANG" (cc:d2r (if (cc:p p "angle") (cc:p p "angle") 0.0)))
         (cc:setv "HPASSOC" 1)
         ;; one separate hatch per contour (tom's rule), each associative
         (foreach b ents
           (if (not bad)
             (progn
               (setq last (entlast))
               (command "_.-HATCH" "_S" b "" "")
               (while (> (getvar "CMDACTIVE") 0) (command ""))
               (setq e (entlast))
               (if (or (equal e last) (/= (cdr (assoc 0 (entget e))) "HATCH"))
                 (setq bad (cdr (assoc 5 (entget b))))
                 (progn
                   (cc:mark-new e (cc:p p "change_id") (cc:p p "layer") (cc:p p "description"))
                   (setq made (cons e made)))))))
         (if bad
           (cc:fail (strcat "Hatch was not created for boundary " bad " (is it closed?)"))
           (cc:result-ents (cc:p p "change_id") (reverse made))))))))

;;; ------------------------------------------------------------------
;;; Hatch audit: find non-associative hatches, re-create them associatively
;;; on the closed contours they were made from, colour the ones it cannot match
;;; ------------------------------------------------------------------

(setq cc:*htol* 0.01)

;; add point to list unless an equal point (tolerance) is already there
(defun cc:pt-add (pt lst / hit)
  (setq pt (list (car pt) (cadr pt)))
  (foreach q lst (if (equal q pt cc:*htol*) (setq hit T)))
  (if hit lst (cons pt lst)))

(defun cc:bbox (pts / x0 y0 x1 y1)
  (foreach p pts
    (if (or (not x0) (< (car p) x0)) (setq x0 (car p)))
    (if (or (not y0) (< (cadr p) y0)) (setq y0 (cadr p)))
    (if (or (not x1) (> (car p) x1)) (setq x1 (car p)))
    (if (or (not y1) (> (cadr p) y1)) (setq y1 (cadr p))))
  (if x0 (list x0 y0 x1 y1)))

(defun cc:bb-equal (a b) (and a b (equal a b cc:*htol*)))

;; a inside b (bounding boxes, b larger)
(defun cc:bb-inside (a b)
  (and (>= (car a) (- (car b) cc:*htol*)) (>= (cadr a) (- (cadr b) cc:*htol*))
       (<= (caddr a) (+ (caddr b) cc:*htol*)) (<= (cadddr a) (+ (cadddr b) cc:*htol*))
       (not (cc:bb-equal a b))))

;; Parse the boundary loops of a HATCH entity list.
;; Returns list of loops: (flags points sources circle) where points are the corner points,
;; sources the associated boundary enames, circle (center radius) for a single full-circle edge.
(defun cc:hatch-loops (d / in loops cur poly etype pts srcs circ arcs c r a1 a2)
  (foreach g d
    (cond
      ((and (= (car g) 100) (= (cdr g) "AcDbHatch")) (setq in 'pre))
      ((not in) nil)
      ((= in 'done) nil)
      ((and (eq in 'pre) (= (car g) 91)) (setq in 'loops))
      ((not (eq in 'loops)) nil)
      ((= (car g) 75)
       (if cur (setq loops (cons (list (car cur) pts srcs circ arcs) loops)))
       (setq cur nil in 'done))
      ((= (car g) 92)
       (if cur (setq loops (cons (list (car cur) pts srcs circ arcs) loops)))
       (setq cur (list (cdr g)) poly (= 2 (logand 2 (cdr g))) etype nil pts nil srcs nil circ nil arcs 0))
      ((= (car g) 330) (setq srcs (cons (cdr g) srcs)))
      (poly
       (if (= (car g) 10) (setq pts (cc:pt-add (cdr g) pts))))
      ((= (car g) 72) (setq etype (cdr g) c nil r nil a1 nil a2 nil))
      ((= etype 1)
       (if (member (car g) '(10 11)) (setq pts (cc:pt-add (cdr g) pts))))
      ((= etype 2)
       (cond ((= (car g) 10) (setq c (cdr g)))
             ((= (car g) 40) (setq r (cdr g)))
             ((= (car g) 50) (setq a1 (cdr g)))
             ((= (car g) 51) (setq a2 (cdr g)))
             ;; arc end points are shared with the neighbouring line edges; a full arc is a circle
             ((= (car g) 73)
              (setq arcs (1+ arcs))
              (if (or (equal (abs (- a2 a1)) 360.0 1e-6) (equal (abs (- a2 a1)) (* 2 pi) 1e-9))
                (setq circ (list (list (car c) (cadr c)) r))))))
      ((member etype '(3 4)) (setq arcs -1000))))  ; ellipse/spline edge: cannot match reliably
  (reverse loops))

;; closed contour candidates in model space: (ename bbox points circle)
(defun cc:closed-contours (/ ss i e d out pts)
  (setq ss (ssget "_X" '((410 . "Model") (-4 . "<OR") (0 . "CIRCLE")
                         (-4 . "<AND") (0 . "LWPOLYLINE") (-4 . "&") (70 . 1) (-4 . "AND>")
                         (-4 . "OR>"))) i 0)
  (if ss
    (while (< i (sslength ss))
      (setq e (ssname ss i) d (entget e) i (1+ i))
      (if (and (not (member (strcase (cdr (assoc 8 d))) (list cc:*review* cc:*orig*)))
               (not (cc:layer-hidden (cdr (assoc 8 d)))))
        (if (= (cdr (assoc 0 d)) "CIRCLE")
          (setq out (cons (list e nil nil (list (cc:p2 (cdr (assoc 10 d))) (cdr (assoc 40 d)))) out))
          (progn
            (setq pts nil)
            (foreach g d (if (= (car g) 10) (setq pts (cc:pt-add (cdr g) pts))))
            (setq out (cons (list e (cc:bbox pts) pts nil) out)))))))
  out)

;; closed contours that match a loop exactly (same corner points)
(defun cc:loop-matches (loop contours / pts circ bb out ok)
  (setq pts (cadr loop) circ (cadddr loop) bb (cc:bbox pts))
  (foreach k contours
    (cond
      ((and circ (cadddr k))
       (if (and (equal (car circ) (car (cadddr k)) cc:*htol*)
                (equal (cadr circ) (cadr (cadddr k)) cc:*htol*))
         (setq out (cons (car k) out))))
      ((and (not circ) pts (cadr k) (cc:bb-equal bb (cadr k))
            (= (length pts) (length (caddr k))))
       (setq ok T)
       (foreach p pts (if (not (cc:pt-in p (caddr k))) (setq ok nil)))
       (if ok (setq out (cons (car k) out))))))
  out)

(defun cc:pt-in (p lst / hit)
  (foreach q lst (if (equal p q cc:*htol*) (setq hit T)))
  hit)

;; enames of a loop's source boundaries that still exist
(defun cc:live (enames / out)
  (foreach e enames (if (and e (entget e)) (setq out (cons e out))))
  out)

(defun cc:hatch-associative-p (d loops / ok)
  (setq ok (= 1 (cdr (assoc 71 d))))
  (foreach l loops (if (not (cc:live (caddr l))) (setq ok nil)))
  ok)

;; Analyse one hatch. Returns (status reason groups) with status "ok" | "fix" | "uncertain";
;; groups = list of boundary-ename lists, one hatch per group (outer contour + its islands).
(defun cc:hatch-plan (e contours / d loops chosen bbs outer groups reason m lay)
  (setq d (entget e) lay (cdr (assoc 8 d)))
  (setq loops (cc:hatch-loops d))
  (cond
    ((cc:xd-get e) (list "skip" "pending Claude change" nil))
    ((null loops) (list "uncertain" "no boundary loops" nil))
    ((cc:hatch-associative-p d loops) (list "ok" nil nil))
    ((and (assoc 450 d) (= 1 (cdr (assoc 450 d)))) (list "uncertain" "gradient fill" nil))
    ((= 0 (cdr (assoc 76 d))) (list "uncertain" "user-defined pattern" nil))
    (T
     (foreach l loops
       (if (not reason)
         (cond
           ((< (nth 4 l) 0) (setq reason "ellipse or spline edge"))
           (T
            (setq m (cc:loop-matches l contours))
            (cond ((null m) (setq reason "no closed contour matches"))
                  ((> (length m) 1)
                   ;; identical stacked contours: prefer one that is not on a hatch layer
                   (setq chosen (cons (cc:prefer m) chosen)))
                  (T (setq chosen (cons (car m) chosen))))))))
     (if reason
       (list "uncertain" reason nil)
       (progn
         (setq chosen (reverse chosen))
         ;; group islands with their outer contour (bounding-box nesting)
         (setq bbs (mapcar '(lambda (k) (cons k (cc:ent-bbox k))) chosen))
         (foreach b bbs
           (if (not (cc:contained-by b bbs))
             (setq outer (cons b outer))))
         (foreach o (reverse outer)
           (setq groups
             (cons (cons (car o)
                         (mapcar 'car
                           (vl-remove-if-cc '(lambda (b) (or (eq (car b) (car o)) (not (cc:bb-inside (cdr b) (cdr o)))))
                                            bbs)))
                   groups)))
         (list "fix" nil (reverse groups)))))))

(defun cc:prefer (enames / best)
  (foreach e enames
    (if (and (not best) (not (wcmatch (strcase (cdr (assoc 8 (entget e)))) "*HATCH*,*ARCERING*")))
      (setq best e)))
  (if best best (car enames)))

(defun cc:ent-bbox (e / d pts)
  (setq d (entget e))
  (if (= (cdr (assoc 0 d)) "CIRCLE")
    (list (- (cadr (assoc 10 d)) (cdr (assoc 40 d))) (- (caddr (assoc 10 d)) (cdr (assoc 40 d)))
          (+ (cadr (assoc 10 d)) (cdr (assoc 40 d))) (+ (caddr (assoc 10 d)) (cdr (assoc 40 d))))
    (progn (foreach g d (if (= (car g) 10) (setq pts (cons (cdr g) pts)))) (cc:bbox pts))))

(defun cc:contained-by (b bbs / hit)
  (foreach o bbs (if (and (not (eq (car o) (car b))) (cc:bb-inside (cdr b) (cdr o))) (setq hit T)))
  hit)

;; re-create hatch E on the boundary groups; returns list of new hatch enames or ERR
(defun cc:rehatch (e groups chg desc / d lay start new made bad pat)
  (setq d (entget e) lay (cdr (assoc 8 d)) pat (cdr (assoc 2 d)) start (entlast))
  (cc:setv "HPNAME" pat)
  (cond
    ((/= (strcase (getvar "HPNAME")) (strcase pat))
     (cc:fail (strcat "pattern " pat " not available")))
    (T
     (if (/= pat "SOLID")
       (progn (cc:setv "HPSCALE" (cdr (assoc 41 d)))
              (cc:setv "HPANG" (cdr (assoc 52 d)))))
     (cc:setv "HPASSOC" 1)
     (cc:setv "HPSEPARATE" 0)
     (foreach g groups
       (if (not bad)
         (progn
           (setq new (entlast))
           ;; hatch boundary detection only works reliably on what is on screen
           (command "_.ZOOM" "_O" (cc:ss-of g) "")
           (command "_.-HATCH" "_S" (cc:ss-of g) "" "")
           (while (> (getvar "CMDACTIVE") 0) (command ""))
           (if (or (equal new (entlast)) (/= (cdr (assoc 0 (entget (entlast)))) "HATCH"))
             (setq bad "AutoCAD could not hatch the contour")
             (progn
               (setq new (entlast))
               ;; keep the old hatch's look
               (foreach code '(62 420 6 370 440)
                 (if (assoc code d) (cc:entset new code (cdr (assoc code d)))))
               (cc:mark-new new chg lay desc)
               (if (cc:has-role new "new")
                 (setq made (cons new made))
                 (setq bad "AutoCAD would not tag the new hatch")))))))
     (if bad
       (progn
         ;; remove everything this attempt created, tagged or not
         (foreach x (cc:ents-after start) (entdel x))
         (cc:fail bad))
       (reverse made)))))

;; Undo a prepare-modify: delete the working copy C, put original E back untagged.
(defun cc:unprepare (e c lay)
  (if (and c (entget c)) (entdel c))
  (cc:set-lock cc:*orig* nil)
  (if (not (cc:entset e 8 lay)) (command "_.CHPROP" e "" "_LA" lay ""))
  (cc:xd-clear e))

;; Re-attach hatch E to its contours without redrawing it: work on a copy, use
;; -HATCHEDIT ASsociate (keeps pattern, origin, scale, draw order), then split a hatch
;; over several separate contours into one hatch per contour. Returns new hatches or ERR.
(defun cc:reassoc (e groups chg desc / lay c all start made sep bad)
  (setq lay (cdr (assoc 8 (entget e))))
  (setq c (cc:prepare-modify e chg desc))
  (cond
    ((cc:failed-p c) c)
    (T
     (setq all (apply 'append groups))
     (command "_.ZOOM" "_O" (cc:ss-of all) "")
     (command "_.-HATCHEDIT" c "_AS" "_S" (cc:ss-of all) "")
     (while (> (getvar "CMDACTIVE") 0) (command ""))
     (cond
       ((/= 1 (cdr (assoc 71 (entget c))))
        (cc:unprepare e c lay)
        (cc:fail "AutoCAD would not associate the hatch with its contour"))
       ((> (length groups) 1)
        (setq start (entlast))
        (command "_.-HATCHEDIT" c "_H")
        (while (> (getvar "CMDACTIVE") 0) (command ""))
        (setq sep (cc:ents-after start))
        (if (entget c) (setq sep (cons c sep)))
        (foreach h sep
          (if (not (cc:has-role h "new")) (cc:mark-new h chg lay desc))
          (if (not (cc:has-role h "new")) (setq bad T)))
        (if (or bad (< (length sep) (length groups)))
          (progn (foreach h sep (if (entget h) (entdel h)))
                 (cc:unprepare e nil lay)
                 (cc:fail "AutoCAD would not split the hatch per contour"))
          sep))
       (T (list c))))))

;; park E as kept original; returns E, or nil (and leaves E untouched) when it cannot be tagged
(defun cc:ghost (e chg desc / lay)
  (setq lay (cdr (assoc 8 (entget e))))
  (cc:set-lock cc:*orig* nil)
  (cc:xd-set e "ghost" chg lay desc)
  (cond
    ((not (cc:has-role e "ghost")) nil)
    ((or (cc:entset e 8 cc:*orig*)
         (progn (command "_.CHPROP" e "" "_LA" cc:*orig* "") (= (cdr (assoc 8 (entget e))) cc:*orig*)))
     e)
    (T (cc:xd-clear e) nil)))

(defun cc:hjson (e / d) (if (and e (setq d (entget e))) (cc:jstr (cdr (assoc 5 d))) (cc:jstr "?")))

;; true if any boundary in GROUPS is already in USED
(defun cc:any-used (groups used / hit)
  (foreach g groups (foreach b g (if (member b used) (setq hit T))))
  hit)

;; true when layer LAY is off or frozen
(defun cc:layer-hidden (lay / d)
  (setq d (tblsearch "LAYER" lay))
  (or (not d) (minusp (cdr (assoc 62 d))) (= 1 (logand 1 (cdr (assoc 70 d))))))

;; GROUP objects that E belongs to (from its persistent reactors)
(defun cc:groups-of (e / d in out o)
  (foreach g (entget e)
    (cond ((and (= (car g) 102) (= (cdr g) "{ACAD_REACTORS")) (setq in T))
          ((= (car g) 102) (setq in nil))
          ((and in (= (car g) 330) (setq o (entget (cdr g))) (= (cdr (assoc 0 o)) "GROUP"))
           (setq out (cons (cdr g) out)))))
  out)

;; params: fix (T = act, nil = report only), color (ACI for uncertain hatches), change_id
(defun cc:op-hatch-audit (p / ss i e plan contours n-ok n-skip n-grp n-hid n-def vc vs fixed unsure r chg c lockd lay used)
  (setq contours (cc:closed-contours)
        ss (ssget "_X" '((0 . "HATCH") (410 . "Model")))
        i 0 n-ok 0 n-skip 0 n-grp 0 n-hid 0 n-def 0 vc (getvar "VIEWCTR") vs (getvar "VIEWSIZE")
        chg (if (cc:p p "change_id") (cc:p p "change_id") "hatch-assoc")
        c (if (cc:p p "color") (fix (cc:p p "color")) 30))
  (if ss
    (while (< i (sslength ss))
      (setq e (ssname ss i) i (1+ i) cc:*cur* e)
      (setq lay (if (entget e) (cdr (assoc 8 (entget e)))))
      (setq lockd (and lay (= 4 (logand 4 (cdr (assoc 70 (tblsearch "LAYER" lay)))))))
      (setq plan (cond ((not lay) (list "gone" nil nil))
                       ((and (cc:p p "limit") (>= (length fixed) (cc:p p "limit")))
                        (list "deferred" nil nil))
                       ((cc:layer-hidden lay) (list "hidden" nil nil))
                       ((and (not (cc:p p "groups")) (cc:groups-of e)) (list "grouped" nil nil))
                       (T (cc:hatch-plan e contours))))
      (cond
        ((= (car plan) "hidden") (setq n-hid (1+ n-hid)))
        ((= (car plan) "deferred") (setq n-def (1+ n-def)))
        ((= (car plan) "gone") nil)
        ((= (car plan) "grouped") (setq n-grp (1+ n-grp)))
        ((= (car plan) "ok") (setq n-ok (1+ n-ok)))
        ((= (car plan) "skip") (setq n-skip (1+ n-skip)))
        ((and lockd (cc:p p "fix"))
         (setq unsure (cons (list e "layer is locked" lay (cdr (assoc 2 (entget e)))) unsure)))
        ((and (= (car plan) "fix") (cc:any-used (caddr plan) used))
         (setq unsure (cons (list e "duplicate: another hatch on the same contour" lay (cdr (assoc 2 (entget e)))) unsure)))
        ((= (car plan) "fix")
         (setq used (append (apply 'append (caddr plan)) used))
         (if (cc:p p "fix")
           (progn
             (setq r (cc:try 'cc:reassoc (list e (caddr plan) chg "Hatch made associative")))
             (setq r (if (car r) (cadr r) (cc:fail (strcat "error: " (cc:str-safe (cadr r))))))
             (cond
               ((cc:failed-p r)
                (setq unsure (cons (list e (cadr r) lay (cdr (assoc 2 (entget e)))) unsure)))
               (T (setq fixed (cons (list e r (caddr plan)) fixed)))))
           (setq fixed (cons (list e nil (caddr plan)) fixed))))
        (T (setq unsure (cons (list e (cadr plan) lay (cdr (assoc 2 (entget e)))) unsure))))))
  ;; colour the uncertain ones (on a copy, so reject restores the original)
  (if (cc:p p "fix")
    (setq unsure
      (mapcar '(lambda (u / r)
                 (if (= (cadr u) "layer is locked")
                   u
                   (progn
                     (setq r (cc:prepare-modify (car u) (strcat chg "-check") (strcat "Hatch to check: " (cadr u))))
                     (if (cc:failed-p r)
                       u
                       (progn (cc:entset r 62 c) (cons r (cdr u)))))))
              unsure)))
  (cc:set-lock cc:*orig* T)
  (if (cc:p p "fix") (command "_.ZOOM" "_C" vc vs))
  (cc:jobj
    (list (cons "fix_applied" (cc:jbool (cc:p p "fix")))
          (cons "associative_ok" (cc:jnum n-ok))
          (cons "skipped_pending" (cc:jnum n-skip))
          (cons "skipped_in_group" (cc:jnum n-grp))
          (cons "skipped_hidden_layer" (cc:jnum n-hid))
          (cons "not_reached_limit" (cc:jnum n-def))
          (cons "remade" (cc:jnum (length fixed)))
          (cons "uncertain" (cc:jnum (length unsure)))
          (cons "remade_list"
                (cc:jarr (mapcar '(lambda (f)
                                    (cc:jobj (list (cons "old" (cc:hjson (car f)))
                                                   (cons "new" (if (cadr f) (cc:jarr (mapcar 'cc:hjson (cadr f)))))
                                                   (cons "contours" (cc:jarr (mapcar '(lambda (g) (cc:jarr (mapcar 'cc:hjson g)))
                                                                                     (caddr f)))))))
                                 (reverse fixed))))
          (cons "uncertain_list"
                (cc:jarr (mapcar '(lambda (u)
                                    (cc:jobj (list (cons "handle" (cc:hjson (car u)))
                                                   (cons "layer" (cc:jstr (caddr u)))
                                                   (cons "pattern" (cc:jstr (cadddr u)))
                                                   (cons "reason" (cc:jstr (cadr u))))))
                                 (reverse unsure)))))))

;;; ------------------------------------------------------------------
;;; Review: list / accept / reject
;;; ------------------------------------------------------------------

;; list of (ename role chg target desc); chg nil = all
(defun cc:change-ents (chg / ss i e xd out)
  (setq ss (ssget "_X" (list (list -3 (list cc:*app*)))) i 0)
  (if ss
    (while (< i (sslength ss))
      (setq e (ssname ss i) xd (cc:xd-get e))
      (if (and xd (or (not chg) (= chg (cadr xd))))
        (setq out (cons (cons e xd) out)))
      (setq i (1+ i))))
  out)

(defun cc:decide (chg accept / n role target missing)
  (setq n 0)
  (cc:set-lock cc:*orig* nil)
  (foreach it (cc:change-ents chg)
    (setq role (cadr it) target (cadddr it))
    (cond
      ((and accept (= role "new"))
       ;; only forget the review tag once the layer change really happened
       (if (and (tblsearch "LAYER" target) (cc:entset (car it) 8 target))
         (cc:xd-clear (car it))
         (setq missing T)))
      ((and accept (= role "ghost")) (entdel (car it)))
      ((= role "new") (entdel (car it)))
      ((= role "ghost")
       (cc:entset (car it) 8 (if (tblsearch "LAYER" target) target "0"))
       (cc:xd-clear (car it))))
    (setq n (1+ n)))
  (cc:set-lock cc:*orig* T)
  (if missing (princ "\nClaudeCAD: some objects could not be moved to their layer and stay on _CLAUDE_REVIEW (still tagged; run CCACCEPT again or check the layer)."))
  n)

(defun cc:changes-summary (/ items pr out)
  ;; items: (chg desc new ghost)
  (foreach it (cc:change-ents nil)
    (setq pr (assoc (caddr it) items))
    (if (not pr) (setq pr (list (caddr it) (nth 4 it) 0 0) items (cons pr items)))
    (setq items (subst (list (car pr) (cadr pr)
                             (+ (caddr pr) (if (= (cadr it) "new") 1 0))
                             (+ (cadddr pr) (if (= (cadr it) "ghost") 1 0)))
                       pr items)))
  (reverse items))

(defun cc:untracked (/ ss i n)
  ;; objects on the review layers that lost their Claude tag
  (setq ss (ssget "_X" (list (cons 8 (strcat cc:*review* "," cc:*orig*)))) i 0 n 0)
  (if ss
    (while (< i (sslength ss))
      (if (not (cc:xd-get (ssname ss i))) (setq n (1+ n)))
      (setq i (1+ i))))
  n)

(defun cc:op-list-changes (p)
  (cc:jobj (list (cons "untracked_on_review_layers" (itoa (cc:untracked)))
                 (cons "changes"
    (cc:jarr (mapcar '(lambda (x)
                        (cc:jobj (list (cons "change_id" (cc:jstr (car x)))
                                       (cons "description" (cc:jstr (cadr x)))
                                       (cons "new_objects" (itoa (caddr x)))
                                       (cons "kept_originals" (itoa (cadddr x))))))
                     (cc:changes-summary)))))))

;; params: change_id (or "all"), accept (bool)
(defun cc:op-decide (p / chg n)
  (setq chg (cc:p p "change_id"))
  (if (= chg "all") (setq chg nil))
  (setq n (cc:decide chg (cc:p p "accept")))
  (cc:jobj (list (cons "objects_processed" (itoa n))
                 (cons "action" (cc:jstr (if (cc:p p "accept") "accepted" "rejected"))))))

(defun cc:pick-change (msg / s xd)
  (setq s (entsel msg))
  (cond
    ((not s) nil)
    ((setq xd (cc:xd-get (car s))) (cadr xd))
    (T (princ "\nThat object is not part of a Claude change.") nil)))

(defun cc:cmd-wrap (fn / old *error*)
  (defun *error* (m) (command "_.UNDO" "_End") (cc:setv "CMDECHO" old) (princ (strcat "\nClaudeCAD error: " m)) (princ))
  (setq old (getvar "CMDECHO"))
  (cc:setv "CMDECHO" 0)
  (command "_.UNDO" "_Begin")
  (cc:setup)
  (apply fn nil)
  (command "_.UNDO" "_End")
  (cc:setv "CMDECHO" old)
  (princ))

(defun c:CCLIST ()
  (foreach x (cc:changes-summary)
    (princ (strcat "\n" (car x) "  " (cadr x) "  (" (itoa (caddr x)) " new, "
                   (itoa (cadddr x)) " originals kept)")))
  (if (not (cc:changes-summary)) (princ "\nNo pending Claude changes."))
  (if (> (cc:untracked) 0)
    (princ (strcat "\nWarning: " (itoa (cc:untracked)) " object(s) on the Claude review layers are not part of any change; move them to their layer by hand.")))
  (princ))

(defun c:CCACCEPT ()
  (cc:cmd-wrap '(lambda (/ chg)
    (while (setq chg (cc:pick-change "\nPick a Claude change to ACCEPT (Enter to finish): "))
      (cc:decide chg T)
      (princ (strcat "\nAccepted " chg))))))

(defun c:CCREJECT ()
  (cc:cmd-wrap '(lambda (/ chg)
    (while (setq chg (cc:pick-change "\nPick a Claude change to REJECT (Enter to finish): "))
      (cc:decide chg nil)
      (princ (strcat "\nRejected " chg))))))

(defun c:CCACCEPTALL ()
  (cc:cmd-wrap '(lambda () (princ (strcat "\nAccepted " (itoa (cc:decide nil T)) " objects.")))))

(defun c:CCREJECTALL ()
  (cc:cmd-wrap '(lambda () (princ (strcat "\nRejected " (itoa (cc:decide nil nil)) " objects.")))))

;;; ------------------------------------------------------------------
;;; Dispatcher
;;; ------------------------------------------------------------------

;; reload this file from ~/ClaudeCAD/lisp (so updates need no APPLOAD)
(defun cc:op-reload (p / f)
  (setq f (strcat (cc:home) "/ClaudeCAD/lisp/claudecad.lsp"))
  (if (findfile f)
    (progn (load f) (cc:jobj (list (cons "version" (cc:jstr cc:*version*)))))
    (cc:fail (strcat "not found: " f))))

(setq cc:*ops*
  (list (list "ping" 'cc:op-ping nil)
        (list "reload" 'cc:op-reload nil)
        (list "drawing_info" 'cc:op-drawing-info nil)
        (list "query" 'cc:op-query nil)
        (list "selection" 'cc:op-selection nil)
        (list "list_changes" 'cc:op-list-changes nil)
        (list "decide" 'cc:op-decide T)
        (list "line" 'cc:op-line T)
        (list "polyline" 'cc:op-polyline T)
        (list "circle" 'cc:op-circle T)
        (list "arc" 'cc:op-arc T)
        (list "text" 'cc:op-text T)
        (list "insert" 'cc:op-insert T)
        (list "dimension" 'cc:op-dim T)
        (list "move" 'cc:op-move T)
        (list "rotate" 'cc:op-rotate T)
        (list "copy" 'cc:op-copy T)
        (list "erase" 'cc:op-erase T)
        (list "set_layer" 'cc:op-set-layer T)
        (list "offset" 'cc:op-offset T)
        (list "stretch" 'cc:op-stretch T)
        (list "set_vertices" 'cc:op-set-vertices T)
        (list "hatch" 'cc:op-hatch T)
        (list "hatch_audit" 'cc:op-hatch-audit T)))

(defun cc:read-request (path / f line txt)
  (setq f (cc:open path "r") txt "")
  (while (setq line (read-line f)) (setq txt (strcat txt line " ")))
  (close f)
  (read txt))

(defun cc:write-file (path s / f)
  (setq f (cc:open path "w"))
  (princ s f)
  (close f))

(defun c:CCRUN (/ path req id op entry r json saved edit *error* clayer)
  (setq path (strcat (cc:dir) "request.lsp"))
  (cond
    ((not (findfile path)) (princ "\nClaudeCAD: nothing queued."))
    (T
     (setq req (cc:read-request path)
           id (car req) op (cadr req) entry (assoc op cc:*ops*))
     (cond
       ((= id cc:*last-id*) (princ "\nClaudeCAD: request already processed."))
       (T
        (setq cc:*last-id* id cc:*cur* nil)
        (setq saved (mapcar '(lambda (v) (cons v (getvar v)))
                            '("OSMODE" "CMDECHO" "COPYMODE" "ATTREQ" "OFFSETERASE" "HPNAME" "HPSCALE" "HPANG" "HPASSOC" "HPSEPARATE" "PICKSTYLE")))
        (setq clayer (getvar "CLAYER") edit (caddr entry))
        (defun *error* (m)
          ;; answer Claude FIRST, so it sees the error instead of a timeout
          (cc:write-file (strcat (cc:dir) "result-" id ".json")
                         (strcat "{\"ok\":false,\"id\":" (cc:jstr id) ",\"error\":" (cc:jstr (strcat "AutoCAD error: " m (if (and cc:*cur* (entget cc:*cur*)) (strcat " (while on object " (cdr (assoc 5 (entget cc:*cur*))) ")") ""))) "}"))
          (cc:write-file (strcat (cc:dir) "done-" id) "done")
          (foreach s saved (cc:setv (car s) (cdr s)))
          ;; (command) is not allowed inside *error*; command-s is
          (if command-s
            (progn
              (while (> (getvar "CMDACTIVE") 0) (command-s))
              (if edit (command-s "_.UNDO" "_End"))))
          (princ (strcat "\nClaudeCAD error: " m))
          (princ))
        (cc:setv "OSMODE" 0)
        (cc:setv "CMDECHO" 0)
        (cc:setv "COPYMODE" 1)
        ;; never let a pick select a whole GROUP (copies and hatches would pull in the group)
        (cc:setv "PICKSTYLE" 0)
        (setq edit (caddr entry))
        (if edit (progn (command "_.UNDO" "_Begin") (cc:setup)))
        (setq r (if entry
                  (cc:try (cadr entry) (list (caddr req)))
                  (list T (cc:fail (strcat "Unknown operation: " (cc:str-safe op))))))
        (if edit
          (progn
            (if (tblsearch "LAYER" cc:*orig*) (cc:set-lock cc:*orig* T))
            (command "_.UNDO" "_End")))
        (foreach s saved (cc:setv (car s) (cdr s)))
        (setq json
          (cond
            ((not (car r))
             (strcat "{\"ok\":false,\"id\":" (cc:jstr id) ",\"error\":" (cc:jstr (cadr r)) "}"))
            ((cc:failed-p (cadr r))
             (strcat "{\"ok\":false,\"id\":" (cc:jstr id) ",\"error\":" (cc:jstr (cadr (cadr r))) "}"))
            (T
             (strcat "{\"ok\":true,\"id\":" (cc:jstr id) ",\"result\":" (cadr r) "}"))))
        (cc:write-file (strcat (cc:dir) "result-" id ".json") json)
        (cc:write-file (strcat (cc:dir) "done-" id) "done")
        (princ (strcat "\nClaudeCAD: " op (if (car r) " done." " failed.")))))))
  (princ))

(defun cc:str-safe (x) (if (= (type x) 'STR) x "?"))

(defun c:CC () (c:CCRUN))
(defun c:CLAUDERUN () (c:CCRUN))  ; typed by the helper (no doubled letters)

(princ (strcat "\nClaudeCAD " cc:*version* " loaded. Commands: CC, CCLIST, CCACCEPT, CCACCEPTALL, CCREJECT, CCREJECTALL"))
(princ)
