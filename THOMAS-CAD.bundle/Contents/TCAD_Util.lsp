;;; ---------------------------------------------------------------
;;; TCAD_Util.lsp - Shared Utilities untuk THOMAS-CAD v2.0
;;; Namespace : tc:*
;;; Compatible: AutoCAD 2018-2026 (Windows)
;;; ---------------------------------------------------------------
(vl-load-com)

;;; ---------- matematika & formatting ----------------------------
(defun tc:pi () 3.141592653589793)

(defun tc:pow (b e)
  (if (<= b 0.0) 0.0 (expt b e)))

(defun tc:tan (a)
  (if (equal (cos a) 0.0 1e-12) 0.0 (/ (sin a) (cos a))))

(defun tc:log10 (x)
  (if (<= x 0.0) 0.0 (/ (log x) (log 10.0))))

(defun tc:div (a b def)
  (if (or (not b) (equal (float b) 0.0 1e-12))
    (if def def 0.0)
    (/ (float a) (float b))))

(defun tc:ceil (x / i)
  (setq i (fix x))
  (if (> x i) (1+ i) i))

(defun tc:round (x / s)
  (setq s (if (< x 0.0) -0.5 0.5))
  (fix (+ x s)))

(defun tc:fmt (val prec)
  (if (numberp val)
    (rtos (float val) 2 prec)
    "0"))

(defun tc:num (s def / v)
  (if (and s (/= (vl-string-trim " " s) ""))
    (progn (setq v (distof (vl-string-translate "," "." (vl-string-trim " " s)) 2))
           (if v v def))
    def))

(defun tc:int (s def / v)
  (setq v (tc:num s nil))
  (if v (fix (+ v 0.5)) def))

(defun tc:clamp (x lo hi)
  (cond ((< x lo) lo) ((> x hi) hi) (t x)))

(defun tc:unit-factor (idx)
  ;; Konversi unit gambar ke meter: 0=mm, 1=cm, 2=m
  (cond ((= idx 0) 0.001)
        ((= idx 1) 0.01)
        (t 1.0)))

(defun tc:unit-guess ()
  (cond ((= (getvar "INSUNITS") 4) 0) ; mm
        ((= (getvar "INSUNITS") 5) 1) ; cm
        ((= (getvar "INSUNITS") 6) 2) ; m
        (t 0)))

(defun tc:unit-name (idx)
  (cond ((= idx 0) "mm") ((= idx 1) "cm") (t "m")))

(defun tc:ceil-list (x lst / out)
  (foreach v lst
    (if (and (not out) (>= v (- x 1e-9)))
      (setq out v)))
  (if out out (last lst)))

;;; ---------- list & string helpers ------------------------------
(defun tc:assoc-add (key val alist / hit)
  (if (setq hit (assoc key alist))
    (subst (cons key (+ val (cdr hit))) hit alist)
    (cons (cons key val) alist)))

(defun tc:assoc-inc (key alist)
  (tc:assoc-add key 1 alist))

(defun tc:str-join (lst sep / out)
  (if (not lst) ""
    (progn
      (setq out (car lst))
      (foreach s (cdr lst)
        (setq out (strcat out sep s)))
      out)))

(defun tc:csv-esc (s / str)
  (setq str (if (tc:stringp s) s (vl-princ-to-string s)))
  (if (or (vl-string-search "," str) (vl-string-search "\"" str))
    (strcat "\"" (vl-string-subst "\"\"" "\"" str) "\"")
    str))

(defun tc:stringp (x) (= (type x) 'STR))

;;; ---------- layer & entity helpers -----------------------------
(defun tc:ensure-layer (name color / doc lays lay)
  (setq doc (vla-get-activedocument (vlax-get-acad-object))
        lays (vla-get-layers doc))
  (if (vl-catch-all-error-p (setq lay (vl-catch-all-apply 'vla-item (list lays name))))
    (progn
      (setq lay (vla-add lays name))
      (if color (vl-catch-all-apply 'vla-put-color (list lay color)))))
  name)

(defun tc:space ()
  (if (= 1 (getvar "TILEMODE"))
    (vla-get-modelspace (vla-get-activedocument (vlax-get-acad-object)))
    (vla-get-paperspace (vla-get-activedocument (vlax-get-acad-object)))))

(defun tc:add-line (p1 p2 lay)
  (entmakex
    (list (cons 0 "LINE")
          (cons 8 lay)
          (cons 10 (list (car p1) (cadr p1) 0.0))
          (cons 11 (list (car p2) (cadr p2) 0.0)))))

(defun tc:add-lwpoly (pts closed lay / d)
  (setq d (list (cons 0 "LWPOLYLINE")
                (cons 100 "AcDbEntity")
                (cons 8 lay)
                (cons 100 "AcDbPolyline")
                (cons 90 (length pts))
                (cons 70 (if closed 1 0))))
  (foreach p pts
    (setq d (append d (list (cons 10 (list (car p) (cadr p)))))))
  (entmakex d))

(defun tc:add-circle (pt rad lay)
  (entmakex
    (list (cons 0 "CIRCLE")
          (cons 8 lay)
          (cons 10 (list (car pt) (cadr pt) 0.0))
          (cons 40 (float rad)))))

(defun tc:add-arc (cen rad aStart aEnd lay)
  (if (> rad 1e-6)
    (entmakex
      (list (cons 0 "ARC")
            (cons 8 lay)
            (cons 10 (list (car cen) (cadr cen) 0.0))
            (cons 40 (float rad))
            (cons 50 (float aStart))
            (cons 51 (float aEnd))))))

(defun tc:add-text-rot (pt str ht ang lay / a)
  ;; Teks center-middle yang selalu terbaca dari kiri ke kanan
  (setq a (rem ang (* 2.0 (tc:pi))))
  (if (< a 0.0) (setq a (+ a (* 2.0 (tc:pi)))))
  (if (and (> a (* 0.5 (tc:pi))) (<= a (* 1.5 (tc:pi))))
    (setq a (+ a (tc:pi))))
  (entmakex
    (list (cons 0 "TEXT")
          (cons 8 lay)
          (cons 10 (list (car pt) (cadr pt) 0.0))
          (cons 11 (list (car pt) (cadr pt) 0.0))
          (cons 40 (float ht))
          (cons 1 str)
          (cons 50 (float a))
          (cons 72 1)
          (cons 73 2))))

(defun tc:bend-arc-data (p1 V p2 Rc / a1 a2 u1x u1y u2x u2y cross dot theta tanHalf tSet maxT T1 T2 C aS aE)
  ;; Hitung geometri elbow melengkung (radius Rc) pada belokan p1 -> V -> p2
  (setq a1 (angle p1 V)
        a2 (angle V p2)
        u1x (cos a1) u1y (sin a1)
        u2x (cos a2) u2y (sin a2)
        cross (- (* u1x u2y) (* u1y u2x))
        dot (tc:clamp (+ (* u1x u2x) (* u1y u2y)) -0.999999 0.999999))
  (if (< (abs cross) 1e-3)
    nil
    (progn
      (setq theta (atan (sqrt (max 0.0 (- 1.0 (* dot dot)))) dot)
            tanHalf (tc:tan (* 0.5 theta)))
      (if (< (abs tanHalf) 1e-5)
        nil
        (progn
          (setq tSet (* Rc tanHalf)
                maxT (* 0.42 (min (distance p1 V) (distance V p2))))
          (if (> tSet maxT)
            (setq tSet maxT
                  Rc (/ tSet tanHalf)))
          (if (< Rc 1e-4)
            nil
            (progn
              (setq T1 (polar V (+ a1 (tc:pi)) tSet)
                    T2 (polar V a2 tSet))
              (if (> cross 0.0)
                (setq C  (polar T1 (+ a1 (* 0.5 (tc:pi))) Rc)
                      aS (angle C T1)
                      aE (angle C T2))
                (setq C  (polar T1 (- a1 (* 0.5 (tc:pi))) Rc)
                      aS (angle C T2)
                      aE (angle C T1)))
              (list T1 T2 C Rc aS aE (* (/ theta (tc:pi)) 180.0)))))))))

(defun tc:add-text (pt str ht just lay / h v aln)
  ;; just: "L", "C", "M", "MC"
  (cond
    ((= just "C")  (setq h 1 v 0))
    ((= just "M")  (setq h 4 v 0))
    ((= just "MC") (setq h 1 v 2))
    (t             (setq h 0 v 0)))
  (entmakex
    (append
      (list (cons 0 "TEXT")
            (cons 8 lay)
            (cons 10 (list (car pt) (cadr pt) 0.0))
            (cons 40 (float ht))
            (cons 1 str)
            (cons 72 h)
            (cons 73 v))
      (if (or (/= h 0) (/= v 0))
        (list (cons 11 (list (car pt) (cadr pt) 0.0)))
        nil))))

(defun tc:add-mtext (pt str ht width lay / obj)
  (setq obj (vla-addmtext (tc:space)
              (vlax-3d-point (list (car pt) (cadr pt) 0.0))
              (float width) str))
  (vla-put-height obj (float ht))
  (vla-put-layer obj lay)
  obj)

;;; ---------- panjang & luas objek -------------------------------
(defun tc:ent-length (e / obj len res)
  (setq obj (vlax-ename->vla-object e))
  (setq res (vl-catch-all-apply
              '(lambda ()
                 (vlax-curve-getdistatparam obj (vlax-curve-getendparam obj)))))
  (if (and (not (vl-catch-all-error-p res)) (numberp res))
    (float res)
    nil))

(defun tc:ent-area (e / obj res)
  (setq obj (vlax-ename->vla-object e))
  (setq res (vl-catch-all-apply 'vla-get-area (list obj)))
  (if (and (not (vl-catch-all-error-p res)) (numberp res))
    (float res)
    nil))

(defun tc:ent-center (e / mn mx)
  (if (not (vl-catch-all-error-p
             (vl-catch-all-apply 'vla-getboundingbox
               (list (vlax-ename->vla-object e) 'mn 'mx))))
    (progn
      (setq mn (vlax-safearray->list mn)
            mx (vlax-safearray->list mx))
      (list (/ (+ (car mn) (car mx)) 2.0)
            (/ (+ (cadr mn) (cadr mx)) 2.0)
            0.0))
    nil))

(defun tc:effname (e / obj res)
  (setq obj (vlax-ename->vla-object e))
  (setq res (vl-catch-all-apply 'vla-get-effectivename (list obj)))
  (if (vl-catch-all-error-p res)
    (cdr (assoc 2 (entget e)))
    res))

;;; ---------- export AutoCAD native table & CSV ------------------
(defun tc:make-table (pt title headers rows txtH / sp nrows ncols tbl r c colW totalW)
  ;; Buat tabel native AutoCAD (vla-addtable). Aman lintas AutoCAD 2018-2026.
  (setq sp (tc:space)
        nrows (+ 2 (length rows))
        ncols (length headers)
        colW (* txtH 14.0))
  (setq tbl (vl-catch-all-apply 'vla-addtable
              (list sp (vlax-3d-point (list (car pt) (cadr pt) 0.0))
                    nrows ncols (* txtH 2.2) colW)))
  (if (vl-catch-all-error-p tbl)
    (alert (strcat "Gagal membuat tabel: " (vl-catch-all-error-message tbl)))
    (progn
      (vl-catch-all-apply 'vla-put-regeneratetablesuppressed (list tbl :vlax-true))
      (vl-catch-all-apply 'vla-settext (list tbl 0 0 title))
      (vl-catch-all-apply 'vla-setcelltextheight (list tbl 0 0 (* txtH 1.35)))
      ;; headers
      (setq c 0)
      (foreach h headers
        (vl-catch-all-apply 'vla-settext (list tbl 1 c h))
        (vl-catch-all-apply 'vla-setcelltextheight (list tbl 1 c (* txtH 1.05)))
        (vl-catch-all-apply 'vla-setcellalignment (list tbl 1 c 5))
        (setq c (1+ c)))
      ;; data rows
      (setq r 2)
      (foreach row rows
        (setq c 0)
        (foreach cell row
          (vl-catch-all-apply 'vla-settext (list tbl r c (if (tc:stringp cell) cell (vl-princ-to-string cell))))
          (vl-catch-all-apply 'vla-setcelltextheight (list tbl r c txtH))
          (vl-catch-all-apply 'vla-setcellalignment (list tbl r c (if (= c 0) 4 6)))
          (setq c (1+ c)))
        (setq r (1+ r)))
      ;; atur lebar kolom pertama lebih lebar untuk deskripsi
      (if (> ncols 1)
        (vl-catch-all-apply 'vla-setcolumnwidth (list tbl 0 (* txtH 24.0))))
      (vl-catch-all-apply 'vla-put-regeneratetablesuppressed (list tbl :vlax-false))
      (princ (strcat "\n[THOMAS-CAD] Tabel '" title "' dibuat (" (itoa (length rows)) " baris)."))))
  tbl)

(defun tc:export-csv (defName headers rows / fn fh)
  (setq fn (getfiled "Simpan Rekap CSV (Excel)" defName "csv" 1))
  (if fn
    (if (setq fh (open fn "w"))
      (progn
        (write-line (tc:str-join (mapcar 'tc:csv-esc headers) ",") fh)
        (foreach row rows
          (write-line (tc:str-join (mapcar 'tc:csv-esc row) ",") fh))
        (close fh)
        (princ (strcat "\n[THOMAS-CAD] CSV tersimpan: " fn))
        (alert (strcat "CSV berhasil disimpan!\n\n" fn)))
      (alert "Gagal membuka file CSV untuk ditulis.")))
  fn)

;;; ---------- DCL helpers ----------------------------------------
(defun tc:dcl-write (lines / fn fh)
  (setq fn (vl-filename-mktemp "tcad.dcl")
        fh (open fn "w"))
  (foreach l lines (write-line l fh))
  (close fh)
  fn)

(defun tc:dcl-fill (key lst)
  (start_list key)
  (mapcar 'add_list lst)
  (end_list))

(defun tc:dcl-cleanup (id fn)
  (if (and id (> id 0)) (vl-catch-all-apply 'unload_dialog (list id)))
  (if (and fn (findfile fn)) (vl-catch-all-apply 'vl-file-delete (list fn))))

(defun tc:text-height-default ( / th)
  (setq th (getvar "TEXTSIZE"))
  (if (or (not th) (<= th 0.0)) 250.0 th))

(defun tc:show-report (title lines headers rows defCsv / fn id act pt th)
  ;; Dialog hasil perhitungan generik: bisa langsung Insert Tabel atau Export CSV!
  (setq fn
    (tc:dcl-write
      (list
        (strcat "tc_rep : dialog { label = \"[THOMAS-CAD] " title "\";")
        " : list_box { key = \"out\"; width = 76; height = 18; }"
        " : row {"
        (if (and headers rows)
          "  : button { key = \"tbl\"; label = \"Sisipkan Tabel ke CAD\"; }"
          "")
        (if (and headers rows)
          "  : button { key = \"csv\"; label = \"Export CSV (Excel)\"; }"
          "")
        "  : button { key = \"ok\"; label = \"Tutup\"; is_default = true; is_cancel = true; } } }")))
  (setq id (load_dialog fn))
  (if (and (> id 0) (new_dialog "tc_rep" id))
    (progn
      (tc:dcl-fill "out" lines)
      (action_tile "tbl" "(done_dialog 2)")
      (action_tile "csv" "(done_dialog 3)")
      (action_tile "ok"  "(done_dialog 1)")
      (setq act (start_dialog))))
  (tc:dcl-cleanup id fn)
  (cond
    ((= act 2)
     (if (setq pt (getpoint "\nKlik titik penempatan tabel: "))
       (progn
         (setq th (getreal (strcat "\nTinggi teks tabel <" (tc:fmt (tc:text-height-default) 2) ">: ")))
         (if (or (not th) (<= th 0.0)) (setq th (tc:text-height-default)))
         (tc:make-table pt title headers rows th))))
    ((= act 3)
     (tc:export-csv (if defCsv defCsv "THOMAS-CAD_Rekap") headers rows))))

(princ)
