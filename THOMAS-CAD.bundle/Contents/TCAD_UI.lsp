;;; ---------------------------------------------------------------
;;; TCAD_UI.lsp - Visual Schematic Preview, Icon Hub & Pipe Fittings
;;; Style     : Mech-Q dark CAD vector tiles (pure DCL + vector_image)
;;; Commands  : TC_HUB, TC_PIPEFIT, TC_BAR
;;; Compatible: AutoCAD 2018-2026 (Windows)
;;; ---------------------------------------------------------------
(vl-load-com)

;;; ---------- Vector drawing helpers untuk DCL image tiles -------
;; Warna AutoCAD ACI untuk preview di atas background gelap (250)
;; 7 = putih, 4 = cyan, 1 = merah (centerline), 5 = biru (socket/aksen),
;; 30 = oranye, 2 = kuning, 8/252 = abu-abu

(defun tc:img-clear (key bg / w h)
  (setq w (dimx_tile key) h (dimy_tile key))
  (start_image key)
  (fill_image 0 0 w h (if bg bg 250))
  ;; border tipis
  (vector_image 0 0 (1- w) 0 8)
  (vector_image (1- w) 0 (1- w) (1- h) 8)
  (vector_image (1- w) (1- h) 0 (1- h) 8)
  (vector_image 0 (1- h) 0 0 8)
  (list w h))

(defun tc:img-sel (w h on)
  ;; highlight cyan bila tile aktif dipilih
  (if on
    (progn
      (vector_image 0 0 (1- w) 0 4)
      (vector_image (1- w) 0 (1- w) (1- h) 4)
      (vector_image (1- w) (1- h) 0 (1- h) 4)
      (vector_image 0 (1- h) 0 0 4)
      (vector_image 1 1 (- w 2) 1 4)
      (vector_image (- w 2) 1 (- w 2) (- h 2) 4)
      (vector_image (- w 2) (- h 2) 1 (- h 2) 4)
      (vector_image 1 (- h 2) 1 1 4))))

(defun tc:vi-rect (x1 y1 x2 y2 col)
  (vector_image x1 y1 x2 y1 col)
  (vector_image x2 y1 x2 y2 col)
  (vector_image x2 y2 x1 y2 col)
  (vector_image x1 y2 x1 y1 col))

;;; ---------- Gambar 10 Fitting Pipa (ala Mech-Q) ----------------
;; idx: 0 Pipe, 1 Elbow90, 2 Tee, 3 TeeRed, 4 Cap,
;;      5 Coupling, 6 Elbow45, 7 Reducer, 8 U-Bend, 9 Wye45
(defun tc:draw-fit-icon (key idx sel / sz w h cx cy)
  (setq sz (tc:img-clear key 250) w (car sz) h (cadr sz)
        cx (/ w 2) cy (/ h 2))
  (cond
    ;; 0: Pipe lurus
    ((= idx 0)
     (tc:vi-rect 8 (- cy 12) (- w 8) (+ cy 12) 7)
     (vector_image 8 cy (- w 8) cy 1))
    ;; 1: Elbow 90
    ((= idx 1)
     (vector_image 14 (- h 6) 14 (- cy 8) 7)
     (vector_image 14 (- cy 8) (- cx 8) (- cy 14) 7)
     (vector_image (- cx 8) (- cy 14) (- w 10) (- cy 14) 7)
     (vector_image (- w 10) (- cy 14) (- w 10) (+ cy 8) 7)
     (vector_image (- w 10) (+ cy 8) (+ cx 4) (+ cy 8) 7)
     (vector_image (+ cx 4) (+ cy 8) 38 (- h 6) 7)
     (vector_image 14 (- h 6) 38 (- h 6) 7)
     ;; socket biru
     (tc:vi-rect (- w 16) (- cy 14) (- w 10) (+ cy 8) 5)
     (tc:vi-rect 14 (- h 12) 38 (- h 6) 5)
     ;; centerline merah
     (vector_image 26 (- h 6) 26 (- cy 3) 1)
     (vector_image 26 (- cy 3) (- w 10) (- cy 3) 1))
    ;; 2: Tee
    ((= idx 2)
     (tc:vi-rect 10 (- cy 10) (- w 10) (+ cy 10) 7)
     (tc:vi-rect (- cx 10) (- h 24) (+ cx 10) (- cy 10) 7)
     (tc:vi-rect 10 (- cy 10) 17 (+ cy 10) 5)
     (tc:vi-rect (- w 17) (- cy 10) (- w 10) (+ cy 10) 5)
     (tc:vi-rect (- cx 10) 6 (+ cx 10) 13 5)
     (vector_image 10 cy (- w 10) cy 1)
     (vector_image cx cy cx 6 1))
    ;; 3: Cross / Tee Vertikal
    ((= idx 3)
     (tc:vi-rect (- cx 10) 6 (+ cx 10) (- h 6) 7)
     (tc:vi-rect (+ cx 10) (- cy 9) (- w 12) (+ cy 9) 7)
     (tc:vi-rect (- cx 10) 6 (+ cx 10) 12 5)
     (tc:vi-rect (- cx 10) (- h 12) (+ cx 10) (- h 6) 5)
     (tc:vi-rect (- w 18) (- cy 9) (- w 12) (+ cy 9) 5)
     (vector_image cx 6 cx (- h 6) 1)
     (vector_image cx cy (- w 12) cy 1))
    ;; 4: End Cap
    ((= idx 4)
     (tc:vi-rect (- cx 16) (- cy 13) (+ cx 10) (+ cy 13) 7)
     (vector_image (+ cx 10) (- cy 13) (+ cx 16) (- cy 8) 7)
     (vector_image (+ cx 16) (- cy 8) (+ cx 16) (+ cy 8) 7)
     (vector_image (+ cx 16) (+ cy 8) (+ cx 10) (+ cy 13) 7)
     (tc:vi-rect (- cx 16) (- cy 13) (- cx 8) (+ cy 13) 5)
     (vector_image (- cx 16) cy (+ cx 14) cy 1))
    ;; 5: Coupling / Socket
    ((= idx 5)
     (tc:vi-rect 16 (- cy 13) (- w 16) (+ cy 13) 7)
     (vector_image cx (- cy 13) cx (+ cy 13) 5)
     (tc:vi-rect 16 (- cy 13) 24 (+ cy 13) 5)
     (tc:vi-rect (- w 24) (- cy 13) (- w 16) (+ cy 13) 5)
     (vector_image 16 cy (- w 16) cy 1))
    ;; 6: Elbow 45
    ((= idx 6)
     (vector_image 14 (- h 8) 14 (- cy 2) 7)
     (vector_image 14 (- cy 2) (- cx 2) 8 7)
     (vector_image (- cx 2) 8 (+ cx 16) 16 7)
     (vector_image (+ cx 16) 16 (- cx 14) (- h 14) 7)
     (vector_image (- cx 14) (- h 14) 36 (- h 8) 7)
     (vector_image 14 (- h 8) 36 (- h 8) 7)
     (vector_image 25 (- h 8) 25 cy 1)
     (vector_image 25 cy (+ cx 7) 12 1))
    ;; 7: Reducer
    ((= idx 7)
     (vector_image 12 (- cy 15) cx (- cy 15) 7)
     (vector_image cx (- cy 15) (+ cx 10) (- cy 9) 7)
     (vector_image (+ cx 10) (- cy 9) (- w 12) (- cy 9) 7)
     (vector_image 12 (+ cy 15) cx (+ cy 15) 7)
     (vector_image cx (+ cy 15) (+ cx 10) (+ cy 9) 7)
     (vector_image (+ cx 10) (+ cy 9) (- w 12) (+ cy 9) 7)
     (tc:vi-rect 12 (- cy 15) 20 (+ cy 15) 5)
     (tc:vi-rect (- w 20) (- cy 9) (- w 12) (+ cy 9) 5)
     (vector_image 12 cy (- w 12) cy 1))
    ;; 8: U-Bend / Return 180
    ((= idx 8)
     (tc:vi-rect 16 10 34 26 5)
     (tc:vi-rect (- w 34) 10 (- w 16) 26 5)
     (vector_image 16 26 16 (- h 12) 7)
     (vector_image (- w 16) 26 (- w 16) (- h 12) 7)
     (vector_image 16 (- h 12) 28 (- h 5) 7)
     (vector_image 28 (- h 5) (- w 28) (- h 5) 7)
     (vector_image (- w 28) (- h 5) (- w 16) (- h 12) 7)
     (vector_image 34 26 34 (- h 20) 7)
     (vector_image 34 (- h 20) (- w 34) (- h 20) 7)
     (vector_image (- w 34) (- h 20) (- w 34) 26 7)
     (vector_image 25 10 25 (- h 13) 1)
     (vector_image 25 (- h 13) (- w 25) (- h 13) 1)
     (vector_image (- w 25) (- h 13) (- w 25) 10 1))
    ;; 9: Wye 45
    ((= idx 9)
     (tc:vi-rect 10 (- cy 10) (- w 10) (+ cy 10) 7)
     (vector_image (- cx 6) (- cy 10) (+ cx 12) 8 7)
     (vector_image (+ cx 12) 8 (+ cx 24) 16 7)
     (vector_image (+ cx 24) 16 (+ cx 10) (- cy 10) 7)
     (vector_image 10 cy (- w 10) cy 1)
     (vector_image (- cx 2) cy (+ cx 18) 12 1)))
  (tc:img-sel w h sel)
  (end_image))

;;; ---------- Preview skematik untuk Duct, Balok, Kolom, Tangga --
(defun tc:preview-duct (key / sz w h cx cy)
  (setq sz (tc:img-clear key 250) w (car sz) h (cadr sz) cx (/ w 2) cy (/ h 2))
  ;; Duct isometric-ish box
  (tc:vi-rect 16 14 (- w 32) (- h 14) 4)
  (vector_image (- w 32) 14 (- w 14) 8 4)
  (vector_image (- w 32) (- h 14) (- w 14) (- h 20) 4)
  (vector_image (- w 14) 8 (- w 14) (- h 20) 4)
  (vector_image 16 14 34 8 4)
  (vector_image 34 8 (- w 14) 8 4)
  ;; Airflow arrows
  (vector_image 26 cy (- w 44) cy 1)
  (vector_image (- w 52) (- cy 5) (- w 44) cy 1)
  (vector_image (- w 52) (+ cy 5) (- w 44) cy 1)
  (vector_image 26 (- cy 12) (- w 54) (- cy 12) 7)
  (vector_image 26 (+ cy 12) (- w 54) (+ cy 12) 7)
  (end_image))

(defun tc:preview-beam (key / sz w h x1 y1 x2 y2 i sx)
  (setq sz (tc:img-clear key 250) w (car sz) h (cadr sz)
        x1 (/ w 3) x2 (* 2 (/ w 3)) y1 10 y2 (- h 10))
  (tc:vi-rect x1 y1 x2 y2 7)
  (tc:vi-rect (+ x1 6) (+ y1 6) (- x2 6) (- y2 6) 4)
  ;; Tulangan bawah (merah)
  (setq sx (/ (- (- x2 x1) 20) 3) i 0)
  (repeat 4
    (fill_image (+ x1 8 (* i sx)) (- y2 13) 5 5 1)
    (setq i (1+ i)))
  ;; Tulangan atas (hanger)
  (fill_image (+ x1 8) (+ y1 8) 4 4 1)
  (fill_image (- x2 12) (+ y1 8) 4 4 1)
  (end_image))

(defun tc:preview-col (key / sz w h x1 y1 x2 y2)
  (setq sz (tc:img-clear key 250) w (car sz) h (cadr sz)
        x1 (- (/ w 2) 24) x2 (+ (/ w 2) 24) y1 (- (/ h 2) 24) y2 (+ (/ h 2) 24))
  (tc:vi-rect x1 y1 x2 y2 7)
  (tc:vi-rect (+ x1 6) (+ y1 6) (- x2 6) (- y2 6) 4)
  (fill_image (+ x1 8) (+ y1 8) 5 5 1)
  (fill_image (- x2 13) (+ y1 8) 5 5 1)
  (fill_image (+ x1 8) (- y2 13) 5 5 1)
  (fill_image (- x2 13) (- y2 13) 5 5 1)
  (fill_image (- (/ w 2) 2) (+ y1 8) 4 4 1)
  (fill_image (- (/ w 2) 2) (- y2 12) 4 4 1)
  (end_image))

(defun tc:preview-stair (key / sz w h i x y dx dy)
  (setq sz (tc:img-clear key 250) w (car sz) h (cadr sz)
        x 14 y (- h 10) dx (/ (- w 32) 6) dy (/ (- h 24) 6) i 0)
  (repeat 6
    (vector_image x y x (- y dy) 4)
    (vector_image x (- y dy) (+ x dx) (- y dy) 4)
    (setq x (+ x dx) y (- y dy) i (1+ i)))
  (vector_image x y x (+ y 12) 7)
  (vector_image x (+ y 12) 26 (- h 10) 7)
  (vector_image 14 (- h 10) 26 (- h 10) 7)
  (end_image))

;;; ---------- Icon tiles untuk TC_HUB Dashboard ------------------
(defun tc:draw-hub-icon (key idx / sz w h cx cy)
  (setq sz (tc:img-clear key 250) w (car sz) h (cadr sz) cx (/ w 2) cy (/ h 2))
  (cond
    ;; 0: TOM Batch Plot PDF
    ((= idx 0)
     (tc:vi-rect (- cx 16) 8 (+ cx 16) (- h 10) 7)
     (fill_image (- cx 16) 8 33 10 1)
     (vector_image (- cx 10) 26 (+ cx 10) 26 4)
     (vector_image (- cx 10) 32 (+ cx 10) 32 4)
     (vector_image (- cx 10) 38 (+ cx 4) 38 4))
    ;; 1: Pipe & Fittings
    ((= idx 1)
     (tc:vi-rect 12 (- cy 9) (- w 12) (+ cy 9) 4)
     (tc:vi-rect (- cx 9) 8 (+ cx 9) (- cy 9) 4)
     (vector_image 12 cy (- w 12) cy 1)
     (vector_image cx 8 cx cy 1))
    ;; 2: HVAC Duct
    ((= idx 2)
     (tc:vi-rect 12 (- cy 12) (- w 18) (+ cy 12) 4)
     (vector_image (- w 18) (- cy 12) (- w 10) (- cy 18) 4)
     (vector_image 12 (- cy 12) 20 (- cy 18) 4)
     (vector_image 20 (- cy 18) (- w 10) (- cy 18) 4)
     (vector_image 20 cy (- w 26) cy 30))
    ;; 3: QS Take-Off / Table
    ((= idx 3)
     (tc:vi-rect 14 10 (- w 14) (- h 10) 7)
     (fill_image 14 10 (- w 28) 9 4)
     (vector_image 14 28 (- w 14) 28 8)
     (vector_image 14 38 (- w 14) 38 8)
     (vector_image cx 19 cx (- h 10) 8))
    ;; 4: Beton & Rebar
    ((= idx 4)
     (tc:vi-rect (- cx 16) 10 (+ cx 16) (- h 10) 7)
     (tc:vi-rect (- cx 11) 15 (+ cx 11) (- h 15) 4)
     (fill_image (- cx 9) (- h 20) 4 4 1)
     (fill_image (+ cx 5) (- h 20) 4 4 1))
    ;; 5: Steel WF / Grid
    ((= idx 5)
     (fill_image (- cx 16) 10 32 5 4)
     (fill_image (- cx 3) 10 6 (- h 20) 4)
     (fill_image (- cx 16) (- h 15) 32 5 4)
     (vector_image 12 cy (- w 12) cy 30))
    ;; 6: Tangga Arsitek
    ((= idx 6)
     (vector_image 14 (- h 10) 14 (- h 20) 4)
     (vector_image 14 (- h 20) 26 (- h 20) 4)
     (vector_image 26 (- h 20) 26 (- h 30) 4)
     (vector_image 26 (- h 30) 38 (- h 30) 4)
     (vector_image 38 (- h 30) 38 (- h 40) 4)
     (vector_image 38 (- h 40) 50 (- h 40) 4))
    ;; 7: Lighting / Electrical
    ((= idx 7)
     (vector_image cx 8 (- cx 10) cy 2)
     (vector_image (- cx 10) cy (+ cx 2) cy 2)
     (vector_image (+ cx 2) cy (- cx 4) (- h 8) 2)
     (vector_image (- cx 4) (- h 8) (+ cx 12) (- cy 4) 2)
     (vector_image (+ cx 12) (- cy 4) cx (- cy 4) 2)
     (vector_image cx (- cy 4) (+ cx 6) 8 2)))
  (end_image))

;;; ---------- 1. TC_PIPEFIT: Mech-Q Style Pipe & Fittings Utility -
(defun tc:draw-pipe-fit (fitIdx matName dn od idMm mode uIdx / p1 p2 ang nx ny fac halfOD mid len)
  (setq fac (/ 0.001 (tc:unit-factor uIdx)) ; mm -> unit gambar
        halfOD (* 0.5 od fac))
  (tc:ensure-layer "TCAD_PIPE" 7)
  (tc:ensure-layer "TCAD_PIPE_CL" 1)
  (tc:ensure-layer "TCAD_PIPE_FIT" 5)
  (tc:ensure-layer "TCAD_PIPE_TXT" 2)
  (cond
    ;; Pipe lurus (0)
    ((= fitIdx 0)
     (if (and (setq p1 (getpoint "\nKlik titik awal pipa: "))
              (setq p2 (getpoint p1 "\nKlik titik akhir pipa: ")))
       (progn
         (setq ang (angle p1 p2)
               nx (* (- (sin ang)) halfOD)
               ny (* (cos ang) halfOD)
               mid (list (* 0.5 (+ (car p1) (car p2))) (* 0.5 (+ (cadr p1) (cadr p2))))
               len (* (distance p1 p2) (tc:unit-factor uIdx)))
         (tc:add-line p1 p2 "TCAD_PIPE_CL")
         (if (= mode "1") ; double line
           (tc:add-lwpoly
             (list (list (+ (car p1) nx) (+ (cadr p1) ny))
                   (list (+ (car p2) nx) (+ (cadr p2) ny))
                   (list (- (car p2) nx) (- (cadr p2) ny))
                   (list (- (car p1) nx) (- (cadr p1) ny)))
             t "TCAD_PIPE"))
         (tc:add-text mid
           (strcat matName " DN" (itoa dn) " L=" (tc:fmt len 2) "m")
           (max (* 0.6 halfOD) (* 100.0 fac)) "MC" "TCAD_PIPE_TXT"))))
    ;; Fitting di 1 titik (Elbow/Tee/Cap/Coupling/Reducer/U-Bend/Wye)
    (t
     (if (setq p1 (getpoint "\nKlik titik penempatan fitting: "))
       (progn
         (setq len (* (max 120.0 (* od 2.2)) fac))
         (cond
           ((= fitIdx 1) ; Elbow 90
            (tc:add-lwpoly
              (list (list (- (car p1) halfOD) (- (cadr p1) len))
                    (list (- (car p1) halfOD) (+ (cadr p1) halfOD))
                    (list (+ (car p1) len) (+ (cadr p1) halfOD))
                    (list (+ (car p1) len) (- (cadr p1) halfOD))
                    (list (+ (car p1) halfOD) (- (cadr p1) halfOD))
                    (list (+ (car p1) halfOD) (- (cadr p1) len)))
              t "TCAD_PIPE")
            (tc:add-line (list (car p1) (- (cadr p1) len)) p1 "TCAD_PIPE_CL")
            (tc:add-line p1 (list (+ (car p1) len) (cadr p1)) "TCAD_PIPE_CL"))
           ((or (= fitIdx 2) (= fitIdx 3)) ; Tee
            (tc:add-lwpoly
              (list (list (- (car p1) len) (- (cadr p1) halfOD))
                    (list (+ (car p1) len) (- (cadr p1) halfOD))
                    (list (+ (car p1) len) (+ (cadr p1) halfOD))
                    (list (- (car p1) len) (+ (cadr p1) halfOD)))
              t "TCAD_PIPE")
            (tc:add-lwpoly
              (list (list (- (car p1) halfOD) (+ (cadr p1) halfOD))
                    (list (+ (car p1) halfOD) (+ (cadr p1) halfOD))
                    (list (+ (car p1) halfOD) (+ (cadr p1) len))
                    (list (- (car p1) halfOD) (+ (cadr p1) len)))
              t "TCAD_PIPE")
            (tc:add-line (list (- (car p1) len) (cadr p1)) (list (+ (car p1) len) (cadr p1)) "TCAD_PIPE_CL")
            (tc:add-line p1 (list (car p1) (+ (cadr p1) len)) "TCAD_PIPE_CL"))
           (t ; Fitting generik terukur (Cap / Coupling / El45 / Reducer / U-Bend / Wye)
            (tc:add-lwpoly
              (list (list (- (car p1) (* len 0.6)) (- (cadr p1) halfOD))
                    (list (+ (car p1) (* len 0.6)) (- (cadr p1) halfOD))
                    (list (+ (car p1) (* len 0.6)) (+ (cadr p1) halfOD))
                    (list (- (car p1) (* len 0.6)) (+ (cadr p1) halfOD)))
              t "TCAD_PIPE_FIT")
            (tc:add-line (list (- (car p1) (* len 0.6)) (cadr p1))
                         (list (+ (car p1) (* len 0.6)) (cadr p1)) "TCAD_PIPE_CL")))
         (tc:add-text (list (car p1) (+ (cadr p1) (* halfOD 1.8)))
           (strcat (nth fitIdx '("PIPE" "ELB90" "TEE" "CROSS" "CAP" "COUP" "ELB45" "RED" "UBEND" "WYE45"))
                   " " matName " DN" (itoa dn))
           (max (* 0.55 halfOD) (* 80.0 fac)) "C" "TCAD_PIPE_TXT"))))))

(defun c:TC_PIPEFIT ( / *error* mats dns fitNames matIdx dnIdx fitIdx mode uIdx
                        m d od wall idMm fn id act i)
  (defun *error* (msg)
    (if (not (wcmatch (strcase (if msg msg "")) "*CANCEL*,*QUIT*,*EXIT*"))
      (princ (strcat "\nTC_PIPEFIT error: " msg)))
    (princ))

  ;; (nama wall_ratio)
  (setq mats
    '(("PVC-DWV" 0.065) ("PVC Sch40" 0.068) ("PVC Sch80" 0.095)
      ("PPR PN20" 0.160) ("HDPE PN10" 0.080) ("GI / Galvanized" 0.065)
      ("Black Steel" 0.060) ("Copper Type L" 0.045))
    ;; (DN OD_mm)
    dns
    '((15 21.3) (20 26.9) (25 33.7) (32 42.4) (40 48.3)
      (50 60.3) (65 76.1) (80 88.9) (100 114.3) (125 139.7)
      (150 168.3) (200 219.1) (250 273.0) (300 323.9))
    fitNames
    '("PIPE LURUS" "ELBOW 90" "TEE" "TEE VERTIKAL" "END CAP"
      "COUPLING" "ELBOW 45" "REDUCER" "U-BEND 180" "WYE 45")
    matIdx 0 dnIdx 5 fitIdx 0 mode "1" uIdx (tc:unit-guess))

  (defun tc:pf-refresh ( / mInfo dInfo odVal wallVal idVal j)
    (setq mInfo (nth matIdx mats)
          dInfo (nth dnIdx dns)
          odVal (cadr dInfo)
          wallVal (* odVal (cadr mInfo))
          idVal (- odVal (* 2.0 wallVal)))
    (set_tile "fitname" (nth fitIdx fitNames))
    (set_tile "od" (strcat "OD = " (tc:fmt odVal 2) " mm"))
    (set_tile "id" (strcat "ID = " (tc:fmt idVal 2) " mm"))
    (set_tile "wt" (strcat "Wall = " (tc:fmt wallVal 2) " mm"))
    (setq j 0)
    (repeat 10
      (tc:draw-fit-icon (strcat "f" (itoa j)) j (= j fitIdx))
      (setq j (1+ j))))

  (setq fn
    (tc:dcl-write
      '("tc_pipefit : dialog { label = \"[THOMAS-CAD] Pipe & Pipe Fittings Utility\";"
        " : row {"
        "  : image_button { key = \"f0\"; width = 16; height = 4; fixed_width = true; fixed_height = true; color = 250; }"
        "  : image_button { key = \"f1\"; width = 16; height = 4; fixed_width = true; fixed_height = true; color = 250; }"
        "  : image_button { key = \"f2\"; width = 16; height = 4; fixed_width = true; fixed_height = true; color = 250; }"
        "  : image_button { key = \"f3\"; width = 16; height = 4; fixed_width = true; fixed_height = true; color = 250; }"
        "  : image_button { key = \"f4\"; width = 16; height = 4; fixed_width = true; fixed_height = true; color = 250; } }"
        " : row {"
        "  : image_button { key = \"f5\"; width = 16; height = 4; fixed_width = true; fixed_height = true; color = 250; }"
        "  : image_button { key = \"f6\"; width = 16; height = 4; fixed_width = true; fixed_height = true; color = 250; }"
        "  : image_button { key = \"f7\"; width = 16; height = 4; fixed_width = true; fixed_height = true; color = 250; }"
        "  : image_button { key = \"f8\"; width = 16; height = 4; fixed_width = true; fixed_height = true; color = 250; }"
        "  : image_button { key = \"f9\"; width = 16; height = 4; fixed_width = true; fixed_height = true; color = 250; } }"
        " : row {"
        "  : boxed_column { label = \"Spesifikasi Pipa\"; width = 44;"
        "   : text { key = \"fitname\"; width = 28; }"
        "   : popup_list { key = \"mat\"; label = \"Type / Material\"; edit_width = 22; }"
        "   : popup_list { key = \"dn\"; label = \"Size DN (mm)\"; edit_width = 12; }"
        "   : popup_list { key = \"unit\"; label = \"Satuan Gambar\"; edit_width = 16; } }"
        "  : boxed_column { label = \"Dimensi Aktual\"; width = 22;"
        "   : text { key = \"od\"; width = 20; }"
        "   : text { key = \"id\"; width = 20; }"
        "   : text { key = \"wt\"; width = 20; } }"
        "  : boxed_radio_column { label = \"Draw Mode\"; width = 18;"
        "   : radio_button { key = \"m0\"; label = \"Single Line\"; }"
        "   : radio_button { key = \"m1\"; label = \"Double Line\"; } } }"
        " : row {"
        "  : button { key = \"draw\"; label = \"Gambar di CAD  <\"; is_default = true; }"
        "  : button { key = \"calc\"; label = \"Hitung Sizing (HW)\"; }"
        "  : button { key = \"cancel\"; label = \"Tutup\"; is_cancel = true; } } }")))
  (setq id (load_dialog fn))
  (if (and (> id 0) (new_dialog "tc_pipefit" id))
    (progn
      (tc:dcl-fill "mat" (mapcar 'car mats))
      (tc:dcl-fill "dn" (mapcar '(lambda (x) (itoa (car x))) dns))
      (tc:dcl-fill "unit" '("Millimeter (mm)" "Centimeter (cm)" "Meter (m)"))
      (set_tile "mat" (itoa matIdx))
      (set_tile "dn" (itoa dnIdx))
      (set_tile "unit" (itoa uIdx))
      (set_tile "m1" "1")
      (tc:pf-refresh)
      (setq i 0)
      (repeat 10
        (action_tile (strcat "f" (itoa i)) (strcat "(setq fitIdx " (itoa i) ")(tc:pf-refresh)"))
        (setq i (1+ i)))
      (action_tile "mat" "(setq matIdx (atoi $value))(tc:pf-refresh)")
      (action_tile "dn" "(setq dnIdx (atoi $value))(tc:pf-refresh)")
      (action_tile "unit" "(setq uIdx (atoi $value))")
      (action_tile "m0" "(setq mode \"0\")")
      (action_tile "m1" "(setq mode \"1\")")
      (action_tile "draw" "(done_dialog 1)")
      (action_tile "calc" "(done_dialog 2)")
      (action_tile "cancel" "(done_dialog 0)")
      (setq act (start_dialog))))
  (tc:dcl-cleanup id fn)

  (cond
    ((= act 1)
     (setq m (nth matIdx mats)
           d (nth dnIdx dns)
           od (cadr d)
           wall (* od (cadr m))
           idMm (- od (* 2.0 wall)))
     (tc:draw-pipe-fit fitIdx (car m) (car d) od idMm mode uIdx))
    ((= act 2)
     (c:TC_MEPPIPE)))
  (princ))

;;; ---------- 2. TC_HUB: Visual Dashboard Icon Launcher ----------
(defun c:TC_HUB ( / fn id act i)
  (setq fn
    (tc:dcl-write
      '("tc_hub : dialog { label = \"[THOMAS-CAD v2.1] Visual Control Hub\";"
        " : row {"
        "  : column { : image_button { key = \"h0\"; width = 14; height = 4; fixed_width = true; fixed_height = true; color = 250; } : text { label = \"TOM Plot\"; alignment = centered; } }"
        "  : column { : image_button { key = \"h1\"; width = 14; height = 4; fixed_width = true; fixed_height = true; color = 250; } : text { label = \"Pipe & Fit\"; alignment = centered; } }"
        "  : column { : image_button { key = \"h2\"; width = 14; height = 4; fixed_width = true; fixed_height = true; color = 250; } : text { label = \"HVAC Duct\"; alignment = centered; } }"
        "  : column { : image_button { key = \"h3\"; width = 14; height = 4; fixed_width = true; fixed_height = true; color = 250; } : text { label = \"QS BOQ\"; alignment = centered; } } }"
        " : row {"
        "  : column { : image_button { key = \"h4\"; width = 14; height = 4; fixed_width = true; fixed_height = true; color = 250; } : text { label = \"Balok SNI\"; alignment = centered; } }"
        "  : column { : image_button { key = \"h5\"; width = 14; height = 4; fixed_width = true; fixed_height = true; color = 250; } : text { label = \"Grid & Baja\"; alignment = centered; } }"
        "  : column { : image_button { key = \"h6\"; width = 14; height = 4; fixed_width = true; fixed_height = true; color = 250; } : text { label = \"Tangga Arc\"; alignment = centered; } }"
        "  : column { : image_button { key = \"h7\"; width = 14; height = 4; fixed_width = true; fixed_height = true; color = 250; } : text { label = \"Kabel PUIL\"; alignment = centered; } } }"
        " : row {"
        "  : button { key = \"bar\"; label = \"Buka Icon Toolbar (Floating)\"; }"
        "  : button { key = \"cancel\"; label = \"Tutup\"; is_cancel = true; } } }")))
  (setq id (load_dialog fn))
  (if (and (> id 0) (new_dialog "tc_hub" id))
    (progn
      (setq i 0)
      (repeat 8
        (tc:draw-hub-icon (strcat "h" (itoa i)) i)
        (action_tile (strcat "h" (itoa i)) (strcat "(done_dialog " (itoa (+ 10 i)) ")"))
        (setq i (1+ i)))
      (action_tile "bar" "(done_dialog 2)")
      (action_tile "cancel" "(done_dialog 0)")
      (setq act (start_dialog))))
  (tc:dcl-cleanup id fn)
  (cond
    ((= act 2)  (c:TC_BAR))
    ((= act 10) (c:TOM))
    ((= act 11) (c:TC_PIPEFIT))
    ((= act 12) (c:TC_MEPDUCT))
    ((= act 13) (c:TC_QSLAY))
    ((= act 14) (c:TC_STBEAM))
    ((= act 15) (c:TC_STGRID))
    ((= act 16) (c:TC_ARSTAIR))
    ((= act 17) (c:TC_MEPELEC)))
  (princ))

;;; ---------- 3. TC_BAR: Launch Floating Dark Icon Toolbar -------
(defun c:TC_BAR ( / d scr sh)
  (if (and (setq d (bpg:plugindir))
           (setq scr (findfile (strcat d "\\toolbar.ps1")))
           (vl-file-size scr))
    (progn
      (setq sh (vl-catch-all-apply 'vlax-create-object (list "WScript.Shell")))
      (if (and sh (not (vl-catch-all-error-p sh)))
        (progn
          (vl-catch-all-apply 'vlax-invoke-method
            (list sh 'Run
              (strcat "powershell -NoProfile -STA -ExecutionPolicy Bypass -WindowStyle Hidden -File \"" scr "\"")
              0 :vlax-false))
          (vl-catch-all-apply 'vlax-release-object (list sh))
          (princ "\n[THOMAS-CAD] Icon Toolbar dibuka."))))
    (alert "File toolbar.ps1 tidak ditemukan."))
  (princ))

(princ)
