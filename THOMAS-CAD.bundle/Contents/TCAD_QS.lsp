;;; ---------------------------------------------------------------
;;; TCAD_QS.lsp - Quantity Surveyor (QS) Suite untuk THOMAS-CAD v2.0
;;; Commands  : TC_QSLEN, TC_QSAREA, TC_QSBLK, TC_QSLAY,
;;;             TC_QSCONC, TC_QSEARTH, TC_QSNUM
;;; Compatible: AutoCAD 2018-2026 (Windows)
;;; ---------------------------------------------------------------
(vl-load-com)

;;; ---------- 1. Take-Off Panjang per Layer ----------------------
(defun c:TC_QSLEN ( / *error* uIdx modeIdx waste wallH ss i e lay l byLay cntLay
                      totL totGross totWall lines rows fac fn id act pts p pt ent)
  (defun *error* (msg)
    (if (not (wcmatch (strcase (if msg msg "")) "*CANCEL*,*QUIT*,*EXIT*"))
      (princ (strcat "\nTC_QSLEN error: " msg)))
    (princ))

  (setq uIdx (tc:unit-guess) modeIdx 0 waste 5.0 wallH 0.0)
  (setq fn
    (tc:dcl-write
      '("tc_qslen : dialog { label = \"[THOMAS-CAD QS] Take-Off Panjang & Pipa\";"
        " : popup_list { key = \"mode\"; label = \"Metode Ambil\"; }"
        " : popup_list { key = \"unit\"; label = \"Satuan Gambar\"; }"
        " : edit_box { key = \"waste\"; label = \"Faktor Waste (%)\"; edit_width = 10; }"
        " : edit_box { key = \"wh\"; label = \"Tinggi Dinding/Area (m, 0=skip)\"; edit_width = 10; }"
        " ok_cancel; }")))
  (setq id (load_dialog fn))
  (if (and (> id 0) (new_dialog "tc_qslen" id))
    (progn
      (tc:dcl-fill "mode" '("Pilih Objek (Single / Multiple)" "Buat Garis / Polyline Sendiri (Klik Titik)"))
      (tc:dcl-fill "unit" '("Millimeter (mm)" "Centimeter (cm)" "Meter (m)"))
      (set_tile "mode" (itoa modeIdx))
      (set_tile "unit" (itoa uIdx))
      (set_tile "waste" (tc:fmt waste 1))
      (set_tile "wh" (tc:fmt wallH 2))
      (action_tile "accept"
        "(setq modeIdx (atoi (get_tile \"mode\")) uIdx (atoi (get_tile \"unit\")) waste (max 0.0 (tc:num (get_tile \"waste\") 0.0)) wallH (max 0.0 (tc:num (get_tile \"wh\") 0.0)))(done_dialog 1)")
      (action_tile "cancel" "(done_dialog 0)")
      (setq act (start_dialog))))
  (tc:dcl-cleanup id fn)

  (if (= act 1)
    (progn
      (if (= modeIdx 1)
        (progn
          (setq pts nil)
          (if (setq p (getpoint "\nKlik titik awal garis ukur: "))
            (progn
              (setq pts (list p))
              (while (setq pt (getpoint p "\nKlik titik berikutnya (Enter selesai): "))
                (setq pts (append pts (list pt)) p pt))))
          (if (>= (length pts) 2)
            (progn
              (tc:ensure-layer "TCAD_QS_LINE" 4)
              (setq ent (tc:add-lwpoly pts nil "TCAD_QS_LINE")
                    ss (ssadd))
              (if ent (ssadd ent ss)))))
        (progn
          (princ "\nPilih garis / polyline / arc / spline / circle (Single/Multiple): ")
          (setq ss (ssget '((0 . "LINE,LWPOLYLINE,POLYLINE,ARC,SPLINE,CIRCLE,ELLIPSE"))))))
      (if (or (not ss) (= (sslength ss) 0))
        (alert "Tidak ada objek garis yang dipilih/dibuat.")
        (progn
          (setq fac (tc:unit-factor uIdx)
                i 0 totL 0.0 byLay nil cntLay nil)
          (repeat (sslength ss)
            (setq e (ssname ss i) i (1+ i)
                  lay (cdr (assoc 8 (entget e)))
                  l (tc:ent-length e))
            (if l
              (setq l (* l fac)
                    totL (+ totL l)
                    byLay (tc:assoc-add lay l byLay)
                    cntLay (tc:assoc-inc lay cntLay))))
          (setq byLay (vl-sort byLay '(lambda (a b) (< (strcase (car a)) (strcase (car b)))))
                totGross (* totL (+ 1.0 (/ waste 100.0)))
                totWall (* totGross wallH)
                lines (list (strcat "Satuan gambar: " (tc:unit-name uIdx) "  |  Waste: " (tc:fmt waste 1) "%")
                            "----------------------------------------------------------------")
                rows nil)
          (foreach pair byLay
            (setq lay (car pair)
                  l (cdr pair)
                  rows (append rows
                         (list
                           (append
                             (list lay
                                   (itoa (cdr (assoc lay cntLay)))
                                   (tc:fmt l 3)
                                   (tc:fmt (* l (+ 1.0 (/ waste 100.0))) 3))
                             (if (> wallH 0.0)
                               (list (tc:fmt (* l (+ 1.0 (/ waste 100.0)) wallH) 2))
                               nil))))
                  lines (append lines
                          (list (strcat lay "  |  " (itoa (cdr (assoc lay cntLay))) " pcs  |  "
                                        (tc:fmt l 3) " m  |  +Waste: "
                                        (tc:fmt (* l (+ 1.0 (/ waste 100.0))) 3) " m"
                                        (if (> wallH 0.0)
                                          (strcat "  |  Luas: " (tc:fmt (* l (+ 1.0 (/ waste 100.0)) wallH) 2) " m2")
                                          ""))))))
          (setq lines (append lines
                        (list "----------------------------------------------------------------"
                              (strcat "TOTAL BERSIH  : " (tc:fmt totL 3) " m")
                              (strcat "TOTAL + WASTE : " (tc:fmt totGross 3) " m")
                              (if (> wallH 0.0)
                                (strcat "TOTAL LUAS    : " (tc:fmt totWall 2) " m2")
                                ""))))
          (setq rows (append rows
                       (list
                         (append
                           (list "TOTAL" (itoa (sslength ss)) (tc:fmt totL 3) (tc:fmt totGross 3))
                           (if (> wallH 0.0) (list (tc:fmt totWall 2)) nil)))))
          (tc:show-report
            "QS - Take-Off Panjang"
            lines
            (append '("Layer" "Qty" "Panjang (m)" "Panjang+Waste (m)")
                    (if (> wallH 0.0) '("Luas (m2)") nil))
            rows
            "QS_TakeOff_Panjang")))))
  (princ))

;;; ---------- 2. Take-Off Luas & Ruangan -------------------------
(defun c:TC_QSAREA ( / *error* uIdx modeIdx waste doLbl ss i e lay a p byLay cntLay perLay
                       totA totGross totP fac fn id act c th pts pt p0 ent lastEnt newEnt)
  (defun *error* (msg)
    (if (not (wcmatch (strcase (if msg msg "")) "*CANCEL*,*QUIT*,*EXIT*"))
      (princ (strcat "\nTC_QSAREA error: " msg)))
    (princ))

  (setq uIdx (tc:unit-guess) modeIdx 0 waste 5.0 doLbl "1")
  (setq fn
    (tc:dcl-write
      '("tc_qsarea : dialog { label = \"[THOMAS-CAD QS] Take-Off Luas & Keliling\";"
        " : popup_list { key = \"mode\"; label = \"Metode Ambil\"; }"
        " : popup_list { key = \"unit\"; label = \"Satuan Gambar\"; }"
        " : edit_box { key = \"waste\"; label = \"Faktor Waste (%)\"; edit_width = 10; }"
        " : toggle { key = \"lbl\"; label = \"Tulis label luas (m2) otomatis di tengah area\"; }"
        " ok_cancel; }")))
  (setq id (load_dialog fn))
  (if (and (> id 0) (new_dialog "tc_qsarea" id))
    (progn
      (tc:dcl-fill "mode"
        '("Pilih Objek (Single / Multiple)"
          "Buat Area / Polyline Sendiri (Klik Titik)"
          "Klik di Dalam Area Tertutup (Boundary)"))
      (tc:dcl-fill "unit" '("Millimeter (mm)" "Centimeter (cm)" "Meter (m)"))
      (set_tile "mode" (itoa modeIdx))
      (set_tile "unit" (itoa uIdx))
      (set_tile "waste" (tc:fmt waste 1))
      (set_tile "lbl" doLbl)
      (action_tile "accept"
        "(setq modeIdx (atoi (get_tile \"mode\")) uIdx (atoi (get_tile \"unit\")) waste (max 0.0 (tc:num (get_tile \"waste\") 0.0)) doLbl (get_tile \"lbl\"))(done_dialog 1)")
      (action_tile "cancel" "(done_dialog 0)")
      (setq act (start_dialog))))
  (tc:dcl-cleanup id fn)

  (if (= act 1)
    (progn
      (cond
        ((= modeIdx 1)
         (setq pts nil)
         (if (setq p0 (getpoint "\nKlik titik sudut pertama area: "))
           (progn
             (setq pts (list p0))
             (while (setq pt (getpoint (last pts) "\nKlik sudut berikutnya (Enter untuk tutup area): "))
               (setq pts (append pts (list pt))))))
         (if (>= (length pts) 3)
           (progn
             (tc:ensure-layer "TCAD_QS_AREA" 3)
             (setq ent (tc:add-lwpoly pts t "TCAD_QS_AREA")
                   ss (ssadd))
             (if ent (ssadd ent ss)))))
        ((= modeIdx 2)
         (tc:ensure-layer "TCAD_QS_AREA" 3)
         (setq ss (ssadd))
         (while (setq pt (getpoint "\nKlik titik di dalam ruangan/area tertutup (Enter selesai): "))
           (setq lastEnt (entlast))
           (vl-catch-all-apply '(lambda () (command "_.-BOUNDARY" pt "")))
           (setq newEnt (entlast))
           (if (and newEnt (not (eq newEnt lastEnt)))
             (progn
               (vl-catch-all-apply 'vla-put-layer (list (vlax-ename->vla-object newEnt) "TCAD_QS_AREA"))
               (ssadd newEnt ss))
             (princ "\n  Area tidak tertutup rapat di titik tersebut."))))
        (t
         (princ "\nPilih polyline tertutup / circle / hatch / ellipse (Single/Multiple): ")
         (setq ss (ssget '((0 . "LWPOLYLINE,POLYLINE,CIRCLE,ELLIPSE,HATCH,REGION"))))))

      (if (or (not ss) (= (sslength ss) 0))
        (alert "Tidak ada area yang dipilih atau terbentuk.")
        (progn
          (setq fac (tc:unit-factor uIdx)
                th (tc:text-height-default)
                i 0 totA 0.0 totP 0.0 byLay nil cntLay nil perLay nil)
          (if (= doLbl "1") (tc:ensure-layer "TCAD_QS_LABEL" 2))
          (repeat (sslength ss)
            (setq e (ssname ss i) i (1+ i)
                  lay (cdr (assoc 8 (entget e)))
                  a (tc:ent-area e)
                  p (tc:ent-length e))
            (if a
              (progn
                (setq a (* a fac fac)
                      p (if p (* p fac) 0.0)
                      totA (+ totA a)
                      totP (+ totP p)
                      byLay (tc:assoc-add lay a byLay)
                      perLay (tc:assoc-add lay p perLay)
                      cntLay (tc:assoc-inc lay cntLay))
                (if (and (= doLbl "1") (setq c (tc:ent-center e)))
                  (tc:add-text c (strcat (tc:fmt a 2) " m2") th "MC" "TCAD_QS_LABEL")))))
          (setq byLay (vl-sort byLay '(lambda (a b) (< (strcase (car a)) (strcase (car b)))))
                totGross (* totA (+ 1.0 (/ waste 100.0)))
                lines (list (strcat "Satuan gambar: " (tc:unit-name uIdx) "  |  Waste: " (tc:fmt waste 1) "%")
                            "----------------------------------------------------------------")
                rows nil)
          (foreach pair byLay
            (setq lay (car pair)
                  a (cdr pair)
                  p (cdr (assoc lay perLay))
                  rows (append rows
                         (list (list lay (itoa (cdr (assoc lay cntLay)))
                                     (tc:fmt a 3) (tc:fmt (* a (+ 1.0 (/ waste 100.0))) 3)
                                     (tc:fmt p 2))))
                  lines (append lines
                          (list (strcat lay "  |  " (itoa (cdr (assoc lay cntLay))) " area  |  "
                                        (tc:fmt a 3) " m2  |  +Waste: "
                                        (tc:fmt (* a (+ 1.0 (/ waste 100.0))) 3) " m2  |  Kel: "
                                        (tc:fmt p 2) " m")))))
          (setq lines (append lines
                        (list "----------------------------------------------------------------"
                              (strcat "TOTAL LUAS BERSIH  : " (tc:fmt totA 3) " m2")
                              (strcat "TOTAL LUAS + WASTE : " (tc:fmt totGross 3) " m2")
                              (strcat "TOTAL KELILING     : " (tc:fmt totP 2) " m"))))
          (setq rows (append rows
                       (list (list "TOTAL" (itoa (sslength ss))
                                   (tc:fmt totA 3) (tc:fmt totGross 3) (tc:fmt totP 2)))))
          (princ (strcat "\n[THOMAS-CAD] Luas terukur = " (tc:fmt totA 3) " m2 (+Waste: " (tc:fmt totGross 3) " m2)"))
          (tc:show-report
            "QS - Take-Off Luas & Keliling"
            lines
            '("Layer" "Qty" "Luas (m2)" "Luas+Waste (m2)" "Keliling (m)")
            rows
            "QS_TakeOff_Luas")))))
  (princ))

;;; ---------- 3. Hitung Blok & Komponen BOQ ----------------------
(defun c:TC_QSBLK ( / *error* ss i e nm lay key counts tot lines rows)
  (defun *error* (msg)
    (if (not (wcmatch (strcase (if msg msg "")) "*CANCEL*,*QUIT*,*EXIT*"))
      (princ (strcat "\nTC_QSBLK error: " msg)))
    (princ))

  (princ "\nPilih blok / komponen (Enter untuk semua blok di tab ini): ")
  (setq ss (ssget '((0 . "INSERT"))))
  (if (not ss)
    (setq ss (ssget "_X" (list '(0 . "INSERT") (cons 410 (getvar "CTAB"))))))
  (if (not ss)
    (alert "Tidak ada blok yang ditemukan.")
    (progn
      (setq i 0 counts nil tot 0)
      (repeat (sslength ss)
        (setq e (ssname ss i) i (1+ i)
              nm (tc:effname e)
              lay (cdr (assoc 8 (entget e)))
              key (strcat nm "||" lay)
              counts (tc:assoc-inc key counts)
              tot (1+ tot)))
      (setq counts (vl-sort counts '(lambda (a b) (< (strcase (car a)) (strcase (car b)))))
            lines (list (strcat "Total blok terhitung: " (itoa tot) " unit")
                        "----------------------------------------------------------------")
            rows nil)
      (foreach pair counts
        (setq key (car pair)
              nm (substr key 1 (vl-string-search "||" key))
              lay (substr key (+ 3 (vl-string-search "||" key)))
              rows (append rows (list (list nm lay (itoa (cdr pair)) "Unit")))
              lines (append lines (list (strcat nm "  [" lay "]  :  " (itoa (cdr pair)) " unit")))))
      (setq rows (append rows (list (list "TOTAL" "-" (itoa tot) "Unit"))))
      (tc:show-report
        "QS - Rekap Blok & Komponen"
        lines
        '("Nama Blok" "Layer" "Jumlah" "Satuan")
        rows
        "QS_Rekap_Blok")))
  (princ))

;;; ---------- 4. Rekap Layer Lengkap BOQ -------------------------
(defun c:TC_QSLAY ( / *error* uIdx fac ss i e ed typ lay l a
                      cObj cBlk sumL sumA lays lines rows fn id act)
  (defun *error* (msg)
    (if (not (wcmatch (strcase (if msg msg "")) "*CANCEL*,*QUIT*,*EXIT*"))
      (princ (strcat "\nTC_QSLAY error: " msg)))
    (princ))

  (setq uIdx (tc:unit-guess))
  (setq fn
    (tc:dcl-write
      '("tc_qslay : dialog { label = \"[THOMAS-CAD QS] Rekap Layer Lengkap\";"
        " : popup_list { key = \"unit\"; label = \"Satuan Gambar\"; }"
        " : text { label = \"Menghitung jumlah objek, blok, panjang (m), dan luas (m2) tiap layer.\"; }"
        " ok_cancel; }")))
  (setq id (load_dialog fn))
  (if (and (> id 0) (new_dialog "tc_qslay" id))
    (progn
      (tc:dcl-fill "unit" '("Millimeter (mm)" "Centimeter (cm)" "Meter (m)"))
      (set_tile "unit" (itoa uIdx))
      (action_tile "accept" "(setq uIdx (atoi (get_tile \"unit\")))(done_dialog 1)")
      (action_tile "cancel" "(done_dialog 0)")
      (setq act (start_dialog))))
  (tc:dcl-cleanup id fn)

  (if (= act 1)
    (progn
      (princ "\nPilih objek (Enter untuk semua objek di tab aktif): ")
      (setq ss (ssget))
      (if (not ss)
        (setq ss (ssget "_X" (list (cons 410 (getvar "CTAB"))))))
      (if (not ss)
        (alert "Tidak ada objek.")
        (progn
          (setq fac (tc:unit-factor uIdx)
                i 0 cObj nil cBlk nil sumL nil sumA nil lays nil)
          (repeat (sslength ss)
            (setq e (ssname ss i) i (1+ i)
                  ed (entget e)
                  typ (cdr (assoc 0 ed))
                  lay (cdr (assoc 8 ed))
                  cObj (tc:assoc-inc lay cObj))
            (if (not (member lay lays)) (setq lays (cons lay lays)))
            (cond
              ((= typ "INSERT")
               (setq cBlk (tc:assoc-inc lay cBlk)))
              ((member typ '("LINE" "LWPOLYLINE" "POLYLINE" "ARC" "SPLINE" "CIRCLE" "ELLIPSE"))
               (if (setq l (tc:ent-length e))
                 (setq sumL (tc:assoc-add lay (* l fac) sumL)))
               (if (and (member typ '("LWPOLYLINE" "POLYLINE" "CIRCLE" "ELLIPSE"))
                        (setq a (tc:ent-area e)))
                 (setq sumA (tc:assoc-add lay (* a fac fac) sumA))))
              ((member typ '("HATCH" "REGION"))
               (if (setq a (tc:ent-area e))
                 (setq sumA (tc:assoc-add lay (* a fac fac) sumA))))))
          (setq lays (vl-sort lays '(lambda (x y) (< (strcase x) (strcase y))))
                lines (list (strcat "Satuan: " (tc:unit-name uIdx) "  |  Layer terdeteksi: " (itoa (length lays)))
                            "----------------------------------------------------------------")
                rows nil)
          (foreach lay lays
            (setq l (cond ((cdr (assoc lay sumL))) (0.0))
                  a (cond ((cdr (assoc lay sumA))) (0.0))
                  rows (append rows
                         (list (list lay
                                     (itoa (cond ((cdr (assoc lay cObj))) (0)))
                                     (itoa (cond ((cdr (assoc lay cBlk))) (0)))
                                     (tc:fmt l 2)
                                     (tc:fmt a 2))))
                  lines (append lines
                          (list (strcat lay " | Obj:" (itoa (cond ((cdr (assoc lay cObj))) (0)))
                                        " | Blk:" (itoa (cond ((cdr (assoc lay cBlk))) (0)))
                                        " | L:" (tc:fmt l 2) "m | A:" (tc:fmt a 2) "m2")))))
          (tc:show-report
            "QS - Rekap Layer BOQ Lengkap"
            lines
            '("Layer" "Objek" "Blok" "Panjang (m)" "Luas (m2)")
            rows
            "QS_Rekap_Layer")))))
  (princ))

;;; ---------- 5. Kalkulator Beton, Besi & Bekisting (Auto-Standar)
(defun tc:conc-suggest (L W fmode / hRec rRec)
  (cond
    ;; 0: Balok (tinggi ~ L/12, min 0.25m, step 5cm)
    ((= fmode 0)
     (setq hRec (max 0.25 (* 0.05 (tc:ceil (* (/ L 12.0) 20.0))))
           rRec 150.0))
    ;; 1: Kolom (L = tinggi kolom atau W = lebar, default H = max(W, 0.30))
    ((= fmode 1)
     (setq hRec (max 0.25 W)
           rRec 180.0))
    ;; 2: Pelat Lantai (tebal ~ min(P,L)/33, min 0.12m, step 1cm)
    ((= fmode 2)
     (setq hRec (max 0.12 (* 0.01 (tc:ceil (* (/ (min L W) 33.0) 100.0))))
           rRec 110.0))
    ;; 3: Pondasi Telapak (tebal ~ max(P,L)/4, min 0.25m, step 5cm)
    ((= fmode 3)
     (setq hRec (max 0.25 (* 0.05 (tc:ceil (* (/ (max L W) 4.0) 20.0))))
           rRec 90.0))
    ;; 4: Sloof (tinggi ~ L/15, min 0.25m, step 5cm)
    (t
     (setq hRec (max 0.25 (* 0.05 (tc:ceil (* (/ L 15.0) 20.0))))
           rRec 135.0)))
  (list hRec rRec))

(defun c:TC_QSCONC ( / *error* L W H qty mIdx rKg waste formMode sug
                       volNet volGross mix cemKg sandM3 gravM3 waterL
                       zak50 zak40 steelKg bar12 formM2 plySheets
                       mutuName lines rows fn id act mixes)
  (defun *error* (msg)
    (if (not (wcmatch (strcase (if msg msg "")) "*CANCEL*,*QUIT*,*EXIT*"))
      (princ (strcat "\nTC_QSCONC error: " msg)))
    (princ))

  ;; Tabel SNI proporsi material per 1 m3 beton: (nama semen_kg pasir_m3 split_m3 air_L)
  (setq mixes
    '(("K-175 (fc' ~14.5 MPa)" 326.0 0.543 0.762 215.0)
      ("K-225 (fc' ~18.7 MPa)" 371.0 0.499 0.776 215.0)
      ("K-250 (fc' ~20.8 MPa)" 384.0 0.494 0.770 215.0)
      ("K-300 (fc' ~24.9 MPa)" 413.0 0.486 0.756 215.0)
      ("K-350 (fc' ~29.1 MPa)" 448.0 0.476 0.742 215.0)
      ("K-400 (fc' ~33.2 MPa)" 485.0 0.460 0.728 215.0)))

  (setq L 4.0 W 0.30 formMode 0
        sug (tc:conc-suggest L W formMode)
        H (car sug) rKg (cadr sug)
        qty 1.0 mIdx 2 waste 5.0)
  (setq fn
    (tc:dcl-write
      '("tc_qsconc : dialog { label = \"[THOMAS-CAD QS] Kalkulator Beton (Auto-Standar & Custom)\";"
        " : boxed_column { label = \"1. Input Utama (P x L + Tipe + Mutu)\";"
        "  : popup_list { key = \"fmode\"; label = \"Tipe Elemen\"; }"
        "  : popup_list { key = \"mix\"; label = \"Mutu Beton SNI\"; }"
        "  : edit_box { key = \"L\"; label = \"Panjang / Bentang P (m)\"; edit_width = 12; }"
        "  : edit_box { key = \"W\"; label = \"Lebar L (m)\"; edit_width = 12; }"
        "  : edit_box { key = \"qty\"; label = \"Jumlah Elemen\"; edit_width = 12; } }"
        " : boxed_column { label = \"2. Rekomendasi Standar Otomatis (Bisa Di-Custom)\";"
        "  : text { key = \"reclbl\"; width = 46; }"
        "  : edit_box { key = \"H\"; label = \"Tinggi / Tebal T (m)\"; edit_width = 12; }"
        "  : edit_box { key = \"rkg\"; label = \"Rasio Pembesian (kg/m3)\"; edit_width = 12; }"
        "  : edit_box { key = \"waste\"; label = \"Faktor Waste (%)\"; edit_width = 12; }"
        "  : button { key = \"rec\"; label = \"Reset ke Rekomendasi Standar\"; } }"
        " ok_cancel; }")))
  (setq id (load_dialog fn))

  (defun tc:conc-sync ( / lv wv fm sg)
    (setq lv (max 0.1 (tc:num (get_tile "L") 4.0))
          wv (max 0.1 (tc:num (get_tile "W") 0.3))
          fm (atoi (get_tile "fmode"))
          sg (tc:conc-suggest lv wv fm))
    (set_tile "H" (tc:fmt (car sg) 2))
    (set_tile "rkg" (tc:fmt (cadr sg) 1))
    (set_tile "reclbl"
      (strcat "Standar otomatis: T=" (tc:fmt (car sg) 2) " m | Besi=" (tc:fmt (cadr sg) 0) " kg/m3")))

  (if (and (> id 0) (new_dialog "tc_qsconc" id))
    (progn
      (tc:dcl-fill "mix" (mapcar 'car mixes))
      (tc:dcl-fill "fmode" '("Balok (T ~ P/12)" "Kolom (T = L, 4 sisi)" "Pelat Lantai (T ~ min/33)" "Pondasi Telapak" "Sloof (T ~ P/15)"))
      (set_tile "L" (tc:fmt L 2)) (set_tile "W" (tc:fmt W 2)) (set_tile "H" (tc:fmt H 2))
      (set_tile "qty" (tc:fmt qty 0)) (set_tile "mix" (itoa mIdx))
      (set_tile "rkg" (tc:fmt rKg 1)) (set_tile "waste" (tc:fmt waste 1))
      (set_tile "fmode" (itoa formMode))
      (tc:conc-sync)
      (action_tile "L"     "(tc:conc-sync)")
      (action_tile "W"     "(tc:conc-sync)")
      (action_tile "fmode" "(tc:conc-sync)")
      (action_tile "rec"   "(tc:conc-sync)")
      (action_tile "accept"
        "(setq L (max 0.01 (tc:num (get_tile \"L\") 1.0)) W (max 0.01 (tc:num (get_tile \"W\") 0.3)) H (max 0.01 (tc:num (get_tile \"H\") 0.12)) qty (max 1.0 (tc:num (get_tile \"qty\") 1.0)) mIdx (atoi (get_tile \"mix\")) rKg (max 0.0 (tc:num (get_tile \"rkg\") 0.0)) waste (max 0.0 (tc:num (get_tile \"waste\") 0.0)) formMode (atoi (get_tile \"fmode\")))(done_dialog 1)")
      (action_tile "cancel" "(done_dialog 0)")
      (setq act (start_dialog))))
  (tc:dcl-cleanup id fn)

  (if (= act 1)
    (progn
      (setq mix (nth mIdx mixes)
            mutuName (car mix)
            volNet (* L W H qty)
            volGross (* volNet (+ 1.0 (/ waste 100.0)))
            cemKg (* volGross (nth 1 mix))
            zak50 (tc:ceil (/ cemKg 50.0))
            zak40 (tc:ceil (/ cemKg 40.0))
            sandM3 (* volGross (nth 2 mix))
            gravM3 (* volGross (nth 3 mix))
            waterL (* volGross (nth 4 mix))
            steelKg (* volGross rKg)
            ;; estimasi ekuivalen batang D13 (1.042 kg/m x 12 m = 12.50 kg/btg)
            bar12 (tc:ceil (/ steelKg 12.50))
            formM2 (* qty
                     (cond
                       ((= formMode 0) (* L (+ W (* 2.0 H))))       ; balok
                       ((= formMode 1) (* 2.0 (+ W H) L))           ; kolom (L=tinggi)
                       ((= formMode 2) (* L W))                     ; pelat
                       (t (* 2.0 (+ L W) H))))                      ; pondasi / sloof
            plySheets (tc:ceil (/ (* formM2 1.1) 2.9768)))          ; 1.22x2.44m = 2.9768 m2
      (setq lines
        (list (strcat "Mutu Beton : " mutuName "  |  Waste: " (tc:fmt waste 1) "%")
              (strcat "Dimensi    : " (tc:fmt L 2) " x " (tc:fmt W 2) " x " (tc:fmt H 2) " m  (" (tc:fmt qty 0) " unit)")
              "----------------------------------------------------------------"
              (strcat "Volume Beton Bersih   : " (tc:fmt volNet 3) " m3")
              (strcat "Volume Beton + Waste  : " (tc:fmt volGross 3) " m3")
              (strcat "Semen Portland        : " (tc:fmt cemKg 1) " kg  (" (itoa zak50) " zak @50kg / " (itoa zak40) " zak @40kg)")
              (strcat "Pasir Beton           : " (tc:fmt sandM3 3) " m3")
              (strcat "Split / Koral         : " (tc:fmt gravM3 3) " m3")
              (strcat "Air Kerja             : " (tc:fmt waterL 0) " liter")
              (strcat "Besi Tulangan         : " (tc:fmt steelKg 1) " kg  (~" (itoa bar12) " btg D13-12m)")
              (strcat "Luas Bekisting        : " (tc:fmt formM2 2) " m2  (~" (itoa plySheets) " lbr plywood 122x244)")))
      (setq rows
        (list (list "Volume Beton Bersih" (tc:fmt volNet 3) "m3")
              (list "Volume Beton + Waste" (tc:fmt volGross 3) "m3")
              (list (strcat "Semen (" mutuName ")") (tc:fmt cemKg 1) "kg")
              (list "Semen (Zak 50 kg)" (itoa zak50) "zak")
              (list "Semen (Zak 40 kg)" (itoa zak40) "zak")
              (list "Pasir Beton" (tc:fmt sandM3 3) "m3")
              (list "Split / Koral" (tc:fmt gravM3 3) "m3")
              (list "Air Kerja" (tc:fmt waterL 0) "liter")
              (list "Besi Tulangan" (tc:fmt steelKg 1) "kg")
              (list "Ekuivalen Besi D13 (12m)" (itoa bar12) "btg")
              (list "Luas Bekisting" (tc:fmt formM2 2) "m2")
              (list "Plywood 1.22x2.44m (+10%)" (itoa plySheets) "lbr")))
      (tc:show-report
        "QS - Beton, Besi & Bekisting"
        lines
        '("Uraian Material" "Volume" "Satuan")
        rows
        "QS_Beton_Besi_Bekisting")))
  (princ))

;;; ---------- 6. Hitung Galian & Timbunan Cut/Fill ---------------
(defun c:TC_QSEARTH ( / *error* A1 A2 dist sIdx truckM3 soils s
                        volBank volLoose volComp trips lines rows fn id act)
  (defun *error* (msg)
    (if (not (wcmatch (strcase (if msg msg "")) "*CANCEL*,*QUIT*,*EXIT*"))
      (princ (strcat "\nTC_QSEARTH error: " msg)))
    (princ))

  ;; (nama swell_factor compaction_factor)
  (setq soils
    '(("Tanah Biasa / Lempung (Swell 25%, Padat 90%)" 1.25 0.90)
      ("Pasir / Kerikil (Swell 15%, Padat 95%)" 1.15 0.95)
      ("Tanah Keras / Cadas (Swell 35%, Padat 85%)" 1.35 0.85)
      ("Batu Pecah / Blasting (Swell 50%, Padat 110%)" 1.50 1.10)))

  (setq A1 12.0 A2 16.5 dist 25.0 sIdx 0 truckM3 6.0)
  (setq fn
    (tc:dcl-write
      '("tc_qsearth : dialog { label = \"[THOMAS-CAD QS] Galian & Timbunan (Cut/Fill)\";"
        " : edit_box { key = \"a1\"; label = \"Luas Penampang A1 (m2)\"; edit_width = 12; }"
        " : edit_box { key = \"a2\"; label = \"Luas Penampang A2 (m2)\"; edit_width = 12; }"
        " : edit_box { key = \"dist\"; label = \"Jarak / Panjang L (m)\"; edit_width = 12; }"
        " : popup_list { key = \"soil\"; label = \"Jenis Tanah\"; }"
        " : edit_box { key = \"trk\"; label = \"Kapasitas Dump Truck (m3)\"; edit_width = 12; }"
        " ok_cancel; }")))
  (setq id (load_dialog fn))
  (if (and (> id 0) (new_dialog "tc_qsearth" id))
    (progn
      (tc:dcl-fill "soil" (mapcar 'car soils))
      (set_tile "a1" (tc:fmt A1 2)) (set_tile "a2" (tc:fmt A2 2))
      (set_tile "dist" (tc:fmt dist 2)) (set_tile "soil" (itoa sIdx))
      (set_tile "trk" (tc:fmt truckM3 1))
      (action_tile "accept"
        "(setq A1 (max 0.0 (tc:num (get_tile \"a1\") 0.0)) A2 (max 0.0 (tc:num (get_tile \"a2\") 0.0)) dist (max 0.01 (tc:num (get_tile \"dist\") 1.0)) sIdx (atoi (get_tile \"soil\")) truckM3 (max 0.5 (tc:num (get_tile \"trk\") 6.0)))(done_dialog 1)")
      (action_tile "cancel" "(done_dialog 0)")
      (setq act (start_dialog))))
  (tc:dcl-cleanup id fn)

  (if (= act 1)
    (progn
      (setq s (nth sIdx soils)
            volBank (* (/ (+ A1 A2) 2.0) dist)
            volLoose (* volBank (nth 1 s))
            volComp (* volBank (nth 2 s))
            trips (tc:ceil (/ volLoose truckM3)))
      (setq lines
        (list (strcat "Jenis Tanah: " (car s))
              (strcat "Metode Average End Area: ((" (tc:fmt A1 2) " + " (tc:fmt A2 2) ") / 2) x " (tc:fmt dist 2) " m")
              "----------------------------------------------------------------"
              (strcat "Volume Galian Asli (Bank)   : " (tc:fmt volBank 2) " m3")
              (strcat "Volume Gembur / Angkut      : " (tc:fmt volLoose 2) " m3  (x" (tc:fmt (nth 1 s) 2) ")")
              (strcat "Volume Timbunan Padat       : " (tc:fmt volComp 2) " m3  (x" (tc:fmt (nth 2 s) 2) ")")
              (strcat "Estimasi Ritase Dump Truck  : " (itoa trips) " rit  (@" (tc:fmt truckM3 1) " m3/rit)")))
      (setq rows
        (list (list "Volume Galian (Bank)" (tc:fmt volBank 2) "m3")
              (list "Volume Angkut (Loose)" (tc:fmt volLoose 2) "m3")
              (list "Volume Padat (Compacted)" (tc:fmt volComp 2) "m3")
              (list "Ritase Dump Truck" (itoa trips) "rit")))
      (tc:show-report
        "QS - Galian & Timbunan Cut/Fill"
        lines
        '("Uraian Pekerjaan" "Volume" "Satuan")
        rows
        "QS_CutFill")))
  (princ))

;;; ---------- 7. Nomor Urut & Bubble Tag -------------------------
(defun c:TC_QSNUM ( / *error* pre startN rad th n pt lbl fn id act)
  (defun *error* (msg)
    (if (not (wcmatch (strcase (if msg msg "")) "*CANCEL*,*QUIT*,*EXIT*"))
      (princ (strcat "\nTC_QSNUM error: " msg)))
    (princ))

  (setq pre "NO-" startN 1 th (tc:text-height-default) rad (* th 1.4))
  (setq fn
    (tc:dcl-write
      '("tc_qsnum : dialog { label = \"[THOMAS-CAD QS] Nomor Urut & Bubble Tag\";"
        " : edit_box { key = \"pre\"; label = \"Prefix\"; edit_width = 14; }"
        " : edit_box { key = \"start\"; label = \"Nomor Awal\"; edit_width = 10; }"
        " : edit_box { key = \"th\"; label = \"Tinggi Teks\"; edit_width = 10; }"
        " : edit_box { key = \"rad\"; label = \"Radius Bubble (0=tanpa)\"; edit_width = 10; }"
        " ok_cancel; }")))
  (setq id (load_dialog fn))
  (if (and (> id 0) (new_dialog "tc_qsnum" id))
    (progn
      (set_tile "pre" pre) (set_tile "start" (itoa startN))
      (set_tile "th" (tc:fmt th 2)) (set_tile "rad" (tc:fmt rad 2))
      (action_tile "accept"
        "(setq pre (get_tile \"pre\") startN (tc:int (get_tile \"start\") 1) th (max 0.1 (tc:num (get_tile \"th\") 250.0)) rad (max 0.0 (tc:num (get_tile \"rad\") 0.0)))(done_dialog 1)")
      (action_tile "cancel" "(done_dialog 0)")
      (setq act (start_dialog))))
  (tc:dcl-cleanup id fn)

  (if (= act 1)
    (progn
      (tc:ensure-layer "TCAD_QS_TAG" 3)
      (setq n startN)
      (while (setq pt (getpoint (strcat "\nKlik lokasi tag [" pre (itoa n) "] (Enter selesai): ")))
        (setq lbl (strcat pre (itoa n)))
        (if (> rad 0.0) (tc:add-circle pt rad "TCAD_QS_TAG"))
        (tc:add-text pt lbl th "MC" "TCAD_QS_TAG")
        (setq n (1+ n)))
      (princ (strcat "\n[THOMAS-CAD] " (itoa (- n startN)) " tag dibuat."))))
  (princ))

(princ)
