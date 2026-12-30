;;; ---------------------------------------------------------------
;;; TCAD_STR.lsp - Engineer Struktur Suite untuk THOMAS-CAD v2.0
;;; Standar   : SNI 2847:2019 (Beton), SNI 1729 (Baja)
;;; Commands  : TC_STBEAM, TC_STCOL, TC_STSLAB, TC_STFOOT,
;;;             TC_STSTEEL, TC_STGRID
;;; Compatible: AutoCAD 2018-2026 (Windows)
;;; ---------------------------------------------------------------
(vl-load-com)

;;; ---------- 1. Kalkulator Balok Beton SNI 2847:2019 ------------
(defun c:TC_STBEAM ( / *error* b h cov fc fy mu vu dbIdx dsIdx doDraw
                       dbs dss db ds d beta1 rn disc rho rhoMin rhoMax
                       asReq asMin areaBar nBar asProv aBlock phiMn statusM
                       vc phiVc vsReq sReq sMax sUse statusV
                       lines rows fn id act pt i x0 y0 sp)
  (defun *error* (msg)
    (if (not (wcmatch (strcase (if msg msg "")) "*CANCEL*,*QUIT*,*EXIT*"))
      (princ (strcat "\nTC_STBEAM error: " msg)))
    (princ))

  (setq dbs '(13.0 16.0 19.0 22.0 25.0)
        dss '(8.0 10.0 12.0)
        b 300.0 h 500.0 cov 40.0 fc 25.0 fy 420.0 mu 140.0 vu 95.0
        dbIdx 2 dsIdx 1 doDraw "1")
  (setq fn
    (tc:dcl-write
      '("tc_stbeam : dialog { label = \"[THOMAS-CAD STR] Balok Beton SNI 2847:2019\";"
        " : image { key = \"prev\"; width = 42; height = 6; fixed_height = true; color = 250; }"
        " : row {"
        "  : boxed_column { label = \"Geometri & Material\";"
        "   : edit_box { key = \"b\"; label = \"Lebar b (mm)\"; edit_width = 10; }"
        "   : edit_box { key = \"h\"; label = \"Tinggi h (mm)\"; edit_width = 10; }"
        "   : edit_box { key = \"cov\"; label = \"Selimut (mm)\"; edit_width = 10; }"
        "   : edit_box { key = \"fc\"; label = \"fc' Beton (MPa)\"; edit_width = 10; }"
        "   : edit_box { key = \"fy\"; label = \"fy Baja (MPa)\"; edit_width = 10; } }"
        "  : boxed_column { label = \"Gaya Dalam & Tulangan\";"
        "   : edit_box { key = \"mu\"; label = \"Mu Desain (kNm)\"; edit_width = 10; }"
        "   : edit_box { key = \"vu\"; label = \"Vu Desain (kN)\"; edit_width = 10; }"
        "   : popup_list { key = \"db\"; label = \"Tul. Utama\"; }"
        "   : popup_list { key = \"ds\"; label = \"Sengkang\"; }"
        "   : toggle { key = \"draw\"; label = \"Gambar penampang balok\"; } } }"
        " ok_cancel; }")))
  (setq id (load_dialog fn))
  (if (and (> id 0) (new_dialog "tc_stbeam" id))
    (progn
      (tc:dcl-fill "db" '("D13" "D16" "D19" "D22" "D25"))
      (tc:dcl-fill "ds" '("D8" "D10" "D12"))
      (tc:preview-beam "prev")
      (set_tile "b" (tc:fmt b 0)) (set_tile "h" (tc:fmt h 0))
      (set_tile "cov" (tc:fmt cov 0)) (set_tile "fc" (tc:fmt fc 1))
      (set_tile "fy" (tc:fmt fy 0)) (set_tile "mu" (tc:fmt mu 1))
      (set_tile "vu" (tc:fmt vu 1)) (set_tile "db" (itoa dbIdx))
      (set_tile "ds" (itoa dsIdx)) (set_tile "draw" doDraw)
      (action_tile "accept"
        "(setq b (max 100.0 (tc:num (get_tile \"b\") 300.0)) h (max 150.0 (tc:num (get_tile \"h\") 500.0)) cov (max 20.0 (tc:num (get_tile \"cov\") 40.0)) fc (max 15.0 (tc:num (get_tile \"fc\") 25.0)) fy (max 240.0 (tc:num (get_tile \"fy\") 420.0)) mu (max 0.1 (tc:num (get_tile \"mu\") 100.0)) vu (max 0.0 (tc:num (get_tile \"vu\") 0.0)) dbIdx (atoi (get_tile \"db\")) dsIdx (atoi (get_tile \"ds\")) doDraw (get_tile \"draw\"))(done_dialog 1)")
      (action_tile "cancel" "(done_dialog 0)")
      (setq act (start_dialog))))
  (tc:dcl-cleanup id fn)

  (if (= act 1)
    (progn
      (setq db (nth dbIdx dbs)
            ds (nth dsIdx dss)
            d (- h cov ds (/ db 2.0))
            beta1 (tc:clamp (- 0.85 (* 0.05 (/ (- fc 28.0) 7.0))) 0.65 0.85)
            ;; lentur (phi = 0.90)
            rn (/ (* mu 1e6) (* 0.90 b d d))
            disc (- 1.0 (/ (* 2.0 rn) (* 0.85 fc)))
            rhoMin (max (/ (* 0.25 (sqrt fc)) fy) (/ 1.4 fy))
            rhoMax (* 0.85 beta1 (/ fc fy) (/ 0.003 (+ 0.003 0.005))))
      (if (<= disc 0.0)
        (setq rho (* rhoMax 1.5) statusM "DIMENSI TERLALU KECIL (Over-reinforced / tekan!)")
        (progn
          (setq rho (* (/ (* 0.85 fc) fy) (- 1.0 (sqrt disc))))
          (if (> rho rhoMax)
            (setq statusM "MELEBIHI rho_max -> PERBESAR PENAMPANG!")
            (setq statusM "AMAN (Terkontrol Tarik)"))))
      (setq asReq (* (max rho rhoMin) b d)
            asMin (* rhoMin b d)
            areaBar (* 0.25 (tc:pi) db db)
            nBar (max 2 (tc:ceil (/ asReq areaBar)))
            asProv (* nBar areaBar)
            aBlock (/ (* asProv fy) (* 0.85 fc b))
            phiMn (/ (* 0.90 asProv fy (- d (/ aBlock 2.0))) 1e6)
            ;; geser (phi = 0.75)
            vc (/ (* 0.17 (sqrt fc) b d) 1000.0)
            phiVc (* 0.75 vc)
            vsReq (if (> vu phiVc) (/ (- vu phiVc) 0.75) 0.0)
            sMax (min (/ d 2.0) 300.0))
      (if (> vsReq 0.0)
        (setq sReq (/ (* 2.0 0.25 (tc:pi) ds ds fy d) (* vsReq 1000.0))
              sUse (* 25.0 (fix (/ (min sReq sMax) 25.0)))
              sUse (max 50.0 sUse)
              statusV (if (> vsReq (/ (* 0.66 (sqrt fc) b d) 1000.0))
                        "Vs > Vs,max -> PERBESAR DIMENSI!"
                        "PERLU SENGKANG DESAIN"))
        (setq sUse (* 25.0 (fix (/ sMax 25.0)))
              statusV "Cukup Sengkang Minimum"))
      (setq lines
        (list (strcat "Balok " (tc:fmt b 0) " x " (tc:fmt h 0) " mm  |  d = " (tc:fmt d 1) " mm  |  fc'=" (tc:fmt fc 1) " MPa, fy=" (tc:fmt fy 0) " MPa")
              "----------------------------------------------------------------"
              (strcat "KONTROL LENTUR : " statusM)
              (strcat "  rho perlu    : " (tc:fmt (* rho 100.0) 3) "%  (min " (tc:fmt (* rhoMin 100.0) 3) "%, max " (tc:fmt (* rhoMax 100.0) 3) "%)")
              (strcat "  As perlu     : " (tc:fmt asReq 1) " mm2  |  As min: " (tc:fmt asMin 1) " mm2")
              (strcat "  TULANGAN     : " (itoa nBar) " D" (tc:fmt db 0) "  (As pasang = " (tc:fmt asProv 1) " mm2)")
              (strcat "  Kapasitas    : phiMn = " (tc:fmt phiMn 2) " kNm  vs  Mu = " (tc:fmt mu 2) " kNm")
              "----------------------------------------------------------------"
              (strcat "KONTROL GESER  : " statusV)
              (strcat "  phiVc        : " (tc:fmt phiVc 2) " kN  |  Vs perlu: " (tc:fmt vsReq 2) " kN")
              (strcat "  SENGKANG     : 2 kaki D" (tc:fmt ds 0) " - " (tc:fmt sUse 0) " mm")))
      (setq rows
        (list (list "Dimensi b x h" (strcat (tc:fmt b 0) " x " (tc:fmt h 0)) "mm")
              (list "Tinggi efektif d" (tc:fmt d 1) "mm")
              (list "As perlu" (tc:fmt asReq 1) "mm2")
              (list "Tulangan Utama" (strcat (itoa nBar) " D" (tc:fmt db 0)) "pasang")
              (list "phiMn vs Mu" (strcat (tc:fmt phiMn 2) " / " (tc:fmt mu 2)) "kNm")
              (list "Status Lentur" statusM "-")
              (list "phiVc" (tc:fmt phiVc 2) "kN")
              (list "Sengkang (2 kaki)" (strcat "D" (tc:fmt ds 0) " - " (tc:fmt sUse 0)) "mm")
              (list "Status Geser" statusV "-")))
      (if (= doDraw "1")
        (if (setq pt (getpoint "\nKlik titik penempatan gambar penampang balok: "))
          (progn
            (tc:ensure-layer "TCAD_STR_BETON" 7)
            (tc:ensure-layer "TCAD_STR_BESI" 1)
            (tc:ensure-layer "TCAD_STR_TEXT" 2)
            (setq x0 (car pt) y0 (cadr pt))
            ;; Outline beton
            (tc:add-lwpoly (list (list x0 y0) (list (+ x0 b) y0) (list (+ x0 b) (+ y0 h)) (list x0 (+ y0 h))) t "TCAD_STR_BETON")
            ;; Sengkang
            (tc:add-lwpoly (list (list (+ x0 cov) (+ y0 cov))
                                 (list (- (+ x0 b) cov) (+ y0 cov))
                                 (list (- (+ x0 b) cov) (- (+ y0 h) cov))
                                 (list (+ x0 cov) (- (+ y0 h) cov))) t "TCAD_STR_BESI")
            ;; Tulangan tarik bawah
            (setq sp (if (> nBar 1) (/ (- b (* 2.0 (+ cov ds (/ db 2.0)))) (1- nBar)) 0.0)
                  i 0)
            (repeat nBar
              (tc:add-circle
                (list (+ x0 cov ds (/ db 2.0) (* i sp)) (+ y0 cov ds (/ db 2.0)))
                (/ db 2.0) "TCAD_STR_BESI")
              (setq i (1+ i)))
            ;; Tulangan atas (hanger 2 batang)
            (tc:add-circle (list (+ x0 cov ds (/ db 2.0)) (- (+ y0 h) cov ds (/ db 2.0))) (/ db 2.5) "TCAD_STR_BESI")
            (tc:add-circle (list (- (+ x0 b) cov ds (/ db 2.0)) (- (+ y0 h) cov ds (/ db 2.0))) (/ db 2.5) "TCAD_STR_BESI")
            ;; Label
            (tc:add-text (list (+ x0 (/ b 2.0)) (- y0 (* h 0.14)))
              (strcat "BALOK " (tc:fmt b 0) "x" (tc:fmt h 0) " | " (itoa nBar) "D" (tc:fmt db 0) " | Sgk D" (tc:fmt ds 0) "-" (tc:fmt sUse 0))
              (max 25.0 (* b 0.09)) "C" "TCAD_STR_TEXT"))))
      (tc:show-report "STR - Desain Balok Beton SNI" lines '("Parameter" "Hasil" "Satuan") rows "STR_Balok")))
  (princ))

;;; ---------- 2. Kalkulator Kolom Beton SNI 2847:2019 ------------
(defun c:TC_STCOL ( / *error* b h Lc fc fy pu dbIdx dsIdx doDraw
                      dbs dss db ds ag asMin asMax asReq rho status
                      areaBar nBar asProv phiPnMax sMax lines rows fn id act pt x0 y0)
  (defun *error* (msg)
    (if (not (wcmatch (strcase (if msg msg "")) "*CANCEL*,*QUIT*,*EXIT*"))
      (princ (strcat "\nTC_STCOL error: " msg)))
    (princ))

  (setq dbs '(13.0 16.0 19.0 22.0 25.0)
        dss '(8.0 10.0 12.0)
        b 400.0 h 400.0 Lc 4000.0 fc 25.0 fy 420.0 pu 1200.0 dbIdx 2 dsIdx 1 doDraw "1")
  (setq fn
    (tc:dcl-write
      '("tc_stcol : dialog { label = \"[THOMAS-CAD STR] Kolom Beton (Aksial SNI 2847)\";"
        " : image { key = \"prev\"; width = 34; height = 5; fixed_height = true; color = 250; }"
        " : edit_box { key = \"b\"; label = \"Lebar b (mm)\"; edit_width = 10; }"
        " : edit_box { key = \"h\"; label = \"Tebal h (mm)\"; edit_width = 10; }"
        " : edit_box { key = \"lc\"; label = \"Tinggi Kolom (mm)\"; edit_width = 10; }"
        " : edit_box { key = \"fc\"; label = \"fc' Beton (MPa)\"; edit_width = 10; }"
        " : edit_box { key = \"fy\"; label = \"fy Baja (MPa)\"; edit_width = 10; }"
        " : edit_box { key = \"pu\"; label = \"Beban Aksial Pu (kN)\"; edit_width = 10; }"
        " : popup_list { key = \"db\"; label = \"Tul. Utama\"; }"
        " : popup_list { key = \"ds\"; label = \"Sengkang\"; }"
        " : toggle { key = \"draw\"; label = \"Gambar penampang kolom\"; }"
        " ok_cancel; }")))
  (setq id (load_dialog fn))
  (if (and (> id 0) (new_dialog "tc_stcol" id))
    (progn
      (tc:dcl-fill "db" '("D13" "D16" "D19" "D22" "D25"))
      (tc:dcl-fill "ds" '("D8" "D10" "D12"))
      (tc:preview-col "prev")
      (set_tile "b" (tc:fmt b 0)) (set_tile "h" (tc:fmt h 0))
      (set_tile "lc" (tc:fmt Lc 0)) (set_tile "fc" (tc:fmt fc 1))
      (set_tile "fy" (tc:fmt fy 0)) (set_tile "pu" (tc:fmt pu 1))
      (set_tile "db" (itoa dbIdx)) (set_tile "ds" (itoa dsIdx)) (set_tile "draw" doDraw)
      (action_tile "accept"
        "(setq b (max 150.0 (tc:num (get_tile \"b\") 400.0)) h (max 150.0 (tc:num (get_tile \"h\") 400.0)) Lc (max 500.0 (tc:num (get_tile \"lc\") 4000.0)) fc (max 15.0 (tc:num (get_tile \"fc\") 25.0)) fy (max 240.0 (tc:num (get_tile \"fy\") 420.0)) pu (max 1.0 (tc:num (get_tile \"pu\") 1000.0)) dbIdx (atoi (get_tile \"db\")) dsIdx (atoi (get_tile \"ds\")) doDraw (get_tile \"draw\"))(done_dialog 1)")
      (action_tile "cancel" "(done_dialog 0)")
      (setq act (start_dialog))))
  (tc:dcl-cleanup id fn)

  (if (= act 1)
    (progn
      (setq db (nth dbIdx dbs)
            ds (nth dsIdx dss)
            ag (* b h)
            asMin (* 0.01 ag)
            asMax (* 0.08 ag)
            ;; phiPn,max = 0.80 * 0.65 * [0.85*fc*(Ag-Ast) + fy*Ast]
            asReq (/ (- (/ (* pu 1000.0) (* 0.80 0.65)) (* 0.85 fc ag)) (- fy (* 0.85 fc)))
            asReq (max asMin asReq)
            areaBar (* 0.25 (tc:pi) db db)
            nBar (max 4 (* 2 (tc:ceil (/ (tc:ceil (/ asReq areaBar)) 2.0))))
            asProv (* nBar areaBar)
            rho (/ asProv ag)
            phiPnMax (/ (* 0.80 0.65 (+ (* 0.85 fc (- ag asProv)) (* fy asProv))) 1000.0)
            sMax (* 25.0 (fix (/ (min (* 16.0 db) (* 48.0 ds) (min b h)) 25.0)))
            status (cond
                     ((> rho 0.08) "PERBESAR KOLOM (rho > 8%)!")
                     ((< phiPnMax pu) "TIDAK KUAT (phiPn < Pu)!")
                     (t "AMAN (1% <= rho <= 8%)")))
      (setq lines
        (list (strcat "Kolom " (tc:fmt b 0) " x " (tc:fmt h 0) " mm  |  Ag = " (tc:fmt ag 0) " mm2  |  Pu = " (tc:fmt pu 1) " kN")
              "----------------------------------------------------------------"
              (strcat "STATUS         : " status)
              (strcat "As perlu       : " (tc:fmt asReq 1) " mm2  (min 1% = " (tc:fmt asMin 0) ", max 8% = " (tc:fmt asMax 0) ")")
              (strcat "TULANGAN       : " (itoa nBar) " D" (tc:fmt db 0) "  (As = " (tc:fmt asProv 1) " mm2, rho = " (tc:fmt (* rho 100.0) 2) "%)")
              (strcat "phiPn,max      : " (tc:fmt phiPnMax 1) " kN  (DCR = " (tc:fmt (/ pu phiPnMax) 2) ")")
              (strcat "SENGKANG       : D" (tc:fmt ds 0) " - " (tc:fmt sMax 0) " mm  (tumpuan: " (tc:fmt (max 75.0 (/ sMax 2.0)) 0) " mm)")))
      (setq rows
        (list (list "Dimensi Kolom" (strcat (tc:fmt b 0) " x " (tc:fmt h 0)) "mm")
              (list "Tulangan Utama" (strcat (itoa nBar) " D" (tc:fmt db 0)) "btg")
              (list "Rasio Baja (rho)" (tc:fmt (* rho 100.0) 2) "%")
              (list "phiPn,max vs Pu" (strcat (tc:fmt phiPnMax 1) " / " (tc:fmt pu 1)) "kN")
              (list "Sengkang Lapangan" (strcat "D" (tc:fmt ds 0) " - " (tc:fmt sMax 0)) "mm")
              (list "Status" status "-")))
      (if (= doDraw "1")
        (if (setq pt (getpoint "\nKlik titik penempatan penampang kolom: "))
          (progn
            (tc:ensure-layer "TCAD_STR_BETON" 7)
            (tc:ensure-layer "TCAD_STR_BESI" 1)
            (tc:ensure-layer "TCAD_STR_TEXT" 2)
            (setq x0 (car pt) y0 (cadr pt))
            (tc:add-lwpoly (list (list x0 y0) (list (+ x0 b) y0) (list (+ x0 b) (+ y0 h)) (list x0 (+ y0 h))) t "TCAD_STR_BETON")
            (tc:add-lwpoly (list (list (+ x0 40) (+ y0 40)) (list (- (+ x0 b) 40) (+ y0 40))
                                 (list (- (+ x0 b) 40) (- (+ y0 h) 40)) (list (+ x0 40) (- (+ y0 h) 40))) t "TCAD_STR_BESI")
            (foreach p (list (list (+ x0 55) (+ y0 55)) (list (- (+ x0 b) 55) (+ y0 55))
                             (list (- (+ x0 b) 55) (- (+ y0 h) 55)) (list (+ x0 55) (- (+ y0 h) 55)))
              (tc:add-circle p (/ db 2.0) "TCAD_STR_BESI"))
            (tc:add-text (list (+ x0 (/ b 2.0)) (- y0 (* h 0.14)))
              (strcat "KOLOM " (tc:fmt b 0) "x" (tc:fmt h 0) " | " (itoa nBar) "D" (tc:fmt db 0) " | Sgk D" (tc:fmt ds 0) "-" (tc:fmt sMax 0))
              (max 25.0 (* b 0.08)) "C" "TCAD_STR_TEXT"))))
      (tc:show-report "STR - Desain Kolom Beton SNI" lines '("Parameter" "Hasil" "Satuan") rows "STR_Kolom")))
  (princ))

;;; ---------- 3. Kalkulator Pelat Lantai SNI ---------------------
(defun c:TC_STSLAB ( / *error* Lx Ly h fc fy sdL ll dbIdx
                       dbs db ratio tipe qu d hMin coef mu asMin asReq
                       aBar spc volC lines rows fn id act)
  (defun *error* (msg)
    (if (not (wcmatch (strcase (if msg msg "")) "*CANCEL*,*QUIT*,*EXIT*"))
      (princ (strcat "\nTC_STSLAB error: " msg)))
    (princ))

  (setq dbs '(8.0 10.0 12.0 13.0)
        Lx 4.0 Ly 5.0 h 120.0 fc 25.0 fy 420.0 sdL 1.2 ll 2.5 dbIdx 1)
  (setq fn
    (tc:dcl-write
      '("tc_stslab : dialog { label = \"[THOMAS-CAD STR] Pelat Lantai Beton SNI\";"
        " : edit_box { key = \"lx\"; label = \"Bentang Pendek Lx (m)\"; edit_width = 10; }"
        " : edit_box { key = \"ly\"; label = \"Bentang Panjang Ly (m)\"; edit_width = 10; }"
        " : edit_box { key = \"h\"; label = \"Tebal Pelat h (mm)\"; edit_width = 10; }"
        " : edit_box { key = \"fc\"; label = \"fc' Beton (MPa)\"; edit_width = 10; }"
        " : edit_box { key = \"fy\"; label = \"fy Baja (MPa)\"; edit_width = 10; }"
        " : edit_box { key = \"sdl\"; label = \"Beban Mati Tambahan (kN/m2)\"; edit_width = 10; }"
        " : edit_box { key = \"ll\"; label = \"Beban Hidup LL (kN/m2)\"; edit_width = 10; }"
        " : popup_list { key = \"db\"; label = \"Diameter Tulangan\"; }"
        " ok_cancel; }")))
  (setq id (load_dialog fn))
  (if (and (> id 0) (new_dialog "tc_stslab" id))
    (progn
      (tc:dcl-fill "db" '("D8" "D10" "D12" "D13"))
      (set_tile "lx" (tc:fmt Lx 2)) (set_tile "ly" (tc:fmt Ly 2))
      (set_tile "h" (tc:fmt h 0)) (set_tile "fc" (tc:fmt fc 1))
      (set_tile "fy" (tc:fmt fy 0)) (set_tile "sdl" (tc:fmt sdL 2))
      (set_tile "ll" (tc:fmt ll 2)) (set_tile "db" (itoa dbIdx))
      (action_tile "accept"
        "(setq Lx (max 0.5 (tc:num (get_tile \"lx\") 4.0)) Ly (max 0.5 (tc:num (get_tile \"ly\") 5.0)) h (max 75.0 (tc:num (get_tile \"h\") 120.0)) fc (max 15.0 (tc:num (get_tile \"fc\") 25.0)) fy (max 240.0 (tc:num (get_tile \"fy\") 420.0)) sdL (max 0.0 (tc:num (get_tile \"sdl\") 1.2)) ll (max 0.0 (tc:num (get_tile \"ll\") 2.5)) dbIdx (atoi (get_tile \"db\")))(done_dialog 1)")
      (action_tile "cancel" "(done_dialog 0)")
      (setq act (start_dialog))))
  (tc:dcl-cleanup id fn)

  (if (= act 1)
    (progn
      (if (> Lx Ly) (setq db Lx Lx Ly Ly db))
      (setq db (nth dbIdx dbs)
            ratio (/ Ly Lx)
            tipe (if (>= ratio 2.0) "Pelat 1 Arah" "Pelat 2 Arah")
            ;; berat sendiri beton = 24 kN/m3
            qu (+ (* 1.2 (+ (* (/ h 1000.0) 24.0) sdL)) (* 1.6 ll))
            d (- h 20.0 (/ db 2.0))
            hMin (if (>= ratio 2.0) (/ (* Lx 1000.0) 28.0) (/ (* Lx 1000.0) 33.0))
            coef (if (>= ratio 2.0) 0.125 0.055)
            mu (* coef qu Lx Lx) ; kNm/m
            asMin (if (>= fy 420.0) (* 0.0018 1000.0 h) (* 0.0020 1000.0 h))
            asReq (/ (* mu 1e6) (* 0.90 fy (* 0.90 d)))
            asReq (max asMin asReq)
            aBar (* 0.25 (tc:pi) db db)
            spc (min (* 2.0 h) 300.0 (/ (* aBar 1000.0) asReq))
            spc (max 75.0 (* 25.0 (fix (/ spc 25.0))))
            volC (* Lx Ly (/ h 1000.0)))
      (setq lines
        (list (strcat "Pelat " (tc:fmt Lx 2) " x " (tc:fmt Ly 2) " m  |  Ly/Lx = " (tc:fmt ratio 2) "  ->  " tipe)
              "----------------------------------------------------------------"
              (strcat "Beban Berfaktor qu : " (tc:fmt qu 2) " kN/m2  (BS + DL + LL)")
              (strcat "Tebal min (cek)    : " (tc:fmt hMin 0) " mm  vs  h = " (tc:fmt h 0) " mm  (" (if (>= h hMin) "OK" "TIPIS!") ")")
              (strcat "Momen Desain Mu    : " (tc:fmt mu 2) " kNm/m")
              (strcat "As perlu (per m)   : " (tc:fmt asReq 1) " mm2/m  (As min = " (tc:fmt asMin 1) ")")
              (strcat "TULANGAN UTAMA     : D" (tc:fmt db 0) " - " (tc:fmt spc 0) " mm")
              (strcat "Volume Beton Pelat : " (tc:fmt volC 2) " m3")))
      (setq rows
        (list (list "Tipe Pelat" tipe (strcat "Ly/Lx=" (tc:fmt ratio 2)))
              (list "Beban qu" (tc:fmt qu 2) "kN/m2")
              (list "Tebal Min vs Pakai" (strcat (tc:fmt hMin 0) " / " (tc:fmt h 0)) "mm")
              (list "Momen Mu" (tc:fmt mu 2) "kNm/m")
              (list "As perlu" (tc:fmt asReq 1) "mm2/m")
              (list "Tulangan Pasang" (strcat "D" (tc:fmt db 0) " - " (tc:fmt spc 0)) "mm")
              (list "Volume Beton" (tc:fmt volC 2) "m3")))
      (tc:show-report "STR - Desain Pelat Lantai SNI" lines '("Parameter" "Hasil" "Satuan") rows "STR_Pelat")))
  (princ))

;;; ---------- 4. Kalkulator Pondasi Telapak (Footing) ------------
(defun c:TC_STFOOT ( / *error* P qa colB colH fc fy dbIdx hFoot
                       dbs db aReq B qAct cant d mu asReq asMin aBar spc
                       bo vcPons vuPons statusP volC lines rows fn id act)
  (defun *error* (msg)
    (if (not (wcmatch (strcase (if msg msg "")) "*CANCEL*,*QUIT*,*EXIT*"))
      (princ (strcat "\nTC_STFOOT error: " msg)))
    (princ))

  (setq dbs '(13.0 16.0 19.0 22.0)
        P 650.0 qa 150.0 colB 0.40 colH 0.40 fc 25.0 fy 420.0 hFoot 0.45 dbIdx 1)
  (setq fn
    (tc:dcl-write
      '("tc_stfoot : dialog { label = \"[THOMAS-CAD STR] Pondasi Telapak (Footing)\";"
        " : edit_box { key = \"p\"; label = \"Beban Kerja Kolom P (kN)\"; edit_width = 10; }"
        " : edit_box { key = \"qa\"; label = \"Daya Dukung Tanah qa (kN/m2)\"; edit_width = 10; }"
        " : edit_box { key = \"cb\"; label = \"Lebar Kolom (m)\"; edit_width = 10; }"
        " : edit_box { key = \"hf\"; label = \"Tebal Pondasi h (m)\"; edit_width = 10; }"
        " : edit_box { key = \"fc\"; label = \"fc' Beton (MPa)\"; edit_width = 10; }"
        " : edit_box { key = \"fy\"; label = \"fy Baja (MPa)\"; edit_width = 10; }"
        " : popup_list { key = \"db\"; label = \"Tulangan\"; }"
        " ok_cancel; }")))
  (setq id (load_dialog fn))
  (if (and (> id 0) (new_dialog "tc_stfoot" id))
    (progn
      (tc:dcl-fill "db" '("D13" "D16" "D19" "D22"))
      (set_tile "p" (tc:fmt P 1)) (set_tile "qa" (tc:fmt qa 1))
      (set_tile "cb" (tc:fmt colB 2)) (set_tile "hf" (tc:fmt hFoot 2))
      (set_tile "fc" (tc:fmt fc 1)) (set_tile "fy" (tc:fmt fy 0))
      (set_tile "db" (itoa dbIdx))
      (action_tile "accept"
        "(setq P (max 10.0 (tc:num (get_tile \"p\") 650.0)) qa (max 20.0 (tc:num (get_tile \"qa\") 150.0)) colB (max 0.2 (tc:num (get_tile \"cb\") 0.4)) colH colB hFoot (max 0.25 (tc:num (get_tile \"hf\") 0.45)) fc (max 15.0 (tc:num (get_tile \"fc\") 25.0)) fy (max 240.0 (tc:num (get_tile \"fy\") 420.0)) dbIdx (atoi (get_tile \"db\")))(done_dialog 1)")
      (action_tile "cancel" "(done_dialog 0)")
      (setq act (start_dialog))))
  (tc:dcl-cleanup id fn)

  (if (= act 1)
    (progn
      (setq db (nth dbIdx dbs)
            ;; estimasi berat sendiri pondasi + tanah timbun ~10%
            aReq (/ (* P 1.10) qa)
            B (/ (tc:ceil (* (sqrt aReq) 10.0)) 10.0)
            qAct (/ (* P 1.10) (* B B))
            cant (/ (- B colB) 2.0)
            d (* (- hFoot 0.085) 1000.0) ; mm
            ;; momen ultimit per meter (Pu ~ 1.4*P)
            mu (* (* (/ (* 1.4 P) (* B B)) (* cant cant)) 0.5) ; kNm/m
            asMin (* 0.0018 1000.0 (* hFoot 1000.0))
            asReq (max asMin (/ (* mu 1e6) (* 0.90 fy (* 0.90 d))))
            aBar (* 0.25 (tc:pi) db db)
            spc (max 100.0 (min 250.0 (* 25.0 (fix (/ (/ (* aBar 1000.0) asReq) 25.0)))))
            ;; geser pons (phi = 0.75)
            bo (* 4.0 (+ (* colB 1000.0) d))
            vcPons (/ (* 0.75 0.33 (sqrt fc) bo d) 1000.0)
            vuPons (* (* 1.4 P) (- 1.0 (/ (tc:pow (+ colB (/ d 1000.0)) 2.0) (* B B))))
            statusP (if (>= vcPons vuPons) "AMAN (Geser Pons OK)" "PERTEBAL PONDASI!")
            volC (* B B hFoot))
      (setq lines
        (list (strcat "Pondasi Telapak " (tc:fmt B 2) " x " (tc:fmt B 2) " x " (tc:fmt hFoot 2) " m")
              "----------------------------------------------------------------"
              (strcat "Luas perlu      : " (tc:fmt aReq 2) " m2  |  Pakai: " (tc:fmt (* B B) 2) " m2")
              (strcat "Tegangan tanah  : " (tc:fmt qAct 1) " kN/m2  (<= qa = " (tc:fmt qa 1) " -> OK)")
              (strcat "Momen Desain Mu : " (tc:fmt mu 2) " kNm/m  |  As = " (tc:fmt asReq 1) " mm2/m")
              (strcat "TULANGAN (2 arah): D" (tc:fmt db 0) " - " (tc:fmt spc 0) " mm")
              (strcat "Geser Pons      : phiVc = " (tc:fmt vcPons 1) " kN vs Vu = " (tc:fmt vuPons 1) " kN -> " statusP)
              (strcat "Volume Beton    : " (tc:fmt volC 2) " m3")))
      (setq rows
        (list (list "Dimensi Footing" (strcat (tc:fmt B 2) " x " (tc:fmt B 2) " x " (tc:fmt hFoot 2)) "m")
              (list "Tegangan Tanah" (tc:fmt qAct 1) "kN/m2")
              (list "Tulangan (X & Y)" (strcat "D" (tc:fmt db 0) " - " (tc:fmt spc 0)) "mm")
              (list "Geser Pons (phiVc/Vu)" (strcat (tc:fmt vcPons 1) " / " (tc:fmt vuPons 1)) "kN")
              (list "Status Pons" statusP "-")
              (list "Volume Beton" (tc:fmt volC 2) "m3")))
      (tc:show-report "STR - Desain Pondasi Telapak" lines '("Parameter" "Hasil" "Satuan") rows "STR_Footing")))
  (princ))

;;; ---------- 5. Berat & Panjang Baja Profil + Rebar -------------
(defun c:TC_STSTEEL ( / *error* listP idx len qty p kgM kgUnit kgTot bars12 lines rows fn id act)
  (defun *error* (msg)
    (if (not (wcmatch (strcase (if msg msg "")) "*CANCEL*,*QUIT*,*EXIT*"))
      (princ (strcat "\nTC_STSTEEL error: " msg)))
    (princ))

  (setq listP
    '(("Rebar D8  (0.395 kg/m)" 0.395) ("Rebar D10 (0.617 kg/m)" 0.617)
      ("Rebar D12 (0.888 kg/m)" 0.888) ("Rebar D13 (1.042 kg/m)" 1.042)
      ("Rebar D16 (1.578 kg/m)" 1.578) ("Rebar D19 (2.226 kg/m)" 2.226)
      ("Rebar D22 (2.984 kg/m)" 2.984) ("Rebar D25 (3.853 kg/m)" 3.853)
      ("Rebar D32 (6.313 kg/m)" 6.313)
      ("WF 150x75x5x7 (14.0 kg/m)" 14.0) ("WF 200x100x5.5x8 (21.3 kg/m)" 21.3)
      ("WF 250x125x6x9 (29.6 kg/m)" 29.6) ("WF 300x150x6.5x9 (36.7 kg/m)" 36.7)
      ("WF 350x175x7x11 (49.6 kg/m)" 49.6) ("WF 400x200x8x13 (66.0 kg/m)" 66.0)
      ("H-Beam 150x150 (31.5 kg/m)" 31.5) ("H-Beam 200x200 (49.9 kg/m)" 49.9)
      ("H-Beam 250x250 (72.4 kg/m)" 72.4) ("H-Beam 300x300 (94.0 kg/m)" 94.0)
      ("UNP 100x50x5 (9.36 kg/m)" 9.36) ("UNP 150x75x6.5 (18.6 kg/m)" 18.6)
      ("Siku L50x50x5 (3.77 kg/m)" 3.77) ("Siku L75x75x6 (6.85 kg/m)" 6.85)
      ("Hollow 50x100x2.0 (4.52 kg/m)" 4.52) ("Hollow 40x40x1.6 (1.92 kg/m)" 1.92)))

  (setq idx 4 len 12.0 qty 10.0)
  (setq fn
    (tc:dcl-write
      '("tc_ststeel : dialog { label = \"[THOMAS-CAD STR] Berat Baja & Rebar SNI\";"
        " : popup_list { key = \"prof\"; label = \"Profil / Diameter\"; edit_width = 34; }"
        " : edit_box { key = \"len\"; label = \"Panjang per Batang (m)\"; edit_width = 10; }"
        " : edit_box { key = \"qty\"; label = \"Jumlah Batang\"; edit_width = 10; }"
        " ok_cancel; }")))
  (setq id (load_dialog fn))
  (if (and (> id 0) (new_dialog "tc_ststeel" id))
    (progn
      (tc:dcl-fill "prof" (mapcar 'car listP))
      (set_tile "prof" (itoa idx)) (set_tile "len" (tc:fmt len 2)) (set_tile "qty" (tc:fmt qty 0))
      (action_tile "accept"
        "(setq idx (atoi (get_tile \"prof\")) len (max 0.1 (tc:num (get_tile \"len\") 12.0)) qty (max 1.0 (tc:num (get_tile \"qty\") 1.0)))(done_dialog 1)")
      (action_tile "cancel" "(done_dialog 0)")
      (setq act (start_dialog))))
  (tc:dcl-cleanup id fn)

  (if (= act 1)
    (progn
      (setq p (nth idx listP)
            kgM (cadr p)
            kgUnit (* kgM len)
            kgTot (* kgUnit qty)
            bars12 (tc:ceil (/ (* len qty) 12.0)))
      (setq lines
        (list (strcat "Profil : " (car p))
              "----------------------------------------------------------------"
              (strcat "Berat per meter     : " (tc:fmt kgM 3) " kg/m")
              (strcat "Berat per batang    : " (tc:fmt kgUnit 2) " kg  (L = " (tc:fmt len 2) " m)")
              (strcat "Total Panjang       : " (tc:fmt (* len qty) 2) " m")
              (strcat "Total Berat         : " (tc:fmt kgTot 2) " kg  (" (tc:fmt (/ kgTot 1000.0) 3) " ton)")
              (strcat "Ekuivalen Btg 12 m  : " (itoa bars12) " batang")))
      (setq rows
        (list (list (car p) (tc:fmt (* len qty) 2) (tc:fmt kgTot 2) (tc:fmt (/ kgTot 1000.0) 3) (itoa bars12))))
      (tc:show-report "STR - Berat Baja & Rebar" lines '("Profil" "Total (m)" "Berat (kg)" "Ton" "Btg 12m") rows "STR_Baja")))
  (princ))

;;; ---------- 6. Generator Grid As Otomatis + Bubble -------------
(defun tc:parse-sp (str / i c w out v)
  (setq i 1 w "" out nil)
  (repeat (1+ (strlen str))
    (setq c (substr str i 1) i (1+ i))
    (if (member c '("" " " "," ";" "\t"))
      (progn
        (if (and (/= w "") (setq v (distof w 2)) (> v 0.0))
          (setq out (append out (list (float v)))))
        (setq w ""))
      (setq w (strcat w c))))
  out)

(defun c:TC_STGRID ( / *error* sxStr syStr uIdx rad th pt x0 y0 dxList dyList
                       xs ys cur totX totY ext i lbl fn id act)
  (defun *error* (msg)
    (if (not (wcmatch (strcase (if msg msg "")) "*CANCEL*,*QUIT*,*EXIT*"))
      (princ (strcat "\nTC_STGRID error: " msg)))
    (princ))

  (setq sxStr "4 4 5 4" syStr "3.5 4 3.5" uIdx (tc:unit-guess) rad 0.0 th 0.0)
  (setq fn
    (tc:dcl-write
      '("tc_stgrid : dialog { label = \"[THOMAS-CAD STR] Generator Grid As + Bubble\";"
        " : edit_box { key = \"sx\"; label = \"Jarak Grid X (m, pisah spasi)\"; edit_width = 28; }"
        " : edit_box { key = \"sy\"; label = \"Jarak Grid Y (m, pisah spasi)\"; edit_width = 28; }"
        " : popup_list { key = \"unit\"; label = \"Satuan Gambar\"; }"
        " ok_cancel; }")))
  (setq id (load_dialog fn))
  (if (and (> id 0) (new_dialog "tc_stgrid" id))
    (progn
      (tc:dcl-fill "unit" '("Millimeter (mm)" "Centimeter (cm)" "Meter (m)"))
      (set_tile "sx" sxStr) (set_tile "sy" syStr) (set_tile "unit" (itoa uIdx))
      (action_tile "accept"
        "(setq sxStr (get_tile \"sx\") syStr (get_tile \"sy\") uIdx (atoi (get_tile \"unit\")))(done_dialog 1)")
      (action_tile "cancel" "(done_dialog 0)")
      (setq act (start_dialog))))
  (tc:dcl-cleanup id fn)

  (if (= act 1)
    (progn
      (setq dxList (tc:parse-sp sxStr)
            dyList (tc:parse-sp syStr))
      (if (or (not dxList) (not dyList))
        (alert "Isi jarak grid X dan Y dengan angka positif dipisah spasi (contoh: 4 4 5).")
        (if (setq pt (getpoint "\nKlik titik sudut kiri-bawah grid (AS 1-A): "))
          (progn
            (setq fac (/ 1.0 (tc:unit-factor uIdx))
                  x0 (car pt) y0 (cadr pt)
                  cur 0.0 xs (list cur))
            (foreach d dxList (setq cur (+ cur (* d fac)) xs (append xs (list cur))))
            (setq totX cur cur 0.0 ys (list cur))
            (foreach d dyList (setq cur (+ cur (* d fac)) ys (append ys (list cur))))
            (setq totY cur
                  ext (* 1.5 fac)
                  rad (* 0.45 fac)
                  th  (* 0.40 fac))
            (tc:ensure-layer "TCAD_STR_GRID" 8)
            (tc:ensure-layer "TCAD_STR_BUBBLE" 3)
            ;; Grid vertikal (1, 2, 3, ...)
            (setq i 1)
            (foreach x xs
              (tc:add-line (list (+ x0 x) (- y0 ext)) (list (+ x0 x) (+ y0 totY ext)) "TCAD_STR_GRID")
              (tc:add-circle (list (+ x0 x) (- y0 ext rad)) rad "TCAD_STR_BUBBLE")
              (tc:add-text (list (+ x0 x) (- y0 ext rad)) (itoa i) th "MC" "TCAD_STR_BUBBLE")
              (tc:add-circle (list (+ x0 x) (+ y0 totY ext rad)) rad "TCAD_STR_BUBBLE")
              (tc:add-text (list (+ x0 x) (+ y0 totY ext rad)) (itoa i) th "MC" "TCAD_STR_BUBBLE")
              (setq i (1+ i)))
            ;; Grid horizontal (A, B, C, ...)
            (setq i 0)
            (foreach y ys
              (setq lbl (chr (+ 65 (rem i 26))))
              (tc:add-line (list (- x0 ext) (+ y0 y)) (list (+ x0 totX ext) (+ y0 y)) "TCAD_STR_GRID")
              (tc:add-circle (list (- x0 ext rad) (+ y0 y)) rad "TCAD_STR_BUBBLE")
              (tc:add-text (list (- x0 ext rad) (+ y0 y)) lbl th "MC" "TCAD_STR_BUBBLE")
              (tc:add-circle (list (+ x0 totX ext rad) (+ y0 y)) rad "TCAD_STR_BUBBLE")
              (tc:add-text (list (+ x0 totX ext rad) (+ y0 y)) lbl th "MC" "TCAD_STR_BUBBLE")
              (setq i (1+ i)))
            (princ (strcat "\n[THOMAS-CAD] Grid " (itoa (length xs)) "x" (itoa (length ys)) " berhasil dibuat.")))))))
  (princ))

;;; ---------- 7. Pondasi Tiang Pancang / Bore Pile & Pile Cap ----
(defun c:TC_STPILE ( / *error* P M qAll diaMm spMult hCap doDraw uIdx
                       nReq nx ny nTot spM edgeM eff pMax status capB capL volCap
                       fac pt x0 y0 ix iy px py rad lines rows fn id act)
  (defun *error* (msg)
    (if (not (wcmatch (strcase (if msg msg "")) "*CANCEL*,*QUIT*,*EXIT*"))
      (princ (strcat "\nTC_STPILE error: " msg)))
    (princ))

  (setq P 1800.0 M 120.0 qAll 550.0 diaMm 400.0 spMult 3.0 hCap 0.80 doDraw "1" uIdx (tc:unit-guess))
  (setq fn
    (tc:dcl-write
      '("tc_stpile : dialog { label = \"[THOMAS-CAD STR] Pondasi Tiang (Bore Pile / Pancang) & Pile Cap\";"
        " : edit_box { key = \"p\"; label = \"Beban Aksial Kolom P (kN)\"; edit_width = 10; }"
        " : edit_box { key = \"m\"; label = \"Momen Kerja M (kNm)\"; edit_width = 10; }"
        " : edit_box { key = \"qa\"; label = \"Daya Dukung Izin 1 Tiang Qall (kN)\"; edit_width = 10; }"
        " : edit_box { key = \"dia\"; label = \"Diameter / Sisi Tiang (mm)\"; edit_width = 10; }"
        " : edit_box { key = \"sp\"; label = \"Jarak Tiang (x Diameter, mis. 2.5 - 3.0)\"; edit_width = 10; }"
        " : edit_box { key = \"hc\"; label = \"Tebal Pile Cap (m)\"; edit_width = 10; }"
        " : popup_list { key = \"unit\"; label = \"Satuan Gambar CAD\"; }"
        " : toggle { key = \"draw\"; label = \"Gambar denah pile cap & tiang di CAD\"; }"
        " ok_cancel; }")))
  (setq id (load_dialog fn))
  (if (and (> id 0) (new_dialog "tc_stpile" id))
    (progn
      (tc:dcl-fill "unit" '("Millimeter (mm)" "Centimeter (cm)" "Meter (m)"))
      (set_tile "p" (tc:fmt P 0)) (set_tile "m" (tc:fmt M 1))
      (set_tile "qa" (tc:fmt qAll 0)) (set_tile "dia" (tc:fmt diaMm 0))
      (set_tile "sp" (tc:fmt spMult 1)) (set_tile "hc" (tc:fmt hCap 2))
      (set_tile "unit" (itoa uIdx)) (set_tile "draw" doDraw)
      (action_tile "accept"
        "(setq P (max 50.0 (tc:num (get_tile \"p\") 1800.0)) M (max 0.0 (tc:num (get_tile \"m\") 0.0)) qAll (max 50.0 (tc:num (get_tile \"qa\") 550.0)) diaMm (max 200.0 (tc:num (get_tile \"dia\") 400.0)) spMult (max 2.0 (tc:num (get_tile \"sp\") 3.0)) hCap (max 0.4 (tc:num (get_tile \"hc\") 0.8)) uIdx (atoi (get_tile \"unit\")) doDraw (get_tile \"draw\"))(done_dialog 1)")
      (action_tile "cancel" "(done_dialog 0)")
      (setq act (start_dialog))))
  (tc:dcl-cleanup id fn)

  (if (= act 1)
    (progn
      ;; Estimasi +10% berat sendiri pile cap
      (setq nReq (max 1 (tc:ceil (/ (* P 1.10) qAll)))
            nx (cond ((= nReq 1) 1) ((= nReq 2) 2) ((<= nReq 4) 2) ((<= nReq 6) 3) (t (tc:ceil (sqrt nReq))))
            ny (tc:ceil (/ (float nReq) nx))
            nTot (* nx ny)
            spM (* (/ diaMm 1000.0) spMult)
            edgeM (* (/ diaMm 1000.0) 1.5)
            capL (+ (* (1- nx) spM) (* 2.0 edgeM))
            capB (+ (* (1- ny) spM) (* 2.0 edgeM))
            ;; Efisiensi kelompok Converse-Labarre
            eff (if (> nTot 1)
                  (- 1.0 (* (/ (atan (/ (/ diaMm 1000.0) spM)) (/ (tc:pi) 2.0))
                            (/ (+ (* (1- nx) ny) (* (1- ny) nx)) (* (float nTot)))))
                  1.0)
            pMax (+ (/ (* P 1.10) nTot)
                    (if (and (> M 0.0) (> nx 1))
                      (/ M (* (1- nx) spM 0.5 ny))
                      0.0))
            status (if (<= pMax (* qAll eff)) "AMAN (Pmax <= Qall x Efisiensi)" "TAMBAH TIANG / PERBESAR Qall!")
            volCap (* capL capB hCap))
      (setq lines
        (list (strcat "P = " (tc:fmt P 0) " kN  |  M = " (tc:fmt M 1) " kNm  |  Tiang D" (tc:fmt diaMm 0) " mm (Qall = " (tc:fmt qAll 0) " kN)")
              "----------------------------------------------------------------"
              (strcat "KONFIGURASI TIANG   : " (itoa nx) " x " (itoa ny) " = " (itoa nTot) " tiang  (Jarak as " (tc:fmt spM 2) " m)")
              (strcat "DIMENSI PILE CAP    : " (tc:fmt capL 2) " x " (tc:fmt capB 2) " x " (tc:fmt hCap 2) " m  (" (tc:fmt volCap 2) " m3)")
              (strcat "Efisiensi Kelompok  : " (tc:fmt (* eff 100.0) 1) "%  (Qeff/tiang = " (tc:fmt (* qAll eff) 0) " kN)")
              (strcat "Beban Max 1 Tiang   : " (tc:fmt pMax 1) " kN  ->  " status)))
      (setq rows
        (list (list "Jumlah & Susunan Tiang" (strcat (itoa nx) " x " (itoa ny) " = " (itoa nTot)) "tiang")
              (list "Jarak As Tiang" (tc:fmt spM 2) "m")
              (list "Dimensi Pile Cap" (strcat (tc:fmt capL 2) " x " (tc:fmt capB 2) " x " (tc:fmt hCap 2)) "m")
              (list "Volume Beton Pile Cap" (tc:fmt volCap 2) "m3")
              (list "Efisiensi Kelompok" (tc:fmt (* eff 100.0) 1) "%")
              (list "Pmax Tiang vs Qall*eff" (strcat (tc:fmt pMax 1) " / " (tc:fmt (* qAll eff) 0)) "kN")
              (list "Status" status "-")))
      (if (= doDraw "1")
        (if (setq pt (getpoint "\nKlik sudut kiri-bawah denah pile cap: "))
          (progn
            (setq fac (/ 1.0 (tc:unit-factor uIdx))
                  x0 (car pt) y0 (cadr pt)
                  rad (* 0.5 (/ diaMm 1000.0) fac)
                  ix 0)
            (tc:ensure-layer "TCAD_STR_BETON" 7)
            (tc:ensure-layer "TCAD_STR_PILE" 1)
            (tc:ensure-layer "TCAD_STR_TEXT" 2)
            (tc:add-lwpoly
              (list (list x0 y0) (list (+ x0 (* capL fac)) y0)
                    (list (+ x0 (* capL fac)) (+ y0 (* capB fac))) (list x0 (+ y0 (* capB fac))))
              t "TCAD_STR_BETON")
            (repeat nx
              (setq iy 0)
              (repeat ny
                (setq px (+ x0 (* (+ edgeM (* ix spM)) fac))
                      py (+ y0 (* (+ edgeM (* iy spM)) fac)))
                (tc:add-circle (list px py) rad "TCAD_STR_PILE")
                (setq iy (1+ iy)))
              (setq ix (1+ ix)))
            (tc:add-text (list (+ x0 (* 0.5 capL fac)) (- y0 (* 0.35 fac)))
              (strcat "PILE CAP " (tc:fmt capL 2) "x" (tc:fmt capB 2) "x" (tc:fmt hCap 2) "m (" (itoa nTot) "xD" (tc:fmt diaMm 0) ")")
              (* 0.18 fac) "C" "TCAD_STR_TEXT"))))
      (tc:show-report "STR - Pondasi Tiang & Pile Cap" lines '("Parameter" "Hasil" "Satuan") rows "STR_PileCap")))
  (princ))

;;; ---------- 8. Dinding Penahan Tanah (Retaining Wall Rankine) --
(defun c:TC_STRET ( / *error* H gam phi qSur muqa bBase tBase tStem toeL
                      phiRad ka pa pw hTot wStem wBase wSoil wTot
                      mRes mOvt sfOvt sfSld qMax stOvt stSld stQa
                      lines rows fn id act)
  (defun *error* (msg)
    (if (not (wcmatch (strcase (if msg msg "")) "*CANCEL*,*QUIT*,*EXIT*"))
      (princ (strcat "\nTC_STRET error: " msg)))
    (princ))

  (setq H 3.5 gam 18.0 phi 30.0 qSur 10.0 muqa 150.0)
  (setq fn
    (tc:dcl-write
      '("tc_stret : dialog { label = \"[THOMAS-CAD STR] Dinding Penahan Tanah Cantilever (Rankine)\";"
        " : edit_box { key = \"h\"; label = \"Tinggi Dinding Total H (m)\"; edit_width = 10; }"
        " : edit_box { key = \"gam\"; label = \"Berat Jenis Tanah (kN/m3)\"; edit_width = 10; }"
        " : edit_box { key = \"phi\"; label = \"Sudut Geser Tanah phi (deg)\"; edit_width = 10; }"
        " : edit_box { key = \"q\"; label = \"Beban Merata Atas q (kN/m2)\"; edit_width = 10; }"
        " : edit_box { key = \"qa\"; label = \"Daya Dukung Tanah qa (kN/m2)\"; edit_width = 10; }"
        " ok_cancel; }")))
  (setq id (load_dialog fn))
  (if (and (> id 0) (new_dialog "tc_stret" id))
    (progn
      (set_tile "h" (tc:fmt H 2)) (set_tile "gam" (tc:fmt gam 1))
      (set_tile "phi" (tc:fmt phi 1)) (set_tile "q" (tc:fmt qSur 1))
      (set_tile "qa" (tc:fmt muqa 0))
      (action_tile "accept"
        "(setq H (max 1.0 (tc:num (get_tile \"h\") 3.5)) gam (max 12.0 (tc:num (get_tile \"gam\") 18.0)) phi (tc:clamp (tc:num (get_tile \"phi\") 30.0) 15.0 45.0) qSur (max 0.0 (tc:num (get_tile \"q\") 10.0)) muqa (max 30.0 (tc:num (get_tile \"qa\") 150.0)))(done_dialog 1)")
      (action_tile "cancel" "(done_dialog 0)")
      (setq act (start_dialog))))
  (tc:dcl-cleanup id fn)

  (if (= act 1)
    (progn
      (setq phiRad (* (/ phi 180.0) (tc:pi))
            ka (/ (- 1.0 (sin phiRad)) (+ 1.0 (sin phiRad)))
            ;; Proporsi awal kantilever standar: B ~ 0.65 H
            bBase (* 0.1 (tc:ceil (* 0.65 H 10.0)))
            tBase (max 0.30 (* 0.05 (tc:ceil (* 0.10 H 20.0))))
            tStem (max 0.25 (* 0.05 (tc:ceil (* 0.09 H 20.0))))
            toeL  (* 0.30 bBase)
            pa (* 0.5 gam H H ka)
            pw (* qSur H ka)
            hTot (+ pa pw)
            mOvt (+ (* pa (/ H 3.0)) (* pw (/ H 2.0)))
            ;; Gaya penahan per 1m panjang
            wStem (* tStem (- H tBase) 24.0)
            wBase (* bBase tBase 24.0)
            wSoil (* (- bBase toeL tStem) (- H tBase) gam)
            wTot  (+ wStem wBase wSoil)
            mRes  (+ (* wStem (+ toeL (* 0.5 tStem)))
                     (* wBase (* 0.5 bBase))
                     (* wSoil (- bBase (* 0.5 (- bBase toeL tStem)))))
            sfOvt (/ mRes mOvt)
            sfSld (/ (* wTot (tc:tan (* 0.67 phiRad))) hTot)
            qMax  (* (/ wTot bBase) 1.35)
            stOvt (if (>= sfOvt 2.0) "AMAN (>= 2.0)" "PERLEBAR BASE SLAB!")
            stSld (if (>= sfSld 1.5) "AMAN (>= 1.5)" "PERLU SHEAR KEY!")
            stQa  (if (<= qMax muqa) "AMAN (<= qa)" "MELEBIHI qa!"))
      (setq lines
        (list (strcat "Retaining Wall H = " (tc:fmt H 2) " m  |  Ka (Rankine) = " (tc:fmt ka 3))
              "----------------------------------------------------------------"
              (strcat "Rekomendasi Dimensi   : Base B = " (tc:fmt bBase 2) " m | Tebal Base = " (tc:fmt tBase 2) " m | Stem = " (tc:fmt tStem 2) " m")
              (strcat "Gaya Dorong Aktif Tot : " (tc:fmt hTot 1) " kN/m  (M_guling = " (tc:fmt mOvt 1) " kNm/m)")
              (strcat "Berat Total Penahan   : " (tc:fmt wTot 1) " kN/m  (M_tahan  = " (tc:fmt mRes 1) " kNm/m)")
              "----------------------------------------------------------------"
              (strcat "SF GULING (Overturn)  : " (tc:fmt sfOvt 2) "  ->  " stOvt)
              (strcat "SF GESER  (Sliding)   : " (tc:fmt sfSld 2) "  ->  " stSld)
              (strcat "TEGANGAN TANAH q_max  : " (tc:fmt qMax 1) " kN/m2  (qa = " (tc:fmt muqa 0) ")  ->  " stQa)))
      (setq rows
        (list (list "Dimensi Base x Stem" (strcat (tc:fmt bBase 2) "m x " (tc:fmt tStem 2) "m") "-")
              (list "Koefisien Aktif (Ka)" (tc:fmt ka 3) "-")
              (list "Gaya Dorong Aktif" (tc:fmt hTot 1) "kN/m")
              (list "SF Guling (>= 2.0)" (tc:fmt sfOvt 2) stOvt)
              (list "SF Geser (>= 1.5)" (tc:fmt sfSld 2) stSld)
              (list "Tegangan Tanah q_max" (tc:fmt qMax 1) stQa)))
      (tc:show-report "STR - Retaining Wall (Rankine)" lines '("Parameter" "Nilai" "Status / Satuan") rows "STR_RetainingWall")))
  (princ))

;;; ---------- 9. Kalkulator Gempa SNI 1726:2019 (Base Shear) -----
(defun c:TC_STSEIS ( / *error* ss s1 siteIdx sysIdx ie hBldg wtKn
                       sites sysList fa fv sms sm1 sds sd1
                       rVal ctVal xVal ta cs csMin csMax vBase kds
                       lines rows fn id act)
  (defun *error* (msg)
    (if (not (wcmatch (strcase (if msg msg "")) "*CANCEL*,*QUIT*,*EXIT*"))
      (princ (strcat "\nTC_STSEIS error: " msg)))
    (princ))

  (setq sites
    '(("SC - Tanah Keras / Batuan Lunak" 1.20 1.50)
      ("SD - Tanah Sedang (Umum)"        1.10 1.80)
      ("SE - Tanah Lunak"                1.30 2.80))
    sysList
    '(("SRPMK Beton (R=8.0)"         8.0 0.0466 0.90)
      ("SRPMM Beton (R=5.0)"         5.0 0.0466 0.90)
      ("Sistem Ganda / Dual (R=7.0)" 7.0 0.0488 0.75)
      ("Rangka Baja SRPMK (R=8.0)"   8.0 0.0724 0.80))
    ss 0.85 s1 0.35 siteIdx 1 sysIdx 0 ie 1.0 hBldg 20.0 wtKn 15000.0)

  (setq fn
    (tc:dcl-write
      '("tc_stseis : dialog { label = \"[THOMAS-CAD STR] Gaya Geser Gempa SNI 1726:2019\";"
        " : edit_box { key = \"ss\"; label = \"Parameter Ss (0.2 det, g)\"; edit_width = 10; }"
        " : edit_box { key = \"s1\"; label = \"Parameter S1 (1.0 det, g)\"; edit_width = 10; }"
        " : popup_list { key = \"site\"; label = \"Kelas Situs Tanah\"; edit_width = 30; }"
        " : popup_list { key = \"sys\"; label = \"Sistem Struktur (R)\"; edit_width = 30; }"
        " : edit_box { key = \"ie\"; label = \"Faktor Keutamaan Ie (1.0/1.25/1.5)\"; edit_width = 10; }"
        " : edit_box { key = \"h\"; label = \"Tinggi Gedung hn (m)\"; edit_width = 10; }"
        " : edit_box { key = \"wt\"; label = \"Berat Seismik Efektif Wt (kN)\"; edit_width = 12; }"
        " ok_cancel; }")))
  (setq id (load_dialog fn))
  (if (and (> id 0) (new_dialog "tc_stseis" id))
    (progn
      (tc:dcl-fill "site" (mapcar 'car sites))
      (tc:dcl-fill "sys" (mapcar 'car sysList))
      (set_tile "ss" (tc:fmt ss 2)) (set_tile "s1" (tc:fmt s1 2))
      (set_tile "site" (itoa siteIdx)) (set_tile "sys" (itoa sysIdx))
      (set_tile "ie" (tc:fmt ie 2)) (set_tile "h" (tc:fmt hBldg 1))
      (set_tile "wt" (tc:fmt wtKn 0))
      (action_tile "accept"
        "(setq ss (max 0.05 (tc:num (get_tile \"ss\") 0.85)) s1 (max 0.02 (tc:num (get_tile \"s1\") 0.35)) siteIdx (atoi (get_tile \"site\")) sysIdx (atoi (get_tile \"sys\")) ie (tc:clamp (tc:num (get_tile \"ie\") 1.0) 1.0 1.5) hBldg (max 3.0 (tc:num (get_tile \"h\") 20.0)) wtKn (max 100.0 (tc:num (get_tile \"wt\") 15000.0)))(done_dialog 1)")
      (action_tile "cancel" "(done_dialog 0)")
      (setq act (start_dialog))))
  (tc:dcl-cleanup id fn)

  (if (= act 1)
    (progn
      (setq fa (nth 1 (nth siteIdx sites))
            fv (nth 2 (nth siteIdx sites))
            sms (* fa ss) sm1 (* fv s1)
            sds (* (/ 2.0 3.0) sms)
            sd1 (* (/ 2.0 3.0) sm1)
            rVal (nth 1 (nth sysIdx sysList))
            ctVal (nth 2 (nth sysIdx sysList))
            xVal (nth 3 (nth sysIdx sysList))
            ta (* ctVal (tc:pow hBldg xVal))
            csMax (tc:div sd1 (* ta (tc:div rVal ie 1.0)) 0.2)
            csMin (max (* 0.044 sds ie) 0.01)
            cs (tc:clamp (tc:div sds (tc:div rVal ie 1.0) 0.1) csMin csMax)
            vBase (* cs wtKn)
            kds (cond ((or (>= sds 0.50) (>= sd1 0.20)) "KDS D (Desain Seismik Tinggi)")
                      ((or (>= sds 0.33) (>= sd1 0.133)) "KDS C (Desain Seismik Menengah)")
                      (t "KDS A/B (Rendah)")))
      (setq lines
        (list (strcat "Situs: " (car (nth siteIdx sites)) "  |  " (car (nth sysList sysList)))
              "----------------------------------------------------------------"
              (strcat "SDS = " (tc:fmt sds 3) " g  |  SD1 = " (tc:fmt sd1 3) " g  ->  " kds)
              (strcat "Periode Fundamental Ta : " (tc:fmt ta 3) " detik  (hn = " (tc:fmt hBldg 1) " m)")
              (strcat "Koefisien Respons Cs   : " (tc:fmt cs 4) "  (min=" (tc:fmt csMin 4) ", max=" (tc:fmt csMax 4) ")")
              (strcat "GAYA GESER DASAR V     : " (tc:fmt vBase 1) " kN  (" (tc:fmt (* cs 100.0) 2) "% Wt)")))
      (setq rows
        (list (list "SDS / SD1" (strcat (tc:fmt sds 3) " / " (tc:fmt sd1 3)) "g")
              (list "Kategori Desain Seismik" kds "-")
              (list "Periode Ta" (tc:fmt ta 3) "detik")
              (list "Koefisien Seismik Cs" (tc:fmt cs 4) "-")
              (list "Gaya Geser Dasar (V)" (tc:fmt vBase 1) "kN")))
      (tc:show-report "STR - Gaya Geser Gempa SNI 1726" lines '("Parameter" "Nilai" "Satuan") rows "STR_Gempa_SNI1726")))
  (princ))

(princ)
