;;; ---------------------------------------------------------------
;;; TCAD_BBS.lsp - BBS (Bar Bending Schedule), Komposisi Beton SNI
;;;                7394/AHSP, dan Library Insert Block Simbol Teknik
;;; Commands  : TC_BBS, TC_MIXDESIGN, TC_SYMBOLS
;;; Compatible: AutoCAD 2018-2026 (Windows)
;;; ---------------------------------------------------------------
(vl-load-com)

;;; ---------- Vector preview bentuk tekukan besi (BS 8666 / SNI) -
;; shIdx: 0 Lurus(00), 1 L-Shape(11), 2 U-Shape(21), 3 Stirrup(51),
;;        4 Crank(41), 5 Tie/Link(63)
(defun tc:draw-bbs-shape (key shIdx / sz w h cx cy)
  (setq sz (tc:img-clear key 250) w (car sz) h (cadr sz) cx (/ w 2) cy (/ h 2))
  (cond
    ;; 00: Lurus
    ((= shIdx 0)
     (vector_image 16 cy (- w 16) cy 4)
     (vector_image 16 (1+ cy) (- w 16) (1+ cy) 4))
    ;; 11: L-Shape (90 deg)
    ((= shIdx 1)
     (vector_image 18 14 18 (- h 14) 4)
     (vector_image 19 14 19 (- h 14) 4)
     (vector_image 18 (- h 14) (- w 18) (- h 14) 4)
     (vector_image 18 (- h 13) (- w 18) (- h 13) 4))
    ;; 21: U-Shape (2 kaki)
    ((= shIdx 2)
     (vector_image 18 14 18 (- h 14) 4)
     (vector_image 18 (- h 14) (- w 18) (- h 14) 4)
     (vector_image (- w 18) (- h 14) (- w 18) 14 4)
     (vector_image 19 14 19 (- h 13) 4)
     (vector_image 18 (- h 13) (- w 18) (- h 13) 4)
     (vector_image (- w 19) (- h 13) (- w 19) 14 4))
    ;; 51: Sengkang / Stirrup tertutup + hook 135 deg
    ((= shIdx 3)
     (tc:vi-rect (- cx 34) 12 (+ cx 34) (- h 12) 4)
     (tc:vi-rect (- cx 33) 13 (+ cx 33) (- h 13) 4)
     (vector_image (- cx 34) 12 (- cx 20) 26 1)
     (vector_image (- cx 26) 12 (- cx 14) 24 1))
    ;; 41: Engkol / Crank Bar
    ((= shIdx 4)
     (vector_image 14 (+ cy 12) (- cx 24) (+ cy 12) 4)
     (vector_image (- cx 24) (+ cy 12) (+ cx 12) (- cy 12) 4)
     (vector_image (+ cx 12) (- cy 12) (- w 14) (- cy 12) 4)
     (vector_image 14 (+ cy 13) (- cx 24) (+ cy 13) 4)
     (vector_image (- cx 24) (+ cy 13) (+ cx 12) (- cy 11) 4)
     (vector_image (+ cx 12) (- cy 11) (- w 14) (- cy 11) 4))
    ;; 63: Tie / C-Link dengan hook 135 deg
    ((= shIdx 5)
     (vector_image 22 cy (- w 22) cy 4)
     (vector_image 22 (1+ cy) (- w 22) (1+ cy) 4)
     (vector_image 22 cy 34 (- cy 14) 1)
     (vector_image (- w 22) cy (- w 34) (+ cy 14) 1)))
  (end_image))

;;; ---------- 1. TC_BBS: Bar Bending Schedule Multi-Item ---------
(defun c:TC_BBS ( / *error* shapes dias mark shIdx dIdx A B C D nElem nBar
                    items done fn id act cutLen kgM qtyTot totM totKg
                    rekapByDia totAllKg totAllM bars12 rows lines)
  (defun *error* (msg)
    (if (not (wcmatch (strcase (if msg msg "")) "*CANCEL*,*QUIT*,*EXIT*"))
      (princ (strcat "\nTC_BBS error: " msg)))
    (princ))

  (setq shapes '(("00 - Lurus (Straight)" "00")
                 ("11 - L-Shape (Tekuk 90 - 1 kaki)" "11")
                 ("21 - U-Shape (Tekuk 90 - 2 kaki)" "21")
                 ("51 - Sengkang / Stirrup (Hook 135)" "51")
                 ("41 - Engkol / Crank Bar" "41")
                 ("63 - Tie / Link (C-Hook 135)" "63"))
        dias   '(6.0 8.0 10.0 12.0 13.0 16.0 19.0 22.0 25.0 29.0 32.0)
        mark   "B1" shIdx 3 dIdx 1
        A 300.0 B 450.0 C 0.0 D 0.0
        nElem 1.0 nBar 25.0
        items nil done nil)

  (defun tc:bbs-calc (sh dVal aV bV cV dV / hook)
    (setq hook (* 10.0 dVal)) ; panjang kait standar 10d
    (cond
      ((= sh 0) aV)                                                     ; lurus
      ((= sh 1) (- (+ aV bV) (* 2.0 dVal)))                             ; L-shape (kurang bend 2d)
      ((= sh 2) (- (+ aV bV cV) (* 4.0 dVal)))                          ; U-shape
      ((= sh 3) (+ (* 2.0 (+ aV bV)) (* 2.0 hook) (- (* 4.0 dVal))))    ; Sengkang tertutup
      ((= sh 4) (+ aV bV cV dV))                                        ; Crank
      (t        (+ aV (* 2.0 hook)))))                                  ; Tie/Link

  (defun tc:bbs-list-str ( / out)
    (setq out nil)
    (foreach it items
      (setq out
        (append out
          (list (strcat (nth 0 it) " | SC:" (nth 1 it) " | D" (nth 2 it)
                        " | Lcut=" (nth 4 it) "m | Qty=" (nth 5 it)
                        " | Tot=" (nth 6 it) "m | " (nth 7 it) " kg")))))
    (if out out '("(Belum ada item. Klik 'Tambah ke BBS' untuk memasukkan baris.)")))

  (setq fn
    (tc:dcl-write
      '("tc_bbs : dialog { label = \"[THOMAS-CAD STR/QS] Bar Bending Schedule (BBS - BS 8666 / SNI)\";"
        " : row {"
        "  : boxed_column { label = \"Preview Bentuk Tekukan\"; width = 34;"
        "   : image { key = \"shprev\"; width = 32; height = 6; fixed_height = true; color = 250; }"
        "   : popup_list { key = \"shape\"; label = \"Bentuk\"; edit_width = 24; }"
        "   : edit_box { key = \"mark\"; label = \"Kode Bar Mark\"; edit_width = 12; }"
        "   : popup_list { key = \"dia\"; label = \"Diameter\"; edit_width = 12; } }"
        "  : boxed_column { label = \"Dimensi (mm) & Jumlah\"; width = 34;"
        "   : edit_box { key = \"A\"; label = \"Segmen A (mm)\"; edit_width = 10; }"
        "   : edit_box { key = \"B\"; label = \"Segmen B (mm)\"; edit_width = 10; }"
        "   : edit_box { key = \"C\"; label = \"Segmen C (mm)\"; edit_width = 10; }"
        "   : edit_box { key = \"D\"; label = \"Segmen D (mm)\"; edit_width = 10; }"
        "   : edit_box { key = \"ne\"; label = \"Jml Elemen\"; edit_width = 10; }"
        "   : edit_box { key = \"nb\"; label = \"Batang / Elemen\"; edit_width = 10; } } }"
        " : row {"
        "  : button { key = \"add\"; label = \"+ Tambah ke BBS\"; is_default = true; }"
        "  : button { key = \"del\"; label = \"Hapus Terakhir\"; }"
        "  : button { key = \"clr\"; label = \"Kosongkan\"; } }"
        " : boxed_column { label = \"Daftar Bar Bending Schedule\";"
        "  : list_box { key = \"lst\"; width = 72; height = 9; } }"
        " : row {"
        "  : button { key = \"rep\"; label = \"Rekap -> Tabel CAD / CSV\"; }"
        "  : button { key = \"cancel\"; label = \"Tutup\"; is_cancel = true; } } }")))
  (setq id (load_dialog fn))
  (if (and (> id 0) (new_dialog "tc_bbs" id))
    (progn
      (tc:dcl-fill "shape" (mapcar 'car shapes))
      (tc:dcl-fill "dia" (mapcar '(lambda (x) (strcat "D" (tc:fmt x 0))) dias))
      (set_tile "shape" (itoa shIdx)) (set_tile "dia" (itoa dIdx))
      (set_tile "mark" mark)
      (set_tile "A" (tc:fmt A 0)) (set_tile "B" (tc:fmt B 0))
      (set_tile "C" (tc:fmt C 0)) (set_tile "D" (tc:fmt D 0))
      (set_tile "ne" (tc:fmt nElem 0)) (set_tile "nb" (tc:fmt nBar 0))
      (tc:draw-bbs-shape "shprev" shIdx)
      (tc:dcl-fill "lst" (tc:bbs-list-str))
      (action_tile "shape" "(setq shIdx (atoi $value))(tc:draw-bbs-shape \"shprev\" shIdx)")
      (action_tile "dia"   "(setq dIdx (atoi $value))")
      (action_tile "add"
        (strcat
          "(setq mark (get_tile \"mark\")"
          " A (max 0.0 (tc:num (get_tile \"A\") 0.0))"
          " B (max 0.0 (tc:num (get_tile \"B\") 0.0))"
          " C (max 0.0 (tc:num (get_tile \"C\") 0.0))"
          " D (max 0.0 (tc:num (get_tile \"D\") 0.0))"
          " nElem (max 1.0 (tc:num (get_tile \"ne\") 1.0))"
          " nBar (max 1.0 (tc:num (get_tile \"nb\") 1.0)))"
          "(setq dVal (nth dIdx dias)"
          " cutLen (/ (tc:bbs-calc shIdx dVal A B C D) 1000.0)"
          " kgM (/ (* dVal dVal) 162.2)"
          " qtyTot (* nElem nBar)"
          " totM (* cutLen qtyTot)"
          " totKg (* totM kgM))"
          "(setq items (append items (list (list mark (cadr (nth shIdx shapes)) (tc:fmt dVal 0)"
          " (strcat (tc:fmt A 0) \"/\" (tc:fmt B 0) (if (> C 0.0) (strcat \"/\" (tc:fmt C 0)) \"\"))"
          " (tc:fmt cutLen 3) (tc:fmt qtyTot 0) (tc:fmt totM 2) (tc:fmt totKg 2) totKg totM dVal))))"
          "(tc:dcl-fill \"lst\" (tc:bbs-list-str))"))
      (action_tile "del"
        "(if items (setq items (reverse (cdr (reverse items)))))(tc:dcl-fill \"lst\" (tc:bbs-list-str))")
      (action_tile "clr" "(setq items nil)(tc:dcl-fill \"lst\" (tc:bbs-list-str))")
      (action_tile "rep" "(done_dialog 2)")
      (action_tile "cancel" "(done_dialog 0)")
      (setq act (start_dialog))))
  (tc:dcl-cleanup id fn)

  (if (and (= act 2) items)
    (progn
      (setq rekapByDia nil totAllKg 0.0 totAllM 0.0 rows nil lines nil)
      (foreach it items
        (setq rekapByDia (tc:assoc-add (strcat "D" (nth 2 it)) (nth 8 it) rekapByDia)
              totAllKg (+ totAllKg (nth 8 it))
              totAllM  (+ totAllM (nth 9 it))
              rows (append rows
                     (list (list (nth 0 it) (nth 1 it) (strcat "D" (nth 2 it))
                                 (nth 3 it) (nth 4 it) (nth 5 it) (nth 6 it) (nth 7 it))))
              lines (append lines
                      (list (strcat (nth 0 it) " | SC " (nth 1 it) " | D" (nth 2 it)
                                    " | " (nth 3 it) " | Lcut=" (nth 4 it) "m x " (nth 5 it)
                                    " = " (nth 6 it) "m (" (nth 7 it) " kg)")))))
      (setq rekapByDia (vl-sort rekapByDia '(lambda (x y) (< (car x) (car y))))
            lines (append lines (list "----------------------------------------------------------------"
                                      "REKAP BERAT PER DIAMETER:")))
      (foreach rk rekapByDia
        (setq lines (append lines
                      (list (strcat "  " (car rk) "  :  " (tc:fmt (cdr rk) 2) " kg")))))
      (setq bars12 (tc:ceil (/ totAllM 12.0))
            lines (append lines
                    (list "----------------------------------------------------------------"
                          (strcat "TOTAL PANJANG : " (tc:fmt totAllM 2) " m  (~" (itoa bars12) " btg @12m)")
                          (strcat "TOTAL BERAT   : " (tc:fmt totAllKg 2) " kg  (" (tc:fmt (/ totAllKg 1000.0) 3) " ton)")))
            rows (append rows
                   (list (list "TOTAL" "-" "-" "-" "-" "-" (tc:fmt totAllM 2) (tc:fmt totAllKg 2)))))
      (tc:show-report
        "STR/QS - Bar Bending Schedule (BBS)"
        lines
        '("Mark" "Shape" "Dia" "Dim(mm)" "Lcut(m)" "Qty" "Tot(m)" "Berat(kg)")
        rows
        "THOMAS-CAD_BBS")))
  (princ))

;;; ---------- 2. TC_MIXDESIGN: Komposisi Beton Lengkap SNI 7394 --
(defun c:TC_MIXDESIGN ( / *error* mixes ratios mIdx rIdx vol waste pickMode
                          e a thk uIdx fac mix mutu cemKg sandKg gravKg airL admL wc slump
                          volG cemT zak50 zak40 sandM3 gravM3 waterL admixL
                          ritPick ritEngkel ritTruk6 steelKg bar12 wireKg
                          lines rows fn id act)
  (defun *error* (msg)
    (if (not (wcmatch (strcase (if msg msg "")) "*CANCEL*,*QUIT*,*EXIT*"))
      (princ (strcat "\nTC_MIXDESIGN error: " msg)))
    (princ))

  ;; SNI 7394:2008 / AHSP per 1 m3 beton:
  ;; (nama semen_kg pasir_kg kerikil_kg air_L w/c slump_cm)
  (setq mixes
    '(("K-100 (fc' 8.3 MPa) - Lantai Kerja"   247.0 869.0 999.0 215.0 0.87 "10-12")
      ("K-125 (fc' 10.4 MPa) - Beton Praktis" 276.0 828.0 1012.0 215.0 0.78 "10-12")
      ("K-150 (fc' 12.4 MPa) - Sloof Ringan"  299.0 799.0 1017.0 215.0 0.72 "10-12")
      ("K-175 (fc' 14.5 MPa) - Kolom Praktis" 326.0 760.0 1029.0 215.0 0.66 "10-12")
      ("K-200 (fc' 16.6 MPa) - Str. Ringan"   352.0 731.0 1031.0 215.0 0.61 "10-12")
      ("K-225 (fc' 18.7 MPa) - Rumah/Ruko"    371.0 698.0 1047.0 215.0 0.58 "10-12")
      ("K-250 (fc' 20.8 MPa) - Gedung Umum"   384.0 692.0 1039.0 215.0 0.56 "10-12")
      ("K-300 (fc' 24.9 MPa) - Struktur Utama" 413.0 681.0 1021.0 215.0 0.52 "10-12")
      ("K-350 (fc' 29.1 MPa) - Jalan / Berat" 448.0 667.0 1000.0 215.0 0.48 "10-12")
      ("K-400 (fc' 33.2 MPa) - Jembatan/High" 485.0 644.0 983.0 215.0 0.44 "10-12")
      ("K-450 (fc' 37.3 MPa) - Precast"       515.0 620.0 965.0 210.0 0.41 "8-12")
      ("K-500 (fc' 41.5 MPa) - Prategang"     550.0 595.0 945.0 205.0 0.37 "8-10")))
  ;; (nama kg_besi_per_m3)
  (setq ratios
    '(("Tanpa Besi / Lantai Kerja (0 kg/m3)" 0.0)
      ("Pondasi Telapak (90 kg/m3)" 90.0)
      ("Pelat Lantai (110 kg/m3)" 110.0)
      ("Balok Struktur (150 kg/m3)" 150.0)
      ("Shearwall / Dinding (160 kg/m3)" 160.0)
      ("Kolom Utama (180 kg/m3)" 180.0)))

  (setq mIdx 7 rIdx 3 vol 10.0 waste 5.0 pickMode "0")
  (setq fn
    (tc:dcl-write
      '("tc_mix : dialog { label = \"[THOMAS-CAD QS/STR] Komposisi Beton SNI 7394 + Ritase & Besi\";"
        " : popup_list { key = \"mix\"; label = \"Mutu Beton (SNI 7394)\"; edit_width = 36; }"
        " : popup_list { key = \"rat\"; label = \"Tipe Elemen / Besi\"; edit_width = 36; }"
        " : edit_box { key = \"vol\"; label = \"Volume Beton (m3)\"; edit_width = 12; }"
        " : edit_box { key = \"waste\"; label = \"Faktor Waste (%)\"; edit_width = 12; }"
        " : toggle { key = \"pick\"; label = \"Ambil luas dari polyline tertutup di CAD (x tebal)\"; }"
        " ok_cancel; }")))
  (setq id (load_dialog fn))
  (if (and (> id 0) (new_dialog "tc_mix" id))
    (progn
      (tc:dcl-fill "mix" (mapcar 'car mixes))
      (tc:dcl-fill "rat" (mapcar 'car ratios))
      (set_tile "mix" (itoa mIdx)) (set_tile "rat" (itoa rIdx))
      (set_tile "vol" (tc:fmt vol 2)) (set_tile "waste" (tc:fmt waste 1))
      (set_tile "pick" pickMode)
      (action_tile "accept"
        "(setq mIdx (atoi (get_tile \"mix\")) rIdx (atoi (get_tile \"rat\")) vol (max 0.01 (tc:num (get_tile \"vol\") 10.0)) waste (max 0.0 (tc:num (get_tile \"waste\") 5.0)) pickMode (get_tile \"pick\"))(done_dialog 1)")
      (action_tile "cancel" "(done_dialog 0)")
      (setq act (start_dialog))))
  (tc:dcl-cleanup id fn)

  (if (= act 1)
    (progn
      (if (= pickMode "1")
        (if (and (setq e (car (entsel "\nPilih polyline tertutup bidang beton: ")))
                 (setq a (tc:ent-area e)))
          (progn
            (setq uIdx (tc:unit-guess) fac (tc:unit-factor uIdx)
                  thk (getreal "\nTebal beton (meter) <0.15>: "))
            (if (or (not thk) (<= thk 0.0)) (setq thk 0.15))
            (setq vol (* a fac fac thk)))))
      (setq mix (nth mIdx mixes)
            mutu (car mix)
            cemKg (nth 1 mix) sandKg (nth 2 mix) gravKg (nth 3 mix)
            airL (nth 4 mix) wc (nth 5 mix) slump (nth 6 mix)
            volG (* vol (+ 1.0 (/ waste 100.0)))
            cemT (* volG cemKg)
            zak50 (tc:ceil (/ cemT 50.0))
            zak40 (tc:ceil (/ cemT 40.0))
            ;; BJ lepas standar: pasir ~1400 kg/m3, split ~1350 kg/m3
            sandM3 (/ (* volG sandKg) 1400.0)
            gravM3 (/ (* volG gravKg) 1350.0)
            waterL (* volG airL)
            admixL (* cemT 0.008) ; plasticizer ~0.8% berat semen
            ritPick (tc:ceil (/ (+ sandM3 gravM3) 1.0))
            ritEngkel (tc:ceil (/ (+ sandM3 gravM3) 3.0))
            ritTruk6 (tc:ceil (/ (+ sandM3 gravM3) 6.0))
            steelKg (* volG (cadr (nth rIdx ratios)))
            bar12 (tc:ceil (/ steelKg 12.50))
            wireKg (* steelKg 0.015)) ; kawat bendrat 1.5%
      (setq lines
        (list (strcat "Mutu: " mutu)
              (strcat "Volume Bersih: " (tc:fmt vol 2) " m3  |  +Waste " (tc:fmt waste 1) "% = " (tc:fmt volG 2) " m3  |  FAS(w/c)=" (tc:fmt wc 2) "  |  Slump " slump " cm")
              "----------------------------------------------------------------"
              (strcat "SEMEN PORTLAND           : " (tc:fmt cemT 1) " kg  (" (itoa zak50) " zak @50kg | " (itoa zak40) " zak @40kg)")
              (strcat "PASIR BETON (BJ 1400)    : " (tc:fmt sandM3 2) " m3  (" (tc:fmt (* volG sandKg) 0) " kg)")
              (strcat "BATU PECAH/SPLIT (1350)  : " (tc:fmt gravM3 2) " m3  (" (tc:fmt (* volG gravKg) 0) " kg)")
              (strcat "AIR KERJA                : " (tc:fmt waterL 0) " liter")
              (strcat "ADMIXTURE (estimasi)     : " (tc:fmt admixL 1) " liter")
              "----------------------------------------------------------------"
              (strcat "RITASE AGREGAT           : Pickup " (itoa ritPick) " rit | Engkel " (itoa ritEngkel) " rit | Dump 6m3 " (itoa ritTruk6) " rit")
              (strcat "BESI TULANGAN            : " (tc:fmt steelKg 1) " kg  (~" (itoa bar12) " btg D13-12m)")
              (strcat "KAWAT BENDRAT (1.5%)     : " (tc:fmt wireKg 2) " kg")))
      (setq rows
        (list (list "Volume Beton (+Waste)" (tc:fmt volG 2) "m3")
              (list "Semen Portland (kg)" (tc:fmt cemT 1) "kg")
              (list "Semen (Zak 50 kg)" (itoa zak50) "zak")
              (list "Semen (Zak 40 kg)" (itoa zak40) "zak")
              (list "Pasir Beton" (tc:fmt sandM3 2) "m3")
              (list "Pasir Beton (kg)" (tc:fmt (* volG sandKg) 0) "kg")
              (list "Batu Pecah / Split" (tc:fmt gravM3 2) "m3")
              (list "Batu Pecah / Split (kg)" (tc:fmt (* volG gravKg) 0) "kg")
              (list "Air Kerja" (tc:fmt waterL 0) "liter")
              (list "Admixture Plasticizer" (tc:fmt admixL 1) "liter")
              (list "Ritase Dump Truck 6m3" (itoa ritTruk6) "rit")
              (list "Besi Tulangan" (tc:fmt steelKg 1) "kg")
              (list "Kawat Bendrat (1.5%)" (tc:fmt wireKg 2) "kg")))
      (tc:show-report
        "QS/STR - Komposisi Beton SNI 7394"
        lines
        '("Material" "Kebutuhan" "Satuan")
        rows
        "THOMAS-CAD_MixDesign_SNI")))
  (princ))

;;; ---------- 3. TC_SYMBOLS: Insert Native Block & Symbols (10 Tiles)
(defun tc:draw-sym-tile (key idx sel / sz w h cx cy)
  (setq sz (tc:img-clear key 250) w (car sz) h (cadr sz) cx (/ w 2) cy (/ h 2))
  (cond
    ;; 0: North Arrow
    ((= idx 0)
     (vector_image cx 8 cx (- h 8) 7)
     (vector_image cx 8 (- cx 10) (+ cy 6) 4)
     (vector_image cx 8 (+ cx 10) (+ cy 6) 7)
     (vector_image (- cx 10) (+ cy 6) (+ cx 10) (+ cy 6) 7))
    ;; 1: Section Mark
    ((= idx 1)
     (vector_image 14 cy (- w 14) cy 1)
     (tc:vi-rect (- cx 10) (- cy 10) (+ cx 10) (+ cy 10) 4)
     (vector_image (- w 14) cy (- w 22) (- cy 8) 7)
     (vector_image (- w 14) cy (- w 22) (+ cy 8) 7))
    ;; 2: Detail Callout
    ((= idx 2)
     (tc:vi-rect (- cx 12) (- cy 12) (+ cx 12) (+ cy 12) 4)
     (vector_image 12 cy (- cx 12) cy 7)
     (vector_image (+ cx 12) cy (- w 12) cy 7))
    ;; 3: Level / Elevasi
    ((= idx 3)
     (vector_image 16 (+ cy 10) (- w 16) (+ cy 10) 7)
     (vector_image (- cx 8) (- cy 6) (+ cx 8) (- cy 6) 4)
     (vector_image (- cx 8) (- cy 6) cx (+ cy 10) 4)
     (vector_image (+ cx 8) (- cy 6) cx (+ cy 10) 4))
    ;; 4: Weld Symbol
    ((= idx 4)
     (vector_image 14 cy (- w 18) cy 7)
     (vector_image (- w 18) cy (- w 10) (- cy 10) 7)
     (vector_image (- w 18) cy (- w 10) (+ cy 10) 7)
     (vector_image cx cy cx (- cy 12) 1)
     (vector_image cx (- cy 12) (+ cx 12) cy 1))
    ;; 5: Supply Diffuser (HVAC)
    ((= idx 5)
     (tc:vi-rect (- cx 14) (- cy 14) (+ cx 14) (+ cy 14) 4)
     (vector_image (- cx 14) (- cy 14) (+ cx 14) (+ cy 14) 7)
     (vector_image (+ cx 14) (- cy 14) (- cx 14) (+ cy 14) 7))
    ;; 6: Fire Sprinkler Head
    ((= idx 6)
     (tc:vi-rect (- cx 10) (- cy 10) (+ cx 10) (+ cy 10) 1)
     (vector_image cx 8 cx (- h 8) 7)
     (vector_image 16 cy (- w 16) cy 7))
    ;; 7: Floor Drain (Plumbing)
    ((= idx 7)
     (tc:vi-rect (- cx 12) (- cy 12) (+ cx 12) (+ cy 12) 4)
     (vector_image (- cx 6) (- cy 12) (- cx 6) (+ cy 12) 7)
     (vector_image cx (- cy 12) cx (+ cy 12) 7)
     (vector_image (+ cx 6) (- cy 12) (+ cx 6) (+ cy 12) 7))
    ;; 8: Gate Valve
    ((= idx 8)
     (vector_image 12 (- cy 10) cx cy 4)
     (vector_image 12 (+ cy 10) cx cy 4)
     (vector_image 12 (- cy 10) 12 (+ cy 10) 4)
     (vector_image (- w 12) (- cy 10) cx cy 4)
     (vector_image (- w 12) (+ cy 10) cx cy 4)
     (vector_image (- w 12) (- cy 10) (- w 12) (+ cy 10) 4)
     (vector_image cx cy cx 10 1))
    ;; 9: BOM Balloon
    ((= idx 9)
     (tc:vi-rect (- cx 11) (- cy 14) (+ cx 11) (+ cy 8) 7)
     (vector_image cx (+ cy 8) (- cx 16) (- h 6) 30)))
  (tc:img-sel w h sel)
  (end_image))

(defun tc:insert-symbol (idx sc pt txt / blkName doc blks blk)
  (setq blkName (strcat "TC_SYM_" (nth idx '("NORTH" "SEC" "DET" "EL" "WELD" "DIFF" "SPRK" "FD" "VALV" "BAL")))
        doc (vla-get-activedocument (vlax-get-acad-object))
        blks (vla-get-blocks doc))
  (if (vl-catch-all-error-p (vl-catch-all-apply 'vla-item (list blks blkName)))
    (progn
      (setq blk (vla-add blks (vlax-3d-point '(0.0 0.0 0.0)) blkName))
      (cond
        ((= idx 0) ; North Arrow
         (vla-addcircle blk (vlax-3d-point '(0 0 0)) 0.5)
         (vla-addline blk (vlax-3d-point '(0 -0.8 0)) (vlax-3d-point '(0 1.0 0)))
         (vla-addline blk (vlax-3d-point '(0 1.0 0)) (vlax-3d-point '(-0.35 0.2 0)))
         (vla-addline blk (vlax-3d-point '(0 1.0 0)) (vlax-3d-point '(0.35 0.2 0)))
         (vla-addtext blk "N" (vlax-3d-point '(-0.14 1.12 0)) 0.42))
        ((= idx 1) ; Section Mark
         (vla-addcircle blk (vlax-3d-point '(0 0 0)) 0.5)
         (vla-addline blk (vlax-3d-point '(-0.5 0 0)) (vlax-3d-point '(0.5 0 0)))
         (vla-addline blk (vlax-3d-point '(0 0.5 0)) (vlax-3d-point '(0.75 0 0)))
         (vla-addline blk (vlax-3d-point '(0 -0.5 0)) (vlax-3d-point '(0.75 0 0))))
        ((= idx 2) ; Detail Callout
         (vla-addcircle blk (vlax-3d-point '(0 0 0)) 0.6)
         (vla-addline blk (vlax-3d-point '(-0.6 0 0)) (vlax-3d-point '(0.6 0 0))))
        ((= idx 3) ; Elevation Level
         (vla-addline blk (vlax-3d-point '(-0.8 0 0)) (vlax-3d-point '(1.5 0 0)))
         (vla-addline blk (vlax-3d-point '(-0.3 0 0)) (vlax-3d-point '(0 0.45 0)))
         (vla-addline blk (vlax-3d-point '(0 0.45 0)) (vlax-3d-point '(0.3 0 0))))
        ((= idx 4) ; Weld Symbol
         (vla-addline blk (vlax-3d-point '(0 0 0)) (vlax-3d-point '(1.4 0 0)))
         (vla-addline blk (vlax-3d-point '(0.4 0 0)) (vlax-3d-point '(0.4 0.45 0)))
         (vla-addline blk (vlax-3d-point '(0.4 0.45 0)) (vlax-3d-point '(0.85 0 0))))
        ((= idx 5) ; HVAC Supply Diffuser
         (vla-addline blk (vlax-3d-point '(-0.5 -0.5 0)) (vlax-3d-point '(0.5 -0.5 0)))
         (vla-addline blk (vlax-3d-point '(0.5 -0.5 0)) (vlax-3d-point '(0.5 0.5 0)))
         (vla-addline blk (vlax-3d-point '(0.5 0.5 0)) (vlax-3d-point '(-0.5 0.5 0)))
         (vla-addline blk (vlax-3d-point '(-0.5 0.5 0)) (vlax-3d-point '(-0.5 -0.5 0)))
         (vla-addline blk (vlax-3d-point '(-0.5 -0.5 0)) (vlax-3d-point '(0.5 0.5 0)))
         (vla-addline blk (vlax-3d-point '(0.5 -0.5 0)) (vlax-3d-point '(-0.5 0.5 0))))
        ((= idx 6) ; Fire Sprinkler
         (vla-addcircle blk (vlax-3d-point '(0 0 0)) 0.35)
         (vla-addline blk (vlax-3d-point '(-0.6 0 0)) (vlax-3d-point '(0.6 0 0)))
         (vla-addline blk (vlax-3d-point '(0 -0.6 0)) (vlax-3d-point '(0 0.6 0))))
        ((= idx 7) ; Floor Drain
         (vla-addline blk (vlax-3d-point '(-0.4 -0.4 0)) (vlax-3d-point '(0.4 -0.4 0)))
         (vla-addline blk (vlax-3d-point '(0.4 -0.4 0)) (vlax-3d-point '(0.4 0.4 0)))
         (vla-addline blk (vlax-3d-point '(0.4 0.4 0)) (vlax-3d-point '(-0.4 0.4 0)))
         (vla-addline blk (vlax-3d-point '(-0.4 0.4 0)) (vlax-3d-point '(-0.4 -0.4 0)))
         (vla-addline blk (vlax-3d-point '(-0.2 -0.4 0)) (vlax-3d-point '(-0.2 0.4 0)))
         (vla-addline blk (vlax-3d-point '(0.0 -0.4 0)) (vlax-3d-point '(0.0 0.4 0)))
         (vla-addline blk (vlax-3d-point '(0.2 -0.4 0)) (vlax-3d-point '(0.2 0.4 0))))
        ((= idx 8) ; Gate Valve
         (vla-addline blk (vlax-3d-point '(-0.6 -0.35 0)) (vlax-3d-point '(0.6 0.35 0)))
         (vla-addline blk (vlax-3d-point '(-0.6 0.35 0)) (vlax-3d-point '(0.6 -0.35 0)))
         (vla-addline blk (vlax-3d-point '(-0.6 -0.35 0)) (vlax-3d-point '(-0.6 0.35 0)))
         (vla-addline blk (vlax-3d-point '(0.6 -0.35 0)) (vlax-3d-point '(0.6 0.35 0)))
         (vla-addline blk (vlax-3d-point '(0 0 0)) (vlax-3d-point '(0 0.6 0)))
         (vla-addline blk (vlax-3d-point '(-0.25 0.6 0)) (vlax-3d-point '(0.25 0.6 0))))
        ((= idx 9) ; BOM Balloon
         (vla-addcircle blk (vlax-3d-point '(0 0 0)) 0.48)
         (vla-addline blk (vlax-3d-point '(0 -0.48 0)) (vlax-3d-point '(-0.5 -1.1 0)))))))
  (tc:ensure-layer "TCAD_SYMBOLS" 4)
  (vla-insertblock (tc:space) (vlax-3d-point (list (car pt) (cadr pt) 0.0)) blkName sc sc sc 0.0)
  (if (and txt (/= txt ""))
    (tc:add-text (list (car pt) (+ (cadr pt) (* sc 0.0))) txt (* sc 0.38) "MC" "TCAD_SYMBOLS"))
  (princ (strcat "\n[THOMAS-CAD] Block simbol " blkName " berhasil di-insert.")))

(defun c:TC_SYMBOLS ( / *error* symNames idx sc txt fn id act i pt)
  (defun *error* (msg)
    (if (not (wcmatch (strcase (if msg msg "")) "*CANCEL*,*QUIT*,*EXIT*"))
      (princ (strcat "\nTC_SYMBOLS error: " msg)))
    (princ))

  (setq symNames '("North Arrow (Utara)" "Section Mark (Potongan)" "Detail Callout"
                   "Elevation Level" "Weld Symbol (Las)" "HVAC Supply Diffuser"
                   "Fire Sprinkler Head" "Floor Drain (FD)" "Gate Valve" "BOM Balloon")
        idx 0 sc (max 1.0 (tc:text-height-default)) txt "")

  (defun tc:sym-refresh ( / j)
    (set_tile "sname" (nth idx symNames))
    (setq j 0)
    (repeat 10
      (tc:draw-sym-tile (strcat "s" (itoa j)) j (= j idx))
      (setq j (1+ j))))

  (setq fn
    (tc:dcl-write
      '("tc_sym : dialog { label = \"[THOMAS-CAD] Insert Block & Engineering Symbols\";"
        " : row {"
        "  : image_button { key = \"s0\"; width = 14; height = 4; fixed_width = true; fixed_height = true; color = 250; }"
        "  : image_button { key = \"s1\"; width = 14; height = 4; fixed_width = true; fixed_height = true; color = 250; }"
        "  : image_button { key = \"s2\"; width = 14; height = 4; fixed_width = true; fixed_height = true; color = 250; }"
        "  : image_button { key = \"s3\"; width = 14; height = 4; fixed_width = true; fixed_height = true; color = 250; }"
        "  : image_button { key = \"s4\"; width = 14; height = 4; fixed_width = true; fixed_height = true; color = 250; } }"
        " : row {"
        "  : image_button { key = \"s5\"; width = 14; height = 4; fixed_width = true; fixed_height = true; color = 250; }"
        "  : image_button { key = \"s6\"; width = 14; height = 4; fixed_width = true; fixed_height = true; color = 250; }"
        "  : image_button { key = \"s7\"; width = 14; height = 4; fixed_width = true; fixed_height = true; color = 250; }"
        "  : image_button { key = \"s8\"; width = 14; height = 4; fixed_width = true; fixed_height = true; color = 250; }"
        "  : image_button { key = \"s9\"; width = 14; height = 4; fixed_width = true; fixed_height = true; color = 250; } }"
        " : boxed_column { label = \"Pengaturan Insert Block\";"
        "  : text { key = \"sname\"; width = 36; }"
        "  : edit_box { key = \"sc\"; label = \"Skala Simbol\"; edit_width = 12; }"
        "  : edit_box { key = \"txt\"; label = \"Teks / Nomor (opsional)\"; edit_width = 14; } }"
        " : row {"
        "  : button { key = \"ins\"; label = \"Insert Block  <\"; is_default = true; }"
        "  : button { key = \"cancel\"; label = \"Tutup\"; is_cancel = true; } } }")))
  (setq id (load_dialog fn))
  (if (and (> id 0) (new_dialog "tc_sym" id))
    (progn
      (set_tile "sc" (tc:fmt sc 1)) (set_tile "txt" txt)
      (tc:sym-refresh)
      (setq i 0)
      (repeat 10
        (action_tile (strcat "s" (itoa i)) (strcat "(setq idx " (itoa i) ")(tc:sym-refresh)"))
        (setq i (1+ i)))
      (action_tile "ins"
        "(setq sc (max 0.1 (tc:num (get_tile \"sc\") 250.0)) txt (get_tile \"txt\"))(done_dialog 1)")
      (action_tile "cancel" "(done_dialog 0)")
      (setq act (start_dialog))))
  (tc:dcl-cleanup id fn)

  (if (= act 1)
    (while (setq pt (getpoint "\nKlik titik penempatan block simbol (Enter selesai): "))
      (tc:insert-symbol idx sc pt txt)))
  (princ))

(princ)
