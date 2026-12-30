;;; ---------------------------------------------------------------
;;; TCAD_ARC.lsp - Engineer Arsitek Suite untuk THOMAS-CAD v2.0
;;; Commands  : TC_ARSTAIR, TC_ARROOM, TC_ARWALL, TC_ARMAT,
;;;             TC_ARKDB, TC_ARELEV
;;; Compatible: AutoCAD 2018-2026 (Windows)
;;; ---------------------------------------------------------------
(vl-load-com)

;;; ---------- 1. Kalkulator Tangga + Auto-Draw Potongan ----------
(defun c:TC_ARSTAIR ( / *error* H rTarget tread W uIdx doDraw
                        nRiser rAct nTread runTot blondel ang statusB
                        fac pt x0 y0 i pts lines rows fn id act)
  (defun *error* (msg)
    (if (not (wcmatch (strcase (if msg msg "")) "*CANCEL*,*QUIT*,*EXIT*"))
      (princ (strcat "\nTC_ARSTAIR error: " msg)))
    (princ))

  (setq H 3500.0 rTarget 175.0 tread 280.0 W 1200.0 uIdx (tc:unit-guess) doDraw "1")
  (setq fn
    (tc:dcl-write
      '("tc_arstair : dialog { label = \"[THOMAS-CAD ARC] Kalkulator & Gambar Tangga\";"
        " : image { key = \"prev\"; width = 38; height = 5; fixed_height = true; color = 250; }"
        " : edit_box { key = \"h\"; label = \"Tinggi Lantai H (mm)\"; edit_width = 10; }"
        " : edit_box { key = \"rt\"; label = \"Target Optrede R (mm)\"; edit_width = 10; }"
        " : edit_box { key = \"tr\"; label = \"Lebar Antrede T (mm)\"; edit_width = 10; }"
        " : edit_box { key = \"w\"; label = \"Lebar Tangga W (mm)\"; edit_width = 10; }"
        " : popup_list { key = \"unit\"; label = \"Satuan Gambar\"; }"
        " : toggle { key = \"draw\"; label = \"Gambar potongan tangga otomatis\"; }"
        " ok_cancel; }")))
  (setq id (load_dialog fn))
  (if (and (> id 0) (new_dialog "tc_arstair" id))
    (progn
      (tc:dcl-fill "unit" '("Millimeter (mm)" "Centimeter (cm)" "Meter (m)"))
      (tc:preview-stair "prev")
      (set_tile "h" (tc:fmt H 0)) (set_tile "rt" (tc:fmt rTarget 0))
      (set_tile "tr" (tc:fmt tread 0)) (set_tile "w" (tc:fmt W 0))
      (set_tile "unit" (itoa uIdx)) (set_tile "draw" doDraw)
      (action_tile "accept"
        "(setq H (max 500.0 (tc:num (get_tile \"h\") 3500.0)) rTarget (max 120.0 (tc:num (get_tile \"rt\") 175.0)) tread (max 200.0 (tc:num (get_tile \"tr\") 280.0)) W (max 600.0 (tc:num (get_tile \"w\") 1200.0)) uIdx (atoi (get_tile \"unit\")) doDraw (get_tile \"draw\"))(done_dialog 1)")
      (action_tile "cancel" "(done_dialog 0)")
      (setq act (start_dialog))))
  (tc:dcl-cleanup id fn)

  (if (= act 1)
    (progn
      (setq nRiser (max 2 (tc:ceil (/ H rTarget)))
            rAct (/ H nRiser)
            nTread (1- nRiser)
            runTot (* nTread tread)
            blondel (+ (* 2.0 rAct) tread)
            ang (* (/ (atan (/ H runTot)) (tc:pi)) 180.0)
            statusB (cond
                      ((and (>= blondel 600.0) (<= blondel 650.0)) "NYAMAN (Ideal Blondel 600-650 mm)")
                      ((< blondel 600.0) "AGAK LANDAI (< 600 mm)")
                      (t "AGAK CURAM (> 650 mm)")))
      (setq lines
        (list (strcat "Tinggi lantai H : " (tc:fmt H 0) " mm  |  Lebar tangga W : " (tc:fmt W 0) " mm")
              "----------------------------------------------------------------"
              (strcat "Jumlah Tanjakan (Riser)  : " (itoa nRiser) " buah")
              (strcat "Tinggi Optrede (R)       : " (tc:fmt rAct 1) " mm")
              (strcat "Jumlah Pijakan (Tread)   : " (itoa nTread) " buah")
              (strcat "Lebar Antrede (T)        : " (tc:fmt tread 0) " mm")
              (strcat "Panjang Total Datar      : " (tc:fmt (/ runTot 1000.0) 2) " m  (" (tc:fmt runTot 0) " mm)")
              (strcat "Sudut Kemiringan         : " (tc:fmt ang 1) " deg")
              (strcat "Rumus Blondel (2R + T)   : " (tc:fmt blondel 1) " mm -> " statusB)))
      (setq rows
        (list (list "Jumlah Tanjakan (Riser)" (itoa nRiser) "bh")
              (list "Tinggi Optrede (R)" (tc:fmt rAct 1) "mm")
              (list "Jumlah Pijakan (Tread)" (itoa nTread) "bh")
              (list "Lebar Antrede (T)" (tc:fmt tread 0) "mm")
              (list "Panjang Datar Total" (tc:fmt (/ runTot 1000.0) 2) "m")
              (list "Sudut Kemiringan" (tc:fmt ang 1) "deg")
              (list "Kontrol Blondel (2R+T)" (strcat (tc:fmt blondel 1) " - " statusB) "mm")))
      (if (= doDraw "1")
        (if (setq pt (getpoint "\nKlik titik awal bawah potongan tangga: "))
          (progn
            (setq fac (/ 0.001 (tc:unit-factor uIdx)) ; mm -> satuan gambar
                  x0 (car pt) y0 (cadr pt)
                  pts (list (list x0 y0))
                  i 0)
            (tc:ensure-layer "TCAD_ARC_STAIR" 4)
            (tc:ensure-layer "TCAD_ARC_TEXT" 2)
            (repeat nRiser
              (setq pts (append pts
                          (list (list (+ x0 (* i tread fac)) (+ y0 (* (1+ i) rAct fac))))))
              (if (< i nTread)
                (setq pts (append pts
                            (list (list (+ x0 (* (1+ i) tread fac)) (+ y0 (* (1+ i) rAct fac)))))))
              (setq i (1+ i)))
            ;; Tutup garis bawah pelat miring (tebal 150 mm)
            (setq pts (append pts
                        (list (list (+ x0 (* runTot fac)) (- (+ y0 (* H fac)) (* 180.0 fac)))
                              (list (+ x0 (* 180.0 fac)) y0))))
            (tc:add-lwpoly pts t "TCAD_ARC_STAIR")
            (tc:add-text (list (+ x0 (* runTot 0.5 fac)) (- y0 (* 280.0 fac)))
              (strcat "TANGGA " (itoa nRiser) "xR" (tc:fmt rAct 0) " / T" (tc:fmt tread 0) " (" (tc:fmt ang 1) " deg)")
              (* 180.0 fac) "C" "TCAD_ARC_TEXT"))))
      (tc:show-report "ARC - Kalkulator Tangga" lines '("Parameter" "Hasil" "Satuan") rows "ARC_Tangga")))
  (princ))

;;; ---------- 2. Luas Ruangan + Label & Room Schedule ------------
(defun c:TC_ARROOM ( / *error* uIdx fac th e name a p c totA rooms lines rows done)
  (defun *error* (msg)
    (if (not (wcmatch (strcase (if msg msg "")) "*CANCEL*,*QUIT*,*EXIT*"))
      (princ (strcat "\nTC_ARROOM error: " msg)))
    (princ))

  (setq uIdx (tc:unit-guess)
        fac (tc:unit-factor uIdx)
        th (tc:text-height-default)
        totA 0.0 rooms nil done nil)
  (tc:ensure-layer "TCAD_ARC_ROOM" 3)

  (while (not done)
    (setq e (car (entsel "\nPilih polyline tertutup ruangan (Enter untuk selesai & buat tabel): ")))
    (if (not e)
      (setq done t)
      (if (setq a (tc:ent-area e))
        (progn
          (setq a (* a fac fac)
                p (cond ((tc:ent-length e)) (0.0))
                p (* p fac)
                name (getstring t (strcat "\nNama ruangan <Ruang " (itoa (1+ (length rooms))) ">: ")))
          (if (= (vl-string-trim " " name) "")
            (setq name (strcat "Ruang " (itoa (1+ (length rooms))))))
          (setq totA (+ totA a)
                rooms (append rooms (list (list name a p))))
          (if (setq c (tc:ent-center e))
            (tc:add-mtext c
              (strcat name "\\P" (tc:fmt a 2) " m2")
              th (* th 15.0) "TCAD_ARC_ROOM"))
          (princ (strcat "  -> " name " = " (tc:fmt a 2) " m2")))
        (princ "\nObjek tidak memiliki luas tertutup. Coba pilih polyline tertutup / circle."))))

  (if rooms
    (progn
      (setq lines (list (strcat "Total Ruangan : " (itoa (length rooms)) "  |  Satuan: " (tc:unit-name uIdx))
                        "----------------------------------------------------------------")
            rows nil)
      (foreach r rooms
        (setq rows (append rows (list (list (car r) (tc:fmt (cadr r) 2) (tc:fmt (caddr r) 2) (tc:fmt (* 100.0 (/ (cadr r) totA)) 1))))
              lines (append lines (list (strcat (car r) "  |  " (tc:fmt (cadr r) 2) " m2  |  Kel: " (tc:fmt (caddr r) 2) " m")))))
      (setq lines (append lines (list "----------------------------------------------------------------"
                                      (strcat "TOTAL LUAS : " (tc:fmt totA 2) " m2")))
            rows (append rows (list (list "TOTAL" (tc:fmt totA 2) "-" "100.0"))))
      (tc:show-report
        "ARC - Room Schedule & Luas"
        lines
        '("Nama Ruangan" "Luas (m2)" "Keliling (m)" "Porsi (%)")
        rows
        "ARC_Room_Schedule")))
  (princ))

;;; ---------- 3. Generator Dinding Double-Line -------------------
(defun c:TC_ARWALL ( / *error* thick uIdx fac ss i e obj half o1 o2 p1 p2 ep1 ep2 cnt fn id act)
  (defun *error* (msg)
    (if (not (wcmatch (strcase (if msg msg "")) "*CANCEL*,*QUIT*,*EXIT*"))
      (princ (strcat "\nTC_ARWALL error: " msg)))
    (princ))

  (setq thick 150.0 uIdx (tc:unit-guess))
  (setq fn
    (tc:dcl-write
      '("tc_arwall : dialog { label = \"[THOMAS-CAD ARC] Generator Dinding Double-Line\";"
        " : edit_box { key = \"thk\"; label = \"Tebal Dinding (mm)\"; edit_width = 10; }"
        " : popup_list { key = \"unit\"; label = \"Satuan Gambar\"; }"
        " : text { label = \"Pilih garis atau polyline centerline dinding.\"; }"
        " ok_cancel; }")))
  (setq id (load_dialog fn))
  (if (and (> id 0) (new_dialog "tc_arwall" id))
    (progn
      (tc:dcl-fill "unit" '("Millimeter (mm)" "Centimeter (cm)" "Meter (m)"))
      (set_tile "thk" (tc:fmt thick 0)) (set_tile "unit" (itoa uIdx))
      (action_tile "accept"
        "(setq thick (max 50.0 (tc:num (get_tile \"thk\") 150.0)) uIdx (atoi (get_tile \"unit\")))(done_dialog 1)")
      (action_tile "cancel" "(done_dialog 0)")
      (setq act (start_dialog))))
  (tc:dcl-cleanup id fn)

  (if (= act 1)
    (progn
      (princ "\nPilih garis / polyline centerline dinding: ")
      (setq ss (ssget '((0 . "LINE,LWPOLYLINE,POLYLINE"))))
      (if (not ss)
        (alert "Tidak ada garis yang dipilih.")
        (progn
          (setq fac (/ 0.001 (tc:unit-factor uIdx)) ; mm -> satuan gambar
                half (* 0.5 thick fac)
                i 0 cnt 0)
          (tc:ensure-layer "TCAD_ARC_WALL" 7)
          (repeat (sslength ss)
            (setq e (ssname ss i) i (1+ i)
                  obj (vlax-ename->vla-object e))
            (setq o1 (vl-catch-all-apply 'vlax-invoke (list obj 'Offset half))
                  o2 (vl-catch-all-apply 'vlax-invoke (list obj 'Offset (- half))))
            (if (and (not (vl-catch-all-error-p o1)) (not (vl-catch-all-error-p o2)) o1 o2)
              (progn
                (foreach sub (append o1 o2)
                  (vl-catch-all-apply 'vla-put-layer (list sub "TCAD_ARC_WALL")))
                ;; tutup ujung jika kurva terbuka
                (if (not (vlax-curve-isclosed obj))
                  (progn
                    (setq p1 (vlax-curve-getstartpoint (car o1))
                          p2 (vlax-curve-getstartpoint (car o2))
                          ep1 (vlax-curve-getendpoint (car o1))
                          ep2 (vlax-curve-getendpoint (car o2)))
                    (if (and p1 p2) (tc:add-line p1 p2 "TCAD_ARC_WALL"))
                    (if (and ep1 ep2) (tc:add-line ep1 ep2 "TCAD_ARC_WALL"))))
                (setq cnt (1+ cnt)))))
          (princ (strcat "\n[THOMAS-CAD] " (itoa cnt) " segmen dinding tebal " (tc:fmt thick 0) " mm dibuat."))))))
  (princ))

;;; ---------- 4. Kalkulator Material Finishing Arsitek -----------
(defun c:TC_ARMAT ( / *error* area coats tIdx waste twCm tlCm pcsBox screedCm
                      tiles tileName tileM2 boxM2 boxes pcsTot
                      screedM3 scrCemKg scrZak50 scrSandM3 adhZak25 natKg
                      paintL paintGal paintPail
                      bataM bataR mortarPlast mortarAci
                      gypsLbr lines rows fn id act)
  (defun *error* (msg)
    (if (not (wcmatch (strcase (if msg msg "")) "*CANCEL*,*QUIT*,*EXIT*"))
      (princ (strcat "\nTC_ARMAT error: " msg)))
    (princ))

  ;; (label m2_per_dus P_cm L_cm isi_pcs)
  (setq tiles
    '(("Keramik 20x20 cm (1.00 m2/dus | 25 pcs)" 1.00 20.0 20.0 25.0)
      ("Keramik 30x30 cm (0.99 m2/dus | 11 pcs)" 0.99 30.0 30.0 11.0)
      ("Keramik 40x40 cm (0.96 m2/dus | 6 pcs)"  0.96 40.0 40.0  6.0)
      ("Keramik 50x50 cm (1.00 m2/dus | 4 pcs)"  1.00 50.0 50.0  4.0)
      ("Granit 60x60 cm (1.44 m2/dus | 4 pcs)"   1.44 60.0 60.0  4.0)
      ("Granit 80x80 cm (1.92 m2/dus | 3 pcs)"   1.92 80.0 80.0  3.0)
      ("Granit 60x120 cm (1.44 m2/dus | 2 pcs)"  1.44 60.0 120.0 2.0)
      ("Custom Ukuran Sendiri..."                0.00 60.0 60.0  4.0)))

  (setq area 50.0 coats 2.0 tIdx 4 waste 5.0 twCm 60.0 tlCm 60.0 pcsBox 4.0 screedCm 4.0)
  (setq fn
    (tc:dcl-write
      '("tc_armat : dialog { label = \"[THOMAS-CAD ARC] Kebutuhan Keramik Custom, Screed, Cat & Plafon\";"
        " : boxed_column { label = \"Luas & Pekerjaan Lantai (Keramik + Screed)\";"
        "  : edit_box { key = \"area\"; label = \"Luas Bidang (m2)\"; edit_width = 12; }"
        "  : popup_list { key = \"tile\"; label = \"Ukuran Keramik/Granit\"; edit_width = 36; }"
        "  : row {"
        "   : edit_box { key = \"tw\"; label = \"Lebar (cm)\"; edit_width = 6; }"
        "   : edit_box { key = \"tl\"; label = \"Panjang (cm)\"; edit_width = 6; }"
        "   : edit_box { key = \"pb\"; label = \"Isi/Dus\"; edit_width = 5; } }"
        "  : edit_box { key = \"scr\"; label = \"Tebal Screed Lantai (cm, 0=skip)\"; edit_width = 10; } }"
        " : boxed_column { label = \"Dinding, Cat & Plafon\";"
        "  : edit_box { key = \"coats\"; label = \"Jumlah Lapis Cat\"; edit_width = 10; }"
        "  : edit_box { key = \"waste\"; label = \"Faktor Waste (%)\"; edit_width = 10; } }"
        " ok_cancel; }")))
  (setq id (load_dialog fn))

  (defun tc:armat-sync ( / sel isCust)
    (setq sel (nth tIdx tiles)
          isCust (= tIdx (1- (length tiles))))
    (if (not isCust)
      (progn
        (set_tile "tw" (tc:fmt (nth 2 sel) 0))
        (set_tile "tl" (tc:fmt (nth 3 sel) 0))
        (set_tile "pb" (tc:fmt (nth 4 sel) 0))))
    (mode_tile "tw" (if isCust 0 1))
    (mode_tile "tl" (if isCust 0 1))
    (mode_tile "pb" (if isCust 0 1)))

  (if (and (> id 0) (new_dialog "tc_armat" id))
    (progn
      (tc:dcl-fill "tile" (mapcar 'car tiles))
      (set_tile "area" (tc:fmt area 2)) (set_tile "coats" (tc:fmt coats 0))
      (set_tile "tile" (itoa tIdx)) (set_tile "waste" (tc:fmt waste 1))
      (set_tile "scr" (tc:fmt screedCm 1))
      (tc:armat-sync)
      (action_tile "tile" "(setq tIdx (atoi $value))(tc:armat-sync)")
      (action_tile "accept"
        "(setq area (max 0.1 (tc:num (get_tile \"area\") 50.0)) coats (max 1.0 (tc:num (get_tile \"coats\") 2.0)) tIdx (atoi (get_tile \"tile\")) twCm (max 1.0 (tc:num (get_tile \"tw\") 60.0)) tlCm (max 1.0 (tc:num (get_tile \"tl\") 60.0)) pcsBox (max 1.0 (tc:num (get_tile \"pb\") 4.0)) screedCm (max 0.0 (tc:num (get_tile \"scr\") 4.0)) waste (max 0.0 (tc:num (get_tile \"waste\") 5.0)))(done_dialog 1)")
      (action_tile "cancel" "(done_dialog 0)")
      (setq act (start_dialog))))
  (tc:dcl-cleanup id fn)

  (if (= act 1)
    (progn
      (if (= tIdx (1- (length tiles)))
        (setq boxM2 (* (/ twCm 100.0) (/ tlCm 100.0) pcsBox)
              tileName (strcat "Custom " (tc:fmt twCm 0) "x" (tc:fmt tlCm 0) " cm (" (tc:fmt boxM2 2) " m2/dus)"))
        (setq tileName (car (nth tIdx tiles))
              boxM2 (cadr (nth tIdx tiles))
              twCm (nth 2 (nth tIdx tiles))
              tlCm (nth 3 (nth tIdx tiles))))
      (setq tileM2 (* area (+ 1.0 (/ waste 100.0)))
            boxes (tc:ceil (/ tileM2 boxM2))
            pcsTot (tc:ceil (/ tileM2 (* (/ twCm 100.0) (/ tlCm 100.0))))
            ;; Screed 1SP : 4PP (SNI ~320 kg semen/m3, 1.05 m3 pasir/m3)
            screedM3 (* tileM2 (/ screedCm 100.0))
            scrCemKg (* screedM3 320.0)
            scrZak50 (tc:ceil (/ scrCemKg 50.0))
            scrSandM3 (* screedM3 1.05)
            ;; Perekat / Tile Adhesive (~4.5 kg/m2 -> zak 25kg) & Semen Nat (~0.5 kg/m2)
            adhZak25 (tc:ceil (/ (* tileM2 4.5) 25.0))
            natKg (* tileM2 0.5)
            ;; Daya sebar cat ~ 10 m2/liter/lapis
            paintL (/ (* tileM2 coats) 10.0)
            paintGal (tc:ceil (/ paintL 2.5))
            paintPail (tc:ceil (/ paintL 20.0))
            ;; Pasangan bata merah ~70 bh/m2, bata ringan 10cm ~8.3 bh/m2
            bataM (tc:ceil (* tileM2 70.0))
            bataR (tc:ceil (* tileM2 8.3))
            ;; Plester 15mm (1 sisi ~0.16 zak 50kg/m2) & acian (~0.065 zak/m2)
            mortarPlast (tc:ceil (* tileM2 0.16))
            mortarAci (tc:ceil (* tileM2 0.065))
            ;; Plafon gypsum 120x240 = 2.88 m2/lbr
            gypsLbr (tc:ceil (/ tileM2 2.88)))
      (setq lines
        (list (strcat "Luas: " (tc:fmt area 2) " m2  |  Waste: " (tc:fmt waste 1) "%  |  Luas+Waste: " (tc:fmt tileM2 2) " m2")
              "----------------------------------------------------------------"
              (strcat "KERAMIK / GRANIT          : " (itoa boxes) " dus (" (itoa pcsTot) " kpg)  [" tileName "]")
              (strcat "SCREED LANTAI (" (tc:fmt screedCm 1) " cm)    : Vol=" (tc:fmt screedM3 2) " m3 | Semen=" (itoa scrZak50) " zak @50kg | Pasir=" (tc:fmt scrSandM3 2) " m3")
              (strcat "PEREKAT & NAT KERAMIK     : Adhesive=" (itoa adhZak25) " zak @25kg | Semen Nat=" (tc:fmt natKg 1) " kg")
              "----------------------------------------------------------------"
              (strcat "CAT (" (tc:fmt coats 0) " lapis, @10 m2/L) : " (tc:fmt paintL 1) " liter (" (itoa paintGal) " galon 2.5L / " (itoa paintPail) " pail 20L)")
              (strcat "BATA MERAH (70 bh/m2)     : " (itoa bataM) " buah  |  Hebel 10cm: " (itoa bataR) " buah")
              (strcat "PLESTER & ACIAN (1 sisi)  : Plester=" (itoa mortarPlast) " zak | Acian=" (itoa mortarAci) " zak @50kg")
              (strcat "PLAFON GYPSUM (120x240)   : " (itoa gypsLbr) " lembar")))
      (setq rows
        (list (list tileName (itoa boxes) "dus")
              (list "Jumlah Keping Keramik" (itoa pcsTot) "kpg")
              (list (strcat "Volume Screed (" (tc:fmt screedCm 1) "cm)") (tc:fmt screedM3 2) "m3")
              (list "Semen Screed (1:4)" (itoa scrZak50) "zak 50kg")
              (list "Pasir Screed" (tc:fmt scrSandM3 2) "m3")
              (list "Tile Adhesive / Mortar" (itoa adhZak25) "zak 25kg")
              (list "Semen Nat / Grout" (tc:fmt natKg 1) "kg")
              (list "Cat Dinding (liter)" (tc:fmt paintL 1) "L")
              (list "Bata Merah / Hebel" (strcat (itoa bataM) " / " (itoa bataR)) "bh")
              (list "Semen Plester / Acian" (strcat (itoa mortarPlast) " / " (itoa mortarAci)) "zak 50kg")
              (list "Gypsum 120x240 cm" (itoa gypsLbr) "lbr")))
      (tc:show-report "ARC - Estimasi Keramik, Screed & Material" lines '("Material" "Kebutuhan" "Satuan") rows "ARC_Material")))
  (princ))

;;; ---------- 5. Kalkulator KDB, KLB, KDH & Bukaan ---------------
(defun c:TC_ARKDB ( / *error* land base totFloor green maxKdb maxKlb minKdh
                      kdb klb kdh stKdb stKlb stKdh lines rows fn id act)
  (defun *error* (msg)
    (if (not (wcmatch (strcase (if msg msg "")) "*CANCEL*,*QUIT*,*EXIT*"))
      (princ (strcat "\nTC_ARKDB error: " msg)))
    (princ))

  (setq land 500.0 base 220.0 totFloor 440.0 green 150.0 maxKdb 60.0 maxKlb 1.2 minKdh 20.0)
  (setq fn
    (tc:dcl-write
      '("tc_arkdb : dialog { label = \"[THOMAS-CAD ARC] Kalkulator KDB, KLB & KDH\";"
        " : edit_box { key = \"land\"; label = \"Luas Lahan (m2)\"; edit_width = 10; }"
        " : edit_box { key = \"base\"; label = \"Luas Lantai Dasar (m2)\"; edit_width = 10; }"
        " : edit_box { key = \"tot\"; label = \"Total Luas Seluruh Lantai (m2)\"; edit_width = 10; }"
        " : edit_box { key = \"grn\"; label = \"Luas Area Hijau / RTH (m2)\"; edit_width = 10; }"
        " : edit_box { key = \"mkdb\"; label = \"Batas Max KDB (%)\"; edit_width = 10; }"
        " : edit_box { key = \"mklb\"; label = \"Batas Max KLB\"; edit_width = 10; }"
        " : edit_box { key = \"mkdh\"; label = \"Batas Min KDH (%)\"; edit_width = 10; }"
        " ok_cancel; }")))
  (setq id (load_dialog fn))
  (if (and (> id 0) (new_dialog "tc_arkdb" id))
    (progn
      (set_tile "land" (tc:fmt land 1)) (set_tile "base" (tc:fmt base 1))
      (set_tile "tot" (tc:fmt totFloor 1)) (set_tile "grn" (tc:fmt green 1))
      (set_tile "mkdb" (tc:fmt maxKdb 1)) (set_tile "mklb" (tc:fmt maxKlb 2))
      (set_tile "mkdh" (tc:fmt minKdh 1))
      (action_tile "accept"
        "(setq land (max 1.0 (tc:num (get_tile \"land\") 500.0)) base (max 0.0 (tc:num (get_tile \"base\") 0.0)) totFloor (max 0.0 (tc:num (get_tile \"tot\") 0.0)) green (max 0.0 (tc:num (get_tile \"grn\") 0.0)) maxKdb (max 1.0 (tc:num (get_tile \"mkdb\") 60.0)) maxKlb (max 0.1 (tc:num (get_tile \"mklb\") 1.2)) minKdh (max 0.0 (tc:num (get_tile \"mkdh\") 20.0)))(done_dialog 1)")
      (action_tile "cancel" "(done_dialog 0)")
      (setq act (start_dialog))))
  (tc:dcl-cleanup id fn)

  (if (= act 1)
    (progn
      (setq kdb (* (/ base land) 100.0)
            klb (/ totFloor land)
            kdh (* (/ green land) 100.0)
            stKdb (if (<= kdb maxKdb) "SESUAI" "MELEBIHI BATAS!")
            stKlb (if (<= klb maxKlb) "SESUAI" "MELEBIHI BATAS!")
            stKdh (if (>= kdh minKdh) "SESUAI" "KURANG DARI MINIMUM!"))
      (setq lines
        (list (strcat "Luas Lahan : " (tc:fmt land 1) " m2")
              "----------------------------------------------------------------"
              (strcat "KDB : " (tc:fmt kdb 1) "%  (Max " (tc:fmt maxKdb 1) "% / " (tc:fmt (* land (/ maxKdb 100.0)) 1) " m2)  -> " stKdb)
              (strcat "KLB : " (tc:fmt klb 2) "  (Max " (tc:fmt maxKlb 2) " / " (tc:fmt (* land maxKlb) 1) " m2)  -> " stKlb)
              (strcat "KDH : " (tc:fmt kdh 1) "%  (Min " (tc:fmt minKdh 1) "% / " (tc:fmt (* land (/ minKdh 100.0)) 1) " m2)  -> " stKdh)))
      (setq rows
        (list (list "KDB" (strcat (tc:fmt kdb 1) "%") (strcat "Max " (tc:fmt maxKdb 1) "%") stKdb)
              (list "KLB" (tc:fmt klb 2) (strcat "Max " (tc:fmt maxKlb 2)) stKlb)
              (list "KDH" (strcat (tc:fmt kdh 1) "%") (strcat "Min " (tc:fmt minKdh 1) "%") stKdh)))
      (tc:show-report "ARC - KDB, KLB & KDH" lines '("Rasio" "Aktual" "Syarat" "Status") rows "ARC_KDB_KLB_KDH")))
  (princ))

;;; ---------- 6. Notasi Level / Elevasi Otomatis -----------------
(defun c:TC_ARELEV ( / *error* uIdx fac p0 baseEl y0 pt elM lbl sz cnt)
  (defun *error* (msg)
    (if (not (wcmatch (strcase (if msg msg "")) "*CANCEL*,*QUIT*,*EXIT*"))
      (princ (strcat "\nTC_ARELEV error: " msg)))
    (princ))

  (setq uIdx (tc:unit-guess) fac (tc:unit-factor uIdx))
  (setq p0 (getpoint "\nKlik titik referensi elevasi (mis. lantai ±0.00): "))
  (if p0
    (progn
      (setq baseEl (getreal "\nNilai elevasi titik referensi (meter) <0.00>: "))
      (if (not baseEl) (setq baseEl 0.0))
      (setq y0 (cadr p0)
            sz (tc:text-height-default)
            cnt 0)
      (tc:ensure-layer "TCAD_ARC_ELEV" 2)
      (while (setq pt (getpoint "\nKlik titik yang akan diberi notasi elevasi (Enter selesai): "))
        (setq elM (+ baseEl (* (- (cadr pt) y0) fac))
              lbl (cond
                    ((equal elM 0.0 0.005) "%%p0.00")
                    ((> elM 0.0) (strcat "+" (tc:fmt elM 2)))
                    (t (tc:fmt elM 2))))
        ;; Simbol segitiga elevasi + garis datar
        (tc:add-lwpoly
          (list pt
                (list (- (car pt) (* sz 0.65)) (+ (cadr pt) (* sz 0.85)))
                (list (+ (car pt) (* sz 0.65)) (+ (cadr pt) (* sz 0.85))))
          t "TCAD_ARC_ELEV")
        (tc:add-line
          (list (- (car pt) (* sz 1.0)) (+ (cadr pt) (* sz 0.85)))
          (list (+ (car pt) (* sz 4.2)) (+ (cadr pt) (* sz 0.85)))
          "TCAD_ARC_ELEV")
        (tc:add-text
          (list (+ (car pt) (* sz 0.9)) (+ (cadr pt) (* sz 1.05)))
          (strcat "EL. " lbl)
          sz "L" "TCAD_ARC_ELEV")
        (setq cnt (1+ cnt)))
      (princ (strcat "\n[THOMAS-CAD] " (itoa cnt) " notasi elevasi dibuat."))))
  (princ))

;;; ---------- 7. Ramp Disabilitas, Parkir & Kebutuhan Saniter ----
(defun c:TC_AROPEN ( / *error* bIdx gfa dH slopeDen types tp
                       occ srp carPark motoPark wcTotal urTotal lavTotal
                       rampLen nBordes totRampLen lines rows fn id act)
  (defun *error* (msg)
    (if (not (wcmatch (strcase (if msg msg "")) "*CANCEL*,*QUIT*,*EXIT*"))
      (princ (strcat "\nTC_AROPEN error: " msg)))
    (princ))

  ;; (nama m2_per_orang m2_per_1_parkir_mobil m2_per_wc)
  (setq types
    '(("Kantor / Perkantoran (10 m2/org, 1 SRP/100m2)" 10.0 100.0 150.0)
      ("Mall / Retail / Ruko (5 m2/org, 1 SRP/60m2)"   5.0  60.0  180.0)
      ("Rumah Sakit / Klinik (12 m2/org, 1 SRP/80m2)" 12.0  80.0  100.0)
      ("Apartemen / Hunian (18 m2/org, 1 SRP/100m2)"  18.0 100.0  140.0)
      ("Sekolah / Kampus (4 m2/org, 1 SRP/120m2)"      4.0 120.0   90.0)))

  (setq bIdx 0 gfa 2400.0 dH 1.20 slopeDen 12.0)
  (setq fn
    (tc:dcl-write
      '("tc_aropen : dialog { label = \"[THOMAS-CAD ARC] Ramp Disabilitas, Parkir (SRP) & Saniter SNI\";"
        " : popup_list { key = \"type\"; label = \"Fungsi Bangunan\"; edit_width = 38; }"
        " : edit_box { key = \"gfa\"; label = \"Total Luas Lantai GFA (m2)\"; edit_width = 12; }"
        " : edit_box { key = \"dh\"; label = \"Beda Tinggi Ramp (m)\"; edit_width = 12; }"
        " : edit_box { key = \"slp\"; label = \"Kelandaian Ramp (1 : N, disabilitas=12)\"; edit_width = 12; }"
        " ok_cancel; }")))
  (setq id (load_dialog fn))
  (if (and (> id 0) (new_dialog "tc_aropen" id))
    (progn
      (tc:dcl-fill "type" (mapcar 'car types))
      (set_tile "type" (itoa bIdx)) (set_tile "gfa" (tc:fmt gfa 0))
      (set_tile "dh" (tc:fmt dH 2)) (set_tile "slp" (tc:fmt slopeDen 0))
      (action_tile "accept"
        "(setq bIdx (atoi (get_tile \"type\")) gfa (max 20.0 (tc:num (get_tile \"gfa\") 2400.0)) dH (max 0.05 (tc:num (get_tile \"dh\") 1.2)) slopeDen (max 5.0 (tc:num (get_tile \"slp\") 12.0)))(done_dialog 1)")
      (action_tile "cancel" "(done_dialog 0)")
      (setq act (start_dialog))))
  (tc:dcl-cleanup id fn)

  (if (= act 1)
    (progn
      (setq tp (nth bIdx types)
            occ (tc:ceil (/ gfa (nth 1 tp)))
            carPark (max 1 (tc:ceil (/ gfa (nth 2 tp))))
            motoPark (tc:ceil (* carPark 1.5))
            wcTotal (max 2 (tc:ceil (/ gfa (nth 3 tp))))
            urTotal (max 1 (tc:ceil (* wcTotal 0.4)))
            lavTotal wcTotal
            rampLen (* dH slopeDen)
            ;; Permen PUPR: max panjang menerus 9.0 m sebelum bordes (1.5 m)
            nBordes (max 0 (1- (tc:ceil (/ rampLen 9.0))))
            totRampLen (+ rampLen (* nBordes 1.5)))
      (setq lines
        (list (strcat "Fungsi: " (car tp) "  |  GFA = " (tc:fmt gfa 0) " m2")
              "----------------------------------------------------------------"
              (strcat "Estimasi Okupansi       : " (itoa occ) " orang")
              (strcat "Kebutuhan Parkir Mobil  : " (itoa carPark) " SRP  (Motor: ~" (itoa motoPark) " unit)")
              (strcat "Kebutuhan Saniter Min   : " (itoa wcTotal) " Kloset  |  " (itoa urTotal) " Urinal  |  " (itoa lavTotal) " Wastafel")
              "----------------------------------------------------------------"
              (strcat "RAMP (beda tinggi " (tc:fmt dH 2) " m, kelandaian 1:" (tc:fmt slopeDen 0) "):")
              (strcat "  Panjang Bidang Miring : " (tc:fmt rampLen 2) " m  (Lebar min 1.20 m)")
              (strcat "  Jumlah Bordes (@9m)   : " (itoa nBordes) " bordes (@1.5 m)")
              (strcat "  Total Panjang Ruang   : " (tc:fmt totRampLen 2) " m")))
      (setq rows
        (list (list "Estimasi Okupansi" (itoa occ) "org")
              (list "Parkir Mobil (SRP)" (itoa carPark) "unit")
              (list "Parkir Motor" (itoa motoPark) "unit")
              (list "Kloset Minimum" (itoa wcTotal) "bh")
              (list "Urinal Minimum" (itoa urTotal) "bh")
              (list "Wastafel Minimum" (itoa lavTotal) "bh")
              (list (strcat "Panjang Ramp (1:" (tc:fmt slopeDen 0) ")") (tc:fmt rampLen 2) "m")
              (list "Total Panjang + Bordes" (tc:fmt totRampLen 2) "m")))
      (tc:show-report "ARC - Ramp, Parkir & Saniter SNI" lines '("Kebutuhan" "Jumlah" "Satuan") rows "ARC_Ramp_Parkir_Saniter")))
  (princ))

(princ)
