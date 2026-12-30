;;; ---------------------------------------------------------------
;;; TCAD_MEP2.lsp - Advanced MEP Engineering Suite untuk THOMAS-CAD v4.0
;;; Commands  : TC_MEPDROUTE (Auto-Route Duct + Support Otomatis),
;;;             TC_MEPPLUMB  (Plumbing, Tangki, Pompa, STP & Rain),
;;;             TC_MEPFIRE   (Sprinkler, Hydrant, Fire Pump & APAR),
;;;             TC_MEPPWR    (Trafo, Genset, CapBank, Isc & Petir)
;;; Compatible: AutoCAD 2018-2026 (Windows)
;;; ---------------------------------------------------------------
(vl-load-com)

;;; ---------- 1. TC_MEPDROUTE: Auto-Route Ducting + Auto Support -
(defun tc:draw-duct-support (pt ang halfW fac idx / nx ny tx ty wArm rodL pL pR pT1 pT2)
  ;; Gambar bracket trapeze + 2 titik rod + label S1, S2...
  (setq nx (- (sin ang)) ny (cos ang)
        tx (cos ang)     ty (sin ang)
        wArm (+ halfW (* 90.0 fac))
        rodL (* 35.0 fac)
        pL (list (+ (car pt) (* nx wArm)) (+ (cadr pt) (* ny wArm)))
        pR (list (- (car pt) (* nx wArm)) (- (cadr pt) (* ny wArm)))
        pT1 (list (+ (car pL) (* tx (* 22.0 fac))) (+ (cadr pL) (* ty (* 22.0 fac))))
        pT2 (list (- (car pL) (* tx (* 22.0 fac))) (- (cadr pL) (* ty (* 22.0 fac)))))
  ;; Batang channel support melintang duct
  (tc:add-line pL pR "TCAD_MEP_SUPPORT")
  (tc:add-line pT1 pT2 "TCAD_MEP_SUPPORT")
  ;; 2 titik threaded rod di kiri & kanan duct
  (tc:add-circle pL rodL "TCAD_MEP_SUPPORT")
  (tc:add-circle pR rodL "TCAD_MEP_SUPPORT")
  ;; Nomor support
  (tc:add-text (list (+ (car pL) (* nx (* 80.0 fac))) (+ (cadr pL) (* ny (* 80.0 fac))))
    (strcat "S" (itoa idx))
    (max (* 65.0 fac) (* 0.22 halfW)) "MC" "TCAD_MEP_SUPTXT"))

(defun c:TC_MEPDROUTE ( / *error* qCfm wMm hMm supSpM uIdx autoSize
                          qM3s deMm fac halfW pts p pt segs p1 p2 bends j bd
                          totLen supCnt i segL ang nx ny dx dy dist d nSeg
                          supPt areaM2 areaGross bjlsThk kgM2 wtKg
                          rodM10 rodBtg strutM strutBtg dynabolt lines rows fn id act mid)
  (defun *error* (msg)
    (if (not (wcmatch (strcase (if msg msg "")) "*CANCEL*,*QUIT*,*EXIT*"))
      (princ (strcat "\nTC_MEPDROUTE error: " msg)))
    (princ))

  (setq qCfm (cond (*tc-duct-cfm*) (1500.0))
        wMm  (cond (*tc-duct-w*) (500.0))
        hMm  (cond (*tc-duct-h*) (300.0))
        supSpM 2.4 uIdx (tc:unit-guess) autoSize "0")
  (setq fn
    (tc:dcl-write
      '("tc_mepdroute : dialog { label = \"[THOMAS-CAD MEP] Auto-Route Ducting + Support Otomatis\";"
        " : toggle { key = \"auto\"; label = \"Hitung ukuran W otomatis dari CFM (ASHRAE 0.8 Pa/m)\"; }"
        " : edit_box { key = \"cfm\"; label = \"Debit Udara (CFM)\"; edit_width = 12; }"
        " : edit_box { key = \"w\"; label = \"Lebar Duct W (mm)\"; edit_width = 12; }"
        " : edit_box { key = \"h\"; label = \"Tinggi Duct H (mm)\"; edit_width = 12; }"
        " : edit_box { key = \"sp\"; label = \"Jarak Support Standar SMACNA (m)\"; edit_width = 12; }"
        " : popup_list { key = \"unit\"; label = \"Satuan Gambar CAD\"; }"
        " : text { label = \"Klik jalur titik-titik duct berurutan di gambar (Enter selesai).\"; }"
        " ok_cancel; }")))
  (setq id (load_dialog fn))
  (if (and (> id 0) (new_dialog "tc_mepdroute" id))
    (progn
      (tc:dcl-fill "unit" '("Millimeter (mm)" "Centimeter (cm)" "Meter (m)"))
      (set_tile "auto" autoSize) (set_tile "cfm" (tc:fmt qCfm 0))
      (set_tile "w" (tc:fmt wMm 0)) (set_tile "h" (tc:fmt hMm 0))
      (set_tile "sp" (tc:fmt supSpM 2)) (set_tile "unit" (itoa uIdx))
      (action_tile "accept"
        "(setq autoSize (get_tile \"auto\") qCfm (max 50.0 (tc:num (get_tile \"cfm\") 1500.0)) wMm (max 100.0 (tc:num (get_tile \"w\") 500.0)) hMm (max 100.0 (tc:num (get_tile \"h\") 300.0)) supSpM (max 0.8 (tc:num (get_tile \"sp\") 2.4)) uIdx (atoi (get_tile \"unit\")))(done_dialog 1)")
      (action_tile "cancel" "(done_dialog 0)")
      (setq act (start_dialog))))
  (tc:dcl-cleanup id fn)

  (if (= act 1)
    (progn
      (if (= autoSize "1")
        (progn
          (setq qM3s (* qCfm 0.000471947)
                deMm (* 1000.0 (tc:solve-duct-de qM3s 0.80))
                wMm  (tc:solve-rect-w deMm hMm))))
      ;; Rekomendasi jarak support SMACNA otomatis berdasarkan lebar terbesar
      (setq pts nil)
      (if (setq p (getpoint "\nKlik titik awal route duct: "))
        (progn
          (setq pts (list p))
          (while (setq pt (getpoint p "\nKlik titik belok/ujung berikutnya (Enter selesai): "))
            (setq pts (append pts (list pt)) p pt))))
      (if (< (length pts) 2)
        (alert "Minimal 2 titik untuk membuat route ducting.")
        (progn
          (setq fac (/ 0.001 (tc:unit-factor uIdx)) ; mm -> unit CAD
                halfW (* 0.5 wMm fac)
                totLen 0.0 supCnt 0 i 0)
          (tc:ensure-layer "TCAD_MEP_DUCT" 4)
          (tc:ensure-layer "TCAD_MEP_DUCT_CL" 8)
          (tc:ensure-layer "TCAD_MEP_SUPPORT" 1)
          (tc:ensure-layer "TCAD_MEP_SUPTXT" 3)
          (tc:ensure-layer "TCAD_MEP_TEXT" 2)

          ;; Hitung semua belokan curved elbow terlebih dahulu (R_center = 1.25 * W)
          (setq bends nil j 1)
          (repeat (max 0 (- (length pts) 2))
            (setq bd (tc:bend-arc-data (nth (1- j) pts) (nth j pts) (nth (1+ j) pts) (* 1.25 wMm fac))
                  bends (append bends (list bd))
                  j (1+ j)))
          (foreach bd bends
            (if bd
              (progn
                (tc:add-arc (nth 2 bd) (nth 3 bd) (nth 4 bd) (nth 5 bd) "TCAD_MEP_DUCT_CL")
                (tc:add-arc (nth 2 bd) (+ (nth 3 bd) halfW) (nth 4 bd) (nth 5 bd) "TCAD_MEP_DUCT")
                (tc:add-arc (nth 2 bd) (max (* 0.1 halfW) (- (nth 3 bd) halfW)) (nth 4 bd) (nth 5 bd) "TCAD_MEP_DUCT"))))

          (repeat (1- (length pts))
            (setq p1 (if (and (> i 0) (nth (1- i) bends)) (nth 1 (nth (1- i) bends)) (nth i pts))
                  p2 (if (and (< i (- (length pts) 2)) (nth i bends)) (nth 0 (nth i bends)) (nth (1+ i) pts))
                  segL (* (distance (nth i pts) (nth (1+ i) pts)) (tc:unit-factor uIdx))
                  totLen (+ totLen segL)
                  ang (angle (nth i pts) (nth (1+ i) pts))
                  nx (* (- (sin ang)) halfW)
                  ny (* (cos ang) halfW)
                  mid (list (* 0.5 (+ (car p1) (car p2))) (* 0.5 (+ (cadr p1) (cadr p2)))))
            ;; Gambar dinding duct double-line + centerline (sudah ter-trim di T1/T2!)
            (if (> (distance p1 p2) 1e-4)
              (progn
                (tc:add-lwpoly
                  (list (list (+ (car p1) nx) (+ (cadr p1) ny))
                        (list (+ (car p2) nx) (+ (cadr p2) ny))
                        (list (- (car p2) nx) (- (cadr p2) ny))
                        (list (- (car p1) nx) (- (cadr p1) ny)))
                  t "TCAD_MEP_DUCT")
                (tc:add-line p1 p2 "TCAD_MEP_DUCT_CL")))
            (tc:add-text-rot
              (polar mid (+ ang (* 0.5 (tc:pi))) (* halfW 1.65))
              (strcat (tc:fmt wMm 0) "x" (tc:fmt hMm 0) " L=" (tc:fmt segL 2) "m")
              (max (* 0.30 halfW) (* 85.0 fac)) ang "TCAD_MEP_TEXT")

            ;; Tempatkan support di 0.4m dari awal, lalu setiap supSpM, dan 0.4m sebelum ujung
            (if (> segL 0.6)
              (progn
                (setq d 0.4)
                (while (< d (- segL 0.2))
                  (setq supCnt (1+ supCnt)
                        supPt (polar (nth i pts) ang (/ d (tc:unit-factor uIdx))))
                  (tc:draw-duct-support supPt ang halfW fac supCnt)
                  (setq d (+ d supSpM)))
                (setq supCnt (1+ supCnt)
                      supPt (polar (nth i pts) ang (/ (- segL 0.35) (tc:unit-factor uIdx))))
                (tc:draw-duct-support supPt ang halfW fac supCnt)))
            (setq i (1+ i)))

          ;; Hitung BOM Ducting & Support
          (setq areaM2 (* 2.0 (+ (/ wMm 1000.0) (/ hMm 1000.0)) totLen)
                areaGross (* areaM2 1.12) ; +12% flange/seaming/waste
                bjlsThk (cond ((<= (max wMm hMm) 300.0) 0.5)
                              ((<= (max wMm hMm) 750.0) 0.6)
                              ((<= (max wMm hMm) 1350.0) 0.8)
                              (t 1.0))
                kgM2 (* bjlsThk 7.85)
                wtKg (* areaGross kgM2)
                ;; Estimasi tiap support: 2x rod M10 (asumsi drop 1.5m/rod = 3m/set), siku/unistrut = (W+0.2m)
                rodM10 (* supCnt 3.0)
                rodBtg (tc:ceil (/ rodM10 3.0)) ; longdrat 3m/batang
                strutM (* supCnt (+ (/ wMm 1000.0) 0.20))
                strutBtg (tc:ceil (/ strutM 6.0))
                dynabolt (* supCnt 2))
          (setq lines
            (list (strcat "Duct " (tc:fmt wMm 0) " x " (tc:fmt hMm 0) " mm  |  " (itoa (1- (length pts))) " segmen  |  Jarak Support: " (tc:fmt supSpM 2) " m")
                  "----------------------------------------------------------------"
                  (strcat "Total Panjang Route       : " (tc:fmt totLen 2) " m")
                  (strcat "Luas Pelat Duct Bersih    : " (tc:fmt areaM2 2) " m2")
                  (strcat "Luas Pelat + Flange (12%) : " (tc:fmt areaGross 2) " m2  (BJLS " (tc:fmt (* bjlsThk 100.0) 0) ")")
                  (strcat "Estimasi Berat Pelat BJLS : " (tc:fmt wtKg 1) " kg")
                  "----------------------------------------------------------------"
                  (strcat "JUMLAH SUPPORT / HANGER   : " (itoa supCnt) " set (digambar otomatis S1..S" (itoa supCnt) ")")
                  (strcat "Longdrat / Rod M10 (@1.5m): " (tc:fmt rodM10 1) " m  (" (itoa rodBtg) " btg @3m)")
                  (strcat "Besi Siku / Unistrut      : " (tc:fmt strutM 1) " m  (" (itoa strutBtg) " btg @6m)")
                  (strcat "Dynabolt M10 + Mur-Ring   : " (itoa dynabolt) " bh")))
          (setq rows
            (list (list "Ukuran Duct" (strcat (tc:fmt wMm 0) " x " (tc:fmt hMm 0)) "mm")
                  (list "Panjang Total Route" (tc:fmt totLen 2) "m'")
                  (list (strcat "Pelat BJLS " (tc:fmt (* bjlsThk 100.0) 0) " (+12%)") (tc:fmt areaGross 2) "m2")
                  (list "Berat Pelat BJLS" (tc:fmt wtKg 1) "kg")
                  (list "Hanger / Support Trapeze" (itoa supCnt) "set")
                  (list "Longdrat / Rod M10 (3m)" (itoa rodBtg) "btg")
                  (list "Besi Siku / Unistrut (6m)" (itoa strutBtg) "btg")
                  (list "Dynabolt M10" (itoa dynabolt) "bh")))
          (tc:show-report
            "MEP - BOM Route Ducting & Support"
            lines
            '("Item Material" "Jumlah" "Satuan")
            rows
            "MEP_Duct_Route_BOM")))))
  (princ))

;;; ---------- 2. TC_MEPPLUMB: Plumbing, Tangki, Pompa, STP & Rain -
(defun c:TC_MEPPLUMB ( / *error* nWC nUr nLav nShw nSink occ hLift roofM2 rainMm
                         wsfu dfu qLpm qLs qM3h dailyL gwtM3 roofM3
                         headTot pumpHydKw pumpMotKw stpM3 greaseL
                         rainLs rainDn roofDrains lines rows fn id act)
  (defun *error* (msg)
    (if (not (wcmatch (strcase (if msg msg "")) "*CANCEL*,*QUIT*,*EXIT*"))
      (princ (strcat "\nTC_MEPPLUMB error: " msg)))
    (princ))

  (setq nWC 12.0 nUr 6.0 nLav 12.0 nShw 4.0 nSink 4.0 occ 120.0 hLift 18.0 roofM2 600.0 rainMm 150.0)
  (setq fn
    (tc:dcl-write
      '("tc_mepplumb : dialog { label = \"[THOMAS-CAD MEP] Plumbing, Tangki, Pompa, STP & Air Hujan (SNI 8153)\";"
        " : row {"
        "  : boxed_column { label = \"Jumlah Alat Plambing (Fixture)\";"
        "   : edit_box { key = \"wc\"; label = \"Kloset Duduk / Jongkok\"; edit_width = 8; }"
        "   : edit_box { key = \"ur\"; label = \"Urinal\"; edit_width = 8; }"
        "   : edit_box { key = \"lav\"; label = \"Wastafel / Lavatory\"; edit_width = 8; }"
        "   : edit_box { key = \"shw\"; label = \"Shower / Keran Mandi\"; edit_width = 8; }"
        "   : edit_box { key = \"snk\"; label = \"Sink Dapur / Janitor\"; edit_width = 8; } }"
        "  : boxed_column { label = \"Gedung & Air Hujan\";"
        "   : edit_box { key = \"occ\"; label = \"Jumlah Penghuni (org)\"; edit_width = 10; }"
        "   : edit_box { key = \"hl\"; label = \"Tinggi Pompa Transfer (m)\"; edit_width = 10; }"
        "   : edit_box { key = \"rm2\"; label = \"Luas Atap (m2)\"; edit_width = 10; }"
        "   : edit_box { key = \"rmm\"; label = \"Intensitas Hujan (mm/jam)\"; edit_width = 10; } } }"
        " ok_cancel; }")))
  (setq id (load_dialog fn))
  (if (and (> id 0) (new_dialog "tc_mepplumb" id))
    (progn
      (set_tile "wc" (tc:fmt nWC 0)) (set_tile "ur" (tc:fmt nUr 0))
      (set_tile "lav" (tc:fmt nLav 0)) (set_tile "shw" (tc:fmt nShw 0))
      (set_tile "snk" (tc:fmt nSink 0)) (set_tile "occ" (tc:fmt occ 0))
      (set_tile "hl" (tc:fmt hLift 1)) (set_tile "rm2" (tc:fmt roofM2 1))
      (set_tile "rmm" (tc:fmt rainMm 0))
      (action_tile "accept"
        "(setq nWC (max 0.0 (tc:num (get_tile \"wc\") 0.0)) nUr (max 0.0 (tc:num (get_tile \"ur\") 0.0)) nLav (max 0.0 (tc:num (get_tile \"lav\") 0.0)) nShw (max 0.0 (tc:num (get_tile \"shw\") 0.0)) nSink (max 0.0 (tc:num (get_tile \"snk\") 0.0)) occ (max 1.0 (tc:num (get_tile \"occ\") 50.0)) hLift (max 2.0 (tc:num (get_tile \"hl\") 15.0)) roofM2 (max 0.0 (tc:num (get_tile \"rm2\") 0.0)) rainMm (max 20.0 (tc:num (get_tile \"rmm\") 150.0)))(done_dialog 1)")
      (action_tile "cancel" "(done_dialog 0)")
      (setq act (start_dialog))))
  (tc:dcl-cleanup id fn)

  (if (= act 1)
    (progn
      ;; Bobot Fixture Unit SNI 8153 / IPC
      (setq wsfu (+ (* nWC 2.5) (* nUr 4.0) (* nLav 1.0) (* nShw 1.5) (* nSink 2.0))
            dfu  (+ (* nWC 4.0) (* nUr 2.0) (* nLav 1.0) (* nShw 2.0) (* nSink 2.0))
            ;; Pendekatan Hunter's Curve: Q(LPM) ~ 15 * WSFU^0.55
            qLpm (if (> wsfu 0.0) (* 15.0 (tc:pow wsfu 0.55)) 15.0)
            qLs  (/ qLpm 60.0)
            qM3h (/ (* qLpm 60.0) 1000.0)
            ;; Konsumsi harian kantor/gedung ~100 L/orang/hari (SNI 8153)
            dailyL (* occ 100.0)
            gwtM3 (max 4.0 (/ (* dailyL 1.2) 1000.0))
            roofM3 (max 2.0 (/ (* dailyL 0.35) 1000.0))
            ;; Head pompa transfer (static + 25% friction + 5m residual)
            headTot (+ (* hLift 1.25) 5.0)
            pumpHydKw (/ (* qM3h headTot 9.81) 3600.0)
            pumpMotKw (/ pumpHydKw 0.62)
            ;; Air Limbah STP (~80% air bersih x retensi 1.5 hari)
            stpM3 (/ (* dailyL 0.80 1.5) 1000.0)
            greaseL (* (max 1.0 nSink) 120.0)
            ;; Air Hujan: Q(L/s) = (A * I) / 3600
            rainLs (/ (* roofM2 rainMm) 3600.0)
            ;; Kapasitas 1 roof drain DN100 ~ 6.5 L/s
            roofDrains (max 2 (tc:ceil (/ rainLs 6.5)))
            rainDn (cond ((<= (/ rainLs roofDrains) 2.5) 65)
                         ((<= (/ rainLs roofDrains) 4.5) 80)
                         ((<= (/ rainLs roofDrains) 8.0) 100)
                         (t 125)))
      (setq lines
        (list (strcat "WSFU = " (tc:fmt wsfu 1) "  |  DFU = " (tc:fmt dfu 1) "  |  Okupansi = " (tc:fmt occ 0) " org")
              "----------------------------------------------------------------"
              (strcat "AIR BERSIH PUNCAK (Hunter) : " (tc:fmt qLpm 1) " LPM  (" (tc:fmt qLs 2) " L/s | " (tc:fmt qM3h 2) " m3/h)")
              (strcat "Kebutuhan Harian (@100L)   : " (tc:fmt (/ dailyL 1000.0) 2) " m3/hari")
              (strcat "Ground Water Tank (GWT)    : " (tc:fmt gwtM3 1) " m3  (cadangan ~1.2 hari)")
              (strcat "Roof Tank (Top Reservoir)  : " (tc:fmt roofM3 1) " m3")
              (strcat "Pompa Transfer (Duty+Stby) : Q=" (tc:fmt qLpm 0) " LPM | H=" (tc:fmt headTot 1) " m | Motor ~" (tc:fmt pumpMotKw 2) " kW")
              "----------------------------------------------------------------"
              (strcat "AIR KOTOR / STP (1.5 hari) : " (tc:fmt stpM3 1) " m3  |  Grease Trap: " (tc:fmt greaseL 0) " liter")
              (strcat "AIR HUJAN (" (tc:fmt roofM2 0) "m2, " (tc:fmt rainMm 0) "mm/j): " (tc:fmt rainLs 2) " L/s -> " (itoa roofDrains) " titik Roof Drain DN" (itoa rainDn))))
      (setq rows
        (list (list "Total WSFU / DFU" (strcat (tc:fmt wsfu 1) " / " (tc:fmt dfu 1)) "FU")
              (list "Debit Puncak Air Bersih" (tc:fmt qLpm 1) "LPM")
              (list "Kebutuhan Air Harian" (tc:fmt (/ dailyL 1000.0) 2) "m3/hari")
              (list "Ground Water Tank (GWT)" (tc:fmt gwtM3 1) "m3")
              (list "Roof Tank" (tc:fmt roofM3 1) "m3")
              (list "Pompa Transfer (Q / H / kW)" (strcat (tc:fmt qLpm 0) " / " (tc:fmt headTot 1) "m / " (tc:fmt pumpMotKw 2) "kW") "-")
              (list "Volume STP / Septic Tank" (tc:fmt stpM3 1) "m3")
              (list "Grease Trap Dapur" (tc:fmt greaseL 0) "liter")
              (list "Debit Air Hujan" (tc:fmt rainLs 2) "L/s")
              (list "Roof Drain & Downspout" (strcat (itoa roofDrains) " x DN" (itoa rainDn)) "bh")))
      (tc:show-report "MEP - Plumbing, Tangki, Pompa & Air Hujan" lines '("Parameter" "Hasil" "Satuan") rows "MEP_Plumbing")))
  (princ))

;;; ---------- 3. TC_MEPFIRE: Fire Protection (NFPA 13/14/20/10) --
(defun c:TC_MEPFIRE ( / *error* L W hIdx durMin pumpBar nFloors doDraw uIdx
                        hazards hz covMax gridMax densMm qHydGpm
                        area totArea nHead nHeadTot nx ny qSprLpm qSprGpm
                        qTotGpm qTotM3h tankM3 pumpKw pumpHp jockeyGpm
                        mainDn branchDn nIHB nAPAR
                        fac p1 x0 y0 dx dy ix iy rad lines rows fn id act)
  (defun *error* (msg)
    (if (not (wcmatch (strcase (if msg msg "")) "*CANCEL*,*QUIT*,*EXIT*"))
      (princ (strcat "\nTC_MEPFIRE error: " msg)))
    (princ))

  ;; (nama cov_max_m2 grid_max_m density_mm_min hydrant_GPM)
  (setq hazards
    '(("Light Hazard (Kantor/Hotel/Sekolah)" 21.0 4.6 4.1 250.0)
      ("Ordinary Hazard Grp 1 (Parkir/Retail)" 12.1 4.2 6.1 500.0)
      ("Ordinary Hazard Grp 2 (Pabrik/Gudang)" 12.1 4.0 8.1 500.0)
      ("Extra Hazard (Kimia/Cat/Kertas)" 9.3 3.7 12.2 750.0)))

  (setq L 30.0 W 20.0 hIdx 1 durMin 60.0 pumpBar 7.0 nFloors 4.0 doDraw "0" uIdx (tc:unit-guess))
  (setq fn
    (tc:dcl-write
      '("tc_mepfire : dialog { label = \"[THOMAS-CAD MEP] Proteksi Kebakaran (NFPA 13/14/20 & SNI)\";"
        " : edit_box { key = \"l\"; label = \"Panjang Area Lantai (m)\"; edit_width = 10; }"
        " : edit_box { key = \"w\"; label = \"Lebar Area Lantai (m)\"; edit_width = 10; }"
        " : edit_box { key = \"fl\"; label = \"Jumlah Lantai Gedung\"; edit_width = 10; }"
        " : popup_list { key = \"haz\"; label = \"Kelas Bahaya (NFPA 13)\"; edit_width = 34; }"
        " : edit_box { key = \"dur\"; label = \"Durasi Cadangan Air (menit)\"; edit_width = 10; }"
        " : edit_box { key = \"bar\"; label = \"Tekanan Desain Fire Pump (bar)\"; edit_width = 10; }"
        " : popup_list { key = \"unit\"; label = \"Satuan Gambar CAD\"; }"
        " : toggle { key = \"draw\"; label = \"Gambar grid kepala sprinkler otomatis di CAD\"; }"
        " ok_cancel; }")))
  (setq id (load_dialog fn))
  (if (and (> id 0) (new_dialog "tc_mepfire" id))
    (progn
      (tc:dcl-fill "haz" (mapcar 'car hazards))
      (tc:dcl-fill "unit" '("Millimeter (mm)" "Centimeter (cm)" "Meter (m)"))
      (set_tile "l" (tc:fmt L 1)) (set_tile "w" (tc:fmt W 1))
      (set_tile "fl" (tc:fmt nFloors 0)) (set_tile "haz" (itoa hIdx))
      (set_tile "dur" (tc:fmt durMin 0)) (set_tile "bar" (tc:fmt pumpBar 1))
      (set_tile "unit" (itoa uIdx)) (set_tile "draw" doDraw)
      (action_tile "accept"
        "(setq L (max 2.0 (tc:num (get_tile \"l\") 30.0)) W (max 2.0 (tc:num (get_tile \"w\") 20.0)) nFloors (max 1.0 (tc:num (get_tile \"fl\") 4.0)) hIdx (atoi (get_tile \"haz\")) durMin (max 30.0 (tc:num (get_tile \"dur\") 60.0)) pumpBar (max 3.0 (tc:num (get_tile \"bar\") 7.0)) uIdx (atoi (get_tile \"unit\")) doDraw (get_tile \"draw\"))(done_dialog 1)")
      (action_tile "cancel" "(done_dialog 0)")
      (setq act (start_dialog))))
  (tc:dcl-cleanup id fn)

  (if (= act 1)
    (progn
      (setq hz (nth hIdx hazards)
            covMax (nth 1 hz) gridMax (nth 2 hz) densMm (nth 3 hz) qHydGpm (nth 4 hz)
            area (* L W)
            totArea (* area nFloors)
            nx (max 1 (tc:ceil (/ L gridMax)))
            ny (max 1 (tc:ceil (/ W gridMax)))
            ;; Pastikan luas per head <= covMax
            nHead (* nx ny))
      (while (> (/ area nHead) covMax)
        (if (< (/ L nx) (/ W ny)) (setq ny (1+ ny)) (setq nx (1+ nx)))
        (setq nHead (* nx ny)))
      (setq nHeadTot (* nHead (fix (+ nFloors 0.5)))
            ;; Remote area NFPA 13 ~ 139 m2 (1500 ft2)
            qSprLpm (* (min area 139.0) densMm 1.15)
            qSprGpm (/ qSprLpm 3.785)
            ;; Kapasitas pompa standar (500 / 750 / 1000 GPM)
            qTotGpm (tc:ceil-list (+ qSprGpm qHydGpm) '(500.0 750.0 1000.0 1250.0 1500.0))
            qTotM3h (* qTotGpm 0.227125)
            tankM3 (/ (* qTotGpm 3.785 durMin) 1000.0)
            ;; P_kW = (Q_m3h * H_m * 9.81) / (3600 * eff 0.70)
            pumpKw (/ (* qTotM3h (* pumpBar 10.2) 9.81) (* 3600.0 0.70))
            pumpHp (* pumpKw 1.341)
            jockeyGpm (max 15.0 (* 0.05 qTotGpm))
            mainDn (cond ((<= qTotGpm 500.0) 100) ((<= qTotGpm 1000.0) 150) (t 200))
            branchDn (if (= hIdx 0) 25 32)
            ;; IHB 1 box per ~800 m2 per lantai (min 1/lantai)
            nIHB (* (max 1 (tc:ceil (/ area 800.0))) (fix (+ nFloors 0.5)))
            ;; APAR 1 unit per 200 m2 per lantai (min 2/lantai)
            nAPAR (* (max 2 (tc:ceil (/ area 200.0))) (fix (+ nFloors 0.5))))
      (setq lines
        (list (strcat "Kelas Bahaya : " (car hz) "  |  " (tc:fmt area 0) " m2/lt x " (tc:fmt nFloors 0) " lt")
              "----------------------------------------------------------------"
              (strcat "SPRINKLER GRID / LANTAI  : " (itoa nx) " x " (itoa ny) " = " (itoa nHead) " head (jarak " (tc:fmt (/ L nx) 2) "x" (tc:fmt (/ W ny) 2) " m)")
              (strcat "Total Sprinkler Gedung   : " (itoa nHeadTot) " head  (Branch DN" (itoa branchDn) " | Riser/Main DN" (itoa mainDn) ")")
              (strcat "Aliran Sprinkler + Hyd   : " (tc:fmt qSprGpm 0) " + " (tc:fmt qHydGpm 0) " GPM -> Pompa " (tc:fmt qTotGpm 0) " GPM")
              (strcat "FIRE PUMP (Elec + Diesel): " (tc:fmt qTotGpm 0) " GPM @ " (tc:fmt pumpBar 1) " bar | " (tc:fmt pumpKw 1) " kW (~" (tc:fmt pumpHp 0) " HP)")
              (strcat "Jockey Pump              : " (tc:fmt jockeyGpm 0) " GPM @ " (tc:fmt (+ pumpBar 0.5) 1) " bar")
              (strcat "GROUND FIRE RESERVOIR    : " (tc:fmt tankM3 1) " m3  (durasi " (tc:fmt durMin 0) " menit)")
              (strcat "Hydrant & APAR           : " (itoa nIHB) " IHB | 2 OHB + Pillar | 1 Siamese | " (itoa nAPAR) " APAR")))
      (setq rows
        (list (list "Sprinkler / Lantai" (strcat (itoa nx) " x " (itoa ny) " = " (itoa nHead)) "head")
              (list "Total Sprinkler Gedung" (itoa nHeadTot) "head")
              (list "Riser/Main & Branch Pipe" (strcat "DN" (itoa mainDn) " / DN" (itoa branchDn)) "mm")
              (list "Fire Pump (Elec & Diesel)" (strcat (tc:fmt qTotGpm 0) " GPM @ " (tc:fmt pumpBar 1) " bar") (strcat (tc:fmt pumpKw 1) " kW"))
              (list "Jockey Pump" (tc:fmt jockeyGpm 0) "GPM")
              (list "Fire Reservoir Tank" (tc:fmt tankM3 1) "m3")
              (list "Indoor Hydrant Box (IHB)" (itoa nIHB) "unit")
              (list "APAR (ABC Powder / CO2)" (itoa nAPAR) "tabung")))
      (if (= doDraw "1")
        (if (setq p1 (getpoint "\nKlik sudut kiri-bawah area untuk auto-grid sprinkler: "))
          (progn
            (setq fac (/ 1.0 (tc:unit-factor uIdx))
                  x0 (car p1) y0 (cadr p1)
                  dx (/ (* L fac) nx) dy (/ (* W fac) ny)
                  rad (* 0.18 fac) ix 0)
            (tc:ensure-layer "TCAD_MEP_FIRE" 1)
            (tc:add-lwpoly
              (list (list x0 y0) (list (+ x0 (* L fac)) y0)
                    (list (+ x0 (* L fac)) (+ y0 (* W fac))) (list x0 (+ y0 (* W fac))))
              t "TCAD_MEP_FIRE")
            (repeat nx
              (setq iy 0)
              (repeat ny
                (tc:add-circle (list (+ x0 (* (+ ix 0.5) dx)) (+ y0 (* (+ iy 0.5) dy))) rad "TCAD_MEP_FIRE")
                (setq iy (1+ iy)))
              (setq ix (1+ ix))))))
      (tc:show-report "MEP - Proteksi Kebakaran (NFPA / SNI)" lines '("Sistem / Item" "Kapasitas / Jumlah" "Satuan") rows "MEP_Fire_Protection")))
  (princ))

;;; ---------- 4. TC_MEPPWR: Trafo, Genset, CapBank, Isc & Petir --
(defun c:TC_MEPPWR ( / *error* pConn df pfNow pfTgt genHrs bldgH roofM2
                       pPeakKw pPeakKva trafoKva genKva solarL kvarReq
                       iscKa icuRec nGround petirR nTerm
                       trafoStd lines rows fn id act)
  (defun *error* (msg)
    (if (not (wcmatch (strcase (if msg msg "")) "*CANCEL*,*QUIT*,*EXIT*"))
      (princ (strcat "\nTC_MEPPWR error: " msg)))
    (princ))

  (setq trafoStd '(100.0 160.0 200.0 250.0 315.0 400.0 500.0 630.0 800.0 1000.0 1250.0 1600.0 2000.0 2500.0)
        pConn 320.0 df 0.80 pfNow 0.80 pfTgt 0.95 genHrs 12.0 bldgH 24.0 roofM2 900.0)
  (setq fn
    (tc:dcl-write
      '("tc_meppwr : dialog { label = \"[THOMAS-CAD MEP] Trafo, Genset, CapBank, Short-Circuit & Petir\";"
        " : edit_box { key = \"kw\"; label = \"Total Beban Terpasang (kW)\"; edit_width = 12; }"
        " : edit_box { key = \"df\"; label = \"Diversity Factor (0.5 - 1.0)\"; edit_width = 12; }"
        " : edit_box { key = \"pf1\"; label = \"cos phi Awal (0.65 - 0.95)\"; edit_width = 12; }"
        " : edit_box { key = \"pf2\"; label = \"Target cos phi CapBank (0.95)\"; edit_width = 12; }"
        " : edit_box { key = \"gh\"; label = \"Durasi Tangki Solar Genset (jam)\"; edit_width = 12; }"
        " : edit_box { key = \"bh\"; label = \"Tinggi Bangunan utk Petir (m)\"; edit_width = 12; }"
        " : edit_box { key = \"rm2\"; label = \"Luas Atap Bangunan (m2)\"; edit_width = 12; }"
        " ok_cancel; }")))
  (setq id (load_dialog fn))
  (if (and (> id 0) (new_dialog "tc_meppwr" id))
    (progn
      (set_tile "kw" (tc:fmt pConn 1)) (set_tile "df" (tc:fmt df 2))
      (set_tile "pf1" (tc:fmt pfNow 2)) (set_tile "pf2" (tc:fmt pfTgt 2))
      (set_tile "gh" (tc:fmt genHrs 0)) (set_tile "bh" (tc:fmt bldgH 1))
      (set_tile "rm2" (tc:fmt roofM2 0))
      (action_tile "accept"
        "(setq pConn (max 10.0 (tc:num (get_tile \"kw\") 320.0)) df (tc:clamp (tc:num (get_tile \"df\") 0.80) 0.4 1.0) pfNow (tc:clamp (tc:num (get_tile \"pf1\") 0.80) 0.5 0.98) pfTgt (tc:clamp (tc:num (get_tile \"pf2\") 0.95) 0.85 0.99) genHrs (max 2.0 (tc:num (get_tile \"gh\") 12.0)) bldgH (max 3.0 (tc:num (get_tile \"bh\") 24.0)) roofM2 (max 20.0 (tc:num (get_tile \"rm2\") 900.0)))(done_dialog 1)")
      (action_tile "cancel" "(done_dialog 0)")
      (setq act (start_dialog))))
  (tc:dcl-cleanup id fn)

  (if (= act 1)
    (progn
      (setq pPeakKw (* pConn df)
            pPeakKva (/ pPeakKw pfNow)
            trafoKva (tc:ceil-list (* pPeakKva 1.25) trafoStd)
            genKva   (tc:ceil-list (* pPeakKva 1.20) '(25.0 40.0 60.0 80.0 100.0 125.0 150.0 200.0 250.0 300.0 400.0 500.0 650.0 800.0 1000.0 1250.0 1500.0 2000.0))
            ;; Konsumsi solar genset ~ 0.21 L/kW/jam pada beban 80%
            solarL   (* pPeakKw 0.21 genHrs 1.10)
            ;; Kapasitor Bank: kVAR = P * (tan(acos pf1) - tan(acos pf2))
            kvarReq  (* pPeakKw (- (/ (sqrt (- 1.0 (* pfNow pfNow))) pfNow)
                                   (/ (sqrt (- 1.0 (* pfTgt pfTgt))) pfTgt)))
            kvarReq  (* 5.0 (tc:ceil (/ (max 0.0 kvarReq) 5.0)))
            ;; Short circuit simetris busbar sekunder trafo (uk ~ 5%): Isc = In / 0.05
            iscKa    (/ (/ (* trafoKva 1000.0) (* (sqrt 3.0) 400.0)) (* 0.05 1000.0))
            icuRec   (tc:ceil-list (* iscKa 1.15) '(10.0 16.0 25.0 36.0 50.0 70.0 85.0))
            ;; Proteksi petir SNI 03-7015 (sudut lindung ~45 deg -> R = H, atau ESE ~45m)
            petirR   (max 15.0 bldgH)
            nTerm    (max 1 (tc:ceil (/ roofM2 (* (tc:pi) petirR petirR 0.6)))))
      (setq lines
        (list (strcat "Beban Terpasang: " (tc:fmt pConn 1) " kW  |  DF=" (tc:fmt df 2) " -> Puncak: " (tc:fmt pPeakKw 1) " kW (" (tc:fmt pPeakKva 1) " kVA)")
              "----------------------------------------------------------------"
              (strcat "TRANSFORMATOR (80% load)  : " (tc:fmt trafoKva 0) " kVA  (20 kV / 400 V)")
              (strcat "GENSET STANDBY            : " (tc:fmt genKva 0) " kVA  |  Tangki Solar (" (tc:fmt genHrs 0) "j): " (tc:fmt solarL 0) " liter")
              (strcat "KAPASITOR BANK            : " (tc:fmt kvarReq 0) " kVAR  (" (tc:fmt pfNow 2) " -> " (tc:fmt pfTgt 2) ")")
              (strcat "SHORT CIRCUIT (uk=5%)     : Isc = " (tc:fmt iscKa 1) " kA -> Min Icu MCCB Utama: " (tc:fmt icuRec 0) " kA")
              (strcat "GROUNDING & PETIR         : Target < 2 Ohm (Panel/Petir) | " (itoa nTerm) " Air Terminal + Down Cond. BC 50mm2")))
      (setq rows
        (list (list "Beban Puncak (kW / kVA)" (strcat (tc:fmt pPeakKw 1) " / " (tc:fmt pPeakKva 1)) "kW/kVA")
              (list "Transformator (20kV/400V)" (tc:fmt trafoKva 0) "kVA")
              (list "Genset Standby" (tc:fmt genKva 0) "kVA")
              (list (strcat "Tangki Solar (" (tc:fmt genHrs 0) " jam)") (tc:fmt solarL 0) "liter")
              (list "Kapasitor Bank" (tc:fmt kvarReq 0) "kVAR")
              (list "Short Circuit Busbar (Isc)" (tc:fmt iscKa 1) "kA")
              (list "Breaking Capacity (Icu) Min" (tc:fmt icuRec 0) "kA")
              (list "Penangkal Petir (SNI 03-7015)" (strcat (itoa nTerm) " unit + BC 50mm2") "titik")))
      (tc:show-report "MEP - Power System, Trafo, Genset & Petir" lines '("Sistem Elektrikal" "Kapasitas" "Satuan") rows "MEP_Power_System")))
  (princ))

;;; ---------- 5. TC_MEPROUTE: Continuous Pipe Auto-Router + Curved Elbow + Tee/Wye
(defun tc:pipe-socket-line (pt ang colW lay / nx ny)
  (setq nx (* (- (sin ang)) colW)
        ny (* (cos ang) colW))
  (tc:add-line (list (+ (car pt) nx) (+ (cadr pt) ny))
               (list (- (car pt) nx) (- (cadr pt) ny)) lay))

(defun tc:pipe-draw-branch (pt ang kind halfOD fac / wArm pA pB pC)
  ;; Gambar symbol fitting Tee / Wye 45 di titik percabangan
  (setq wArm (* halfOD 1.35)
        pA (polar pt ang (* 85.0 fac))
        pB (list (+ (car pA) (* (- (sin ang)) wArm)) (+ (cadr pA) (* (cos ang) wArm)))
        pC (list (- (car pA) (* (- (sin ang)) wArm)) (- (cadr pA) (* (cos ang) wArm))))
  (tc:add-line pB pC "TCAD_PIPE_FIT")
  (tc:add-circle pt (* halfOD 1.15) "TCAD_PIPE_FIT")
  (tc:add-text-rot
    (polar pt (+ ang (* 0.5 (tc:pi))) (* halfOD 2.2))
    kind (max (* 55.0 fac) (* 0.55 halfOD)) ang "TCAD_PIPE_TXT"))

(defun tc:pipe-draw-support (pt ang halfOD fac idx / nx ny wArm pL pR)
  (setq nx (- (sin ang)) ny (cos ang)
        wArm (+ halfOD (* 55.0 fac))
        pL (list (+ (car pt) (* nx wArm)) (+ (cadr pt) (* ny wArm)))
        pR (list (- (car pt) (* nx wArm)) (- (cadr pt) (* ny wArm))))
  (tc:add-line pL pR "TCAD_MEP_SUPPORT")
  (tc:add-circle pL (* 20.0 fac) "TCAD_MEP_SUPPORT")
  (tc:add-circle pR (* 20.0 fac) "TCAD_MEP_SUPPORT")
  (tc:add-text (list (+ (car pL) (* nx (* 55.0 fac))) (+ (cadr pL) (* ny (* 55.0 fac))))
    (strcat "P" (itoa idx)) (max (* 50.0 fac) (* 0.5 halfOD)) "MC" "TCAD_MEP_SUPTXT"))

(defun c:TC_MEPROUTE ( / *error* mats dns matIdx dnIdx mode uIdx supSpM
                         m d matName dn od fac halfOD rcPipe
                         totLen elb90 elb45 nTee nWye supCnt
                         keepRouting branchMode pts p pt i j bends bd
                         p1 p2 segL ang nx ny mid dSup supPt
                         barLen btg lines rows fn id act)
  (defun *error* (msg)
    (if (not (wcmatch (strcase (if msg msg "")) "*CANCEL*,*QUIT*,*EXIT*"))
      (princ (strcat "\nTC_MEPROUTE error: " msg)))
    (princ))

  (setq mats '(("PVC-DWV" 4.0) ("PVC Sch40" 4.0) ("PPR PN20" 4.0)
               ("HDPE PN10" 6.0) ("GI / Galvanized" 6.0) ("Black Steel" 6.0) ("Copper Type L" 6.0))
        dns  '((15 21.3 1.8) (20 26.9 1.8) (25 33.7 1.8) (32 42.4 2.4) (40 48.3 2.4)
               (50 60.3 2.4) (65 76.1 3.0) (80 88.9 3.0) (100 114.3 3.0)
               (125 139.7 3.6) (150 168.3 3.6) (200 219.1 3.6) (250 273.0 3.6) (300 323.9 3.6))
        matIdx 1 dnIdx 8 mode "1" uIdx (tc:unit-guess) supSpM 3.0)

  (defun tc:pr-sync ( / recSp)
    (setq recSp (caddr (nth dnIdx dns)))
    (set_tile "sp" (tc:fmt recSp 1)))

  (setq fn
    (tc:dcl-write
      '("tc_meproute : dialog { label = \"[THOMAS-CAD MEP] Continuous Pipe Auto-Router (Curved Elbow)\";"
        " : popup_list { key = \"mat\"; label = \"Material Pipa\"; edit_width = 24; }"
        " : popup_list { key = \"dn\"; label = \"Ukuran DN (mm)\"; edit_width = 16; }"
        " : edit_box { key = \"sp\"; label = \"Jarak Support Standar (m)\"; edit_width = 10; }"
        " : popup_list { key = \"unit\"; label = \"Satuan Gambar CAD\"; edit_width = 18; }"
        " : boxed_radio_row { label = \"Draw Mode\";"
        "  : radio_button { key = \"m0\"; label = \"Single Line\"; }"
        "  : radio_button { key = \"m1\"; label = \"Double Line\"; } }"
        " : text { label = \"Otomatis pasang Curved Elbow R=2.0*OD di belokan, Tee/Wye, & Support.\"; }"
        " ok_cancel; }")))
  (setq id (load_dialog fn))
  (if (and (> id 0) (new_dialog "tc_meproute" id))
    (progn
      (tc:dcl-fill "mat" (mapcar 'car mats))
      (tc:dcl-fill "dn" (mapcar '(lambda (x) (strcat "DN " (itoa (car x)) " (OD " (tc:fmt (cadr x) 1) "mm)")) dns))
      (tc:dcl-fill "unit" '("Millimeter (mm)" "Centimeter (cm)" "Meter (m)"))
      (set_tile "mat" (itoa matIdx)) (set_tile "dn" (itoa dnIdx))
      (set_tile "unit" (itoa uIdx)) (set_tile "m1" "1")
      (tc:pr-sync)
      (action_tile "dn" "(setq dnIdx (atoi $value))(tc:pr-sync)")
      (action_tile "m0" "(setq mode \"0\")")
      (action_tile "m1" "(setq mode \"1\")")
      (action_tile "accept"
        "(setq matIdx (atoi (get_tile \"mat\")) dnIdx (atoi (get_tile \"dn\")) supSpM (max 0.6 (tc:num (get_tile \"sp\") 2.4)) uIdx (atoi (get_tile \"unit\")))(done_dialog 1)")
      (action_tile "cancel" "(done_dialog 0)")
      (setq act (start_dialog))))
  (tc:dcl-cleanup id fn)

  (if (= act 1)
    (progn
      (setq m (nth matIdx mats) d (nth dnIdx dns)
            matName (car m) barLen (cadr m)
            dn (car d) od (cadr d)
            fac (/ 0.001 (tc:unit-factor uIdx))
            halfOD (* 0.5 od fac)
            rcPipe (* 2.0 od fac) ; Long-Radius Elbow R = 2.0 * OD
            totLen 0.0 elb90 0 elb45 0 nTee 0 nWye 0 supCnt 0
            keepRouting t branchMode nil)
      (tc:ensure-layer "TCAD_PIPE" 7)
      (tc:ensure-layer "TCAD_PIPE_CL" 1)
      (tc:ensure-layer "TCAD_PIPE_FIT" 5)
      (tc:ensure-layer "TCAD_PIPE_TXT" 2)
      (tc:ensure-layer "TCAD_MEP_SUPPORT" 1)
      (tc:ensure-layer "TCAD_MEP_SUPTXT" 3)

      (while keepRouting
        (setq pts nil)
        (if (setq p (getpoint (if branchMode
                                (strcat "\nKlik titik cabang " branchMode " pada pipa: ")
                                "\nKlik titik awal jalur pipa: ")))
          (progn
            (setq pts (list p))
            (while (setq pt (getpoint p "\nKlik titik belok/ujung berikutnya (Enter selesai jalur ini): "))
              (setq pts (append pts (list pt)) p pt))))
        (if (>= (length pts) 2)
          (progn
            (if (= branchMode "TEE")
              (progn
                (setq nTee (1+ nTee))
                (tc:pipe-draw-branch (nth 0 pts) (angle (nth 0 pts) (nth 1 pts)) "TEE" halfOD fac)))
            (if (= branchMode "WYE45")
              (progn
                (setq nWye (1+ nWye))
                (tc:pipe-draw-branch (nth 0 pts) (angle (nth 0 pts) (nth 1 pts)) "WYE45" halfOD fac)))

            ;; Hitung semua belokan curved elbow (R = 2.0 * OD)
            (setq bends nil j 1)
            (repeat (max 0 (- (length pts) 2))
              (setq bd (tc:bend-arc-data (nth (1- j) pts) (nth j pts) (nth (1+ j) pts) rcPipe)
                    bends (append bends (list bd))
                    j (1+ j)))
            ;; Gambar tiap curved elbow + socket
            (setq j 1)
            (foreach bd bends
              (if bd
                (progn
                  (tc:add-arc (nth 2 bd) (nth 3 bd) (nth 4 bd) (nth 5 bd) "TCAD_PIPE_CL")
                  (if (= mode "1")
                    (progn
                      (tc:add-arc (nth 2 bd) (+ (nth 3 bd) halfOD) (nth 4 bd) (nth 5 bd) "TCAD_PIPE_FIT")
                      (tc:add-arc (nth 2 bd) (max (* 0.1 halfOD) (- (nth 3 bd) halfOD)) (nth 4 bd) (nth 5 bd) "TCAD_PIPE_FIT")
                      (tc:pipe-socket-line (nth 0 bd) (angle (nth (1- j) pts) (nth j pts)) (* halfOD 1.15) "TCAD_PIPE_FIT")
                      (tc:pipe-socket-line (nth 1 bd) (angle (nth j pts) (nth (1+ j) pts)) (* halfOD 1.15) "TCAD_PIPE_FIT")))
                  (if (> (nth 6 bd) 60.0)
                    (setq elb90 (1+ elb90))
                    (setq elb45 (1+ elb45)))))
              (setq j (1+ j)))

            ;; Gambar segmen lurus ter-trim di T1 & T2
            (setq i 0)
            (repeat (1- (length pts))
              (setq p1 (if (and (> i 0) (nth (1- i) bends)) (nth 1 (nth (1- i) bends)) (nth i pts))
                    p2 (if (and (< i (- (length pts) 2)) (nth i bends)) (nth 0 (nth i bends)) (nth (1+ i) pts))
                    segL (* (distance (nth i pts) (nth (1+ i) pts)) (tc:unit-factor uIdx))
                    totLen (+ totLen segL)
                    ang (angle (nth i pts) (nth (1+ i) pts))
                    nx (* (- (sin ang)) halfOD)
                    ny (* (cos ang) halfOD)
                    mid (list (* 0.5 (+ (car p1) (car p2))) (* 0.5 (+ (cadr p1) (cadr p2)))))
              (if (> (distance p1 p2) 1e-4)
                (progn
                  (tc:add-line p1 p2 "TCAD_PIPE_CL")
                  (if (= mode "1")
                    (tc:add-lwpoly
                      (list (list (+ (car p1) nx) (+ (cadr p1) ny))
                            (list (+ (car p2) nx) (+ (cadr p2) ny))
                            (list (- (car p2) nx) (- (cadr p2) ny))
                            (list (- (car p1) nx) (- (cadr p1) ny)))
                      t "TCAD_PIPE"))))
              (tc:add-text-rot
                (polar mid (+ ang (* 0.5 (tc:pi))) (* halfOD 1.9))
                (strcat matName " DN" (itoa dn) " L=" (tc:fmt segL 2) "m")
                (max (* 0.55 halfOD) (* 65.0 fac)) ang "TCAD_PIPE_TXT")
              ;; Pipe Support otomatis
              (if (> segL 0.6)
                (progn
                  (setq dSup 0.45)
                  (while (< dSup (- segL 0.25))
                    (setq supCnt (1+ supCnt)
                          supPt (polar (nth i pts) ang (/ dSup (tc:unit-factor uIdx))))
                    (tc:pipe-draw-support supPt ang halfOD fac supCnt)
                    (setq dSup (+ dSup supSpM)))))
              (setq i (1+ i)))))
        (initget "Tee Wye Selesai")
        (setq branchMode (getkword "\nTambah cabang atau selesai? [Tee/Wye/Selesai] <Selesai>: "))
        (cond
          ((= branchMode "Tee")   (setq branchMode "TEE"))
          ((= branchMode "Wye")   (setq branchMode "WYE45"))
          (t                      (setq keepRouting nil))))

      (if (> totLen 0.0)
        (progn
          (setq btg (tc:ceil (/ totLen barLen))
                lines (list (strcat "Pipa " matName " DN" (itoa dn) " (OD " (tc:fmt od 1) " mm)  |  Jarak Support: " (tc:fmt supSpM 1) " m")
                            "----------------------------------------------------------------"
                            (strcat "Panjang Total Pipa  : " (tc:fmt totLen 2) " m'  (" (itoa btg) " btg @" (tc:fmt barLen 0) "m)")
                            (strcat "Elbow 90 deg (LR)   : " (itoa elb90) " bh")
                            (strcat "Elbow 45 deg        : " (itoa elb45) " bh")
                            (strcat "Tee Cabang          : " (itoa nTee) " bh")
                            (strcat "Wye 45 deg Cabang   : " (itoa nWye) " bh")
                            (strcat "Pipe Hanger/Clamp   : " (itoa supCnt) " set  (Rod M10: " (itoa (tc:ceil (/ (* supCnt 1.5) 3.0))) " btg @3m | Dynabolt: " (itoa supCnt) " bh)"))
                rows (list (list (strcat "Pipa " matName " DN" (itoa dn)) (tc:fmt totLen 2) "m'")
                           (list (strcat "Pipa Batangan (@" (tc:fmt barLen 0) "m)") (itoa btg) "btg")
                           (list "Elbow 90 deg (LR)" (itoa elb90) "bh")
                           (list "Elbow 45 deg" (itoa elb45) "bh")
                           (list "Tee Cabang" (itoa nTee) "bh")
                           (list "Wye 45 deg Cabang" (itoa nWye) "bh")
                           (list "Pipe Hanger / Clamp" (itoa supCnt) "set")
                           (list "Longdrat M10 (@3m)" (itoa (tc:ceil (/ (* supCnt 1.5) 3.0))) "btg")
                           (list "Dynabolt M10" (itoa supCnt) "bh")))
          (tc:show-report "MEP - BOM Pipe Auto-Routing" lines '("Item Material" "Jumlah" "Satuan") rows "MEP_Pipe_Route_BOM")))))
  (princ))

;;; ---------- 6. TC_MEPPUMP: Pump Head, kW & NPSHa Calculator ----
(defun c:TC_MEPPUMP ( / *error* qLpm hStat hFric hResid effPct suctLift
                        qM3s qM3h tdh hydKw shaftKw motKw npsha statusN
                        lines rows fn id act)
  (defun *error* (msg)
    (if (not (wcmatch (strcase (if msg msg "")) "*CANCEL*,*QUIT*,*EXIT*"))
      (princ (strcat "\nTC_MEPPUMP error: " msg)))
    (princ))

  (setq qLpm 250.0 hStat 24.0 hFric 6.5 hResid 15.0 effPct 65.0 suctLift 2.0)
  (setq fn
    (tc:dcl-write
      '("tc_meppump : dialog { label = \"[THOMAS-CAD MEP] Pump TDH, Daya Motor & NPSHa Cavitation\";"
        " : edit_box { key = \"q\"; label = \"Debit Pompa Q (LPM)\"; edit_width = 12; }"
        " : edit_box { key = \"hs\"; label = \"Static Head / Beda Tinggi (m)\"; edit_width = 12; }"
        " : edit_box { key = \"hf\"; label = \"Friction + Fitting Loss (m)\"; edit_width = 12; }"
        " : edit_box { key = \"hr\"; label = \"Residual Pressure Head (m, 1 bar=10.2m)\"; edit_width = 12; }"
        " : edit_box { key = \"eff\"; label = \"Efisiensi Pompa (%)\"; edit_width = 12; }"
        " : edit_box { key = \"sl\"; label = \"Suction Lift + Loss Hisap (m, - jika flooded)\"; edit_width = 12; }"
        " ok_cancel; }")))
  (setq id (load_dialog fn))
  (if (and (> id 0) (new_dialog "tc_meppump" id))
    (progn
      (set_tile "q" (tc:fmt qLpm 1)) (set_tile "hs" (tc:fmt hStat 1))
      (set_tile "hf" (tc:fmt hFric 1)) (set_tile "hr" (tc:fmt hResid 1))
      (set_tile "eff" (tc:fmt effPct 1)) (set_tile "sl" (tc:fmt suctLift 1))
      (action_tile "accept"
        "(setq qLpm (max 1.0 (tc:num (get_tile \"q\") 250.0)) hStat (max 0.0 (tc:num (get_tile \"hs\") 24.0)) hFric (max 0.0 (tc:num (get_tile \"hf\") 6.5)) hResid (max 0.0 (tc:num (get_tile \"hr\") 15.0)) effPct (tc:clamp (tc:num (get_tile \"eff\") 65.0) 20.0 95.0) suctLift (tc:num (get_tile \"sl\") 2.0))(done_dialog 1)")
      (action_tile "cancel" "(done_dialog 0)")
      (setq act (start_dialog))))
  (tc:dcl-cleanup id fn)

  (if (= act 1)
    (progn
      (setq qM3s (/ qLpm 60000.0)
            qM3h (/ (* qLpm 60.0) 1000.0)
            tdh  (+ hStat hFric hResid)
            hydKw (/ (* qM3h tdh 9.81) 3600.0)
            shaftKw (/ hydKw (/ effPct 100.0))
            motKw (* shaftKw 1.15) ; +15% motor margin
            ;; Atmosfer 10.33m - Pv(30C ~0.43m) - suction lift/loss
            npsha (- 10.33 0.43 suctLift)
            statusN (cond ((>= npsha 4.0) "AMAN (Bebas Kavitasi)")
                          ((>= npsha 2.5) "HATI-HATI (Cek NPSHr Pabrikan)")
                          (t "RISIKO KAVITASI! Gunakan Flooded Suction")))
      (setq lines
        (list (strcat "Debit : " (tc:fmt qLpm 1) " LPM  (" (tc:fmt qM3h 2) " m3/h | " (tc:fmt (* qM3s 1000.0) 2) " L/s)")
              "----------------------------------------------------------------"
              (strcat "Total Dynamic Head (TDH) : " (tc:fmt tdh 2) " m  (" (tc:fmt (/ tdh 10.2) 2) " bar)")
              (strcat "Hydraulic Power          : " (tc:fmt hydKw 2) " kW")
              (strcat "Shaft Power (eff " (tc:fmt effPct 0) "%)    : " (tc:fmt shaftKw 2) " kW")
              (strcat "Rekomendasi Motor (+15%) : " (tc:fmt motKw 2) " kW  (~" (tc:fmt (* motKw 1.341) 1) " HP)")
              (strcat "NPSHa (30 deg C)         : " (tc:fmt npsha 2) " m  -> " statusN)))
      (setq rows
        (list (list "Debit Pompa" (tc:fmt qLpm 1) "LPM")
              (list "Total Dynamic Head (TDH)" (tc:fmt tdh 2) "m")
              (list "Tekanan Ekuivalen" (tc:fmt (/ tdh 10.2) 2) "bar")
              (list "Shaft Power" (tc:fmt shaftKw 2) "kW")
              (list "Motor Rekomendasi (+15%)" (tc:fmt motKw 2) "kW")
              (list "NPSHa" (tc:fmt npsha 2) statusN)))
      (tc:show-report "MEP - Pump TDH, Daya & NPSHa" lines '("Parameter" "Nilai" "Satuan") rows "MEP_Pump_Calc")))
  (princ))

(princ)
