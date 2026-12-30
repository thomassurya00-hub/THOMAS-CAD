;;; ---------------------------------------------------------------
;;; TCAD_QSRAB.lsp - Analisa Harga Satuan (AHS SNI / AHSP PUPR)
;;;                  dan Generator BOQ / BOM / RAB Lengkap
;;; Commands  : TC_QSAHS, TC_QSRAB
;;; Compatible: AutoCAD 2018-2026 (Windows)
;;; ---------------------------------------------------------------
(vl-load-com)

;;; ---------- Database Standar AHSP SNI / Permen PUPR ------------
;; Format: (kode nama_pekerjaan satuan profit_%
;;          ((kategori uraian satuan koef harga_default) ...))
(defun tc:ahsp-db ()
  (list
    (list "A.2.3.1.1" "Galian Tanah Biasa Sedalam 1 m" "m3" 10.0
      '(("UPAH" "Pekerja" "OH" 0.750 135000.0)
        ("UPAH" "Mandor"  "OH" 0.025 185000.0)))
    (list "A.2.3.1.11" "Urugan Pasir Bawah Pondasi / Lantai" "m3" 10.0
      '(("BAHAN" "Pasir Urug" "m3" 1.200 260000.0)
        ("UPAH"  "Pekerja"    "OH" 0.300 135000.0)
        ("UPAH"  "Mandor"     "OH" 0.010 185000.0)))
    (list "A.4.1.1.4" "Beton Lantai Kerja K-100 (fc' 8.3 MPa)" "m3" 10.0
      '(("BAHAN" "Semen Portland" "kg"    247.0  1500.0)
        ("BAHAN" "Pasir Beton"    "m3"    0.621 320000.0)
        ("BAHAN" "Batu Pecah 2/3" "m3"    0.740 340000.0)
        ("BAHAN" "Air Kerja"      "liter" 215.0    50.0)
        ("UPAH"  "Pekerja"        "OH"    1.200 135000.0)
        ("UPAH"  "Tukang Batu"    "OH"    0.200 165000.0)
        ("UPAH"  "Kepala Tukang"  "OH"    0.020 180000.0)
        ("UPAH"  "Mandor"         "OH"    0.060 185000.0)))
    (list "A.4.1.1.7" "Beton Struktur K-225 (fc' 18.7 MPa)" "m3" 10.0
      '(("BAHAN" "Semen Portland" "kg"    371.0  1500.0)
        ("BAHAN" "Pasir Beton"    "m3"    0.499 320000.0)
        ("BAHAN" "Batu Pecah 2/3" "m3"    0.776 340000.0)
        ("BAHAN" "Air Kerja"      "liter" 215.0    50.0)
        ("UPAH"  "Pekerja"        "OH"    1.650 135000.0)
        ("UPAH"  "Tukang Batu"    "OH"    0.275 165000.0)
        ("UPAH"  "Kepala Tukang"  "OH"    0.028 180000.0)
        ("UPAH"  "Mandor"         "OH"    0.083 185000.0)))
    (list "A.4.1.1.8" "Beton Struktur K-250 (fc' 20.8 MPa)" "m3" 10.0
      '(("BAHAN" "Semen Portland" "kg"    384.0  1500.0)
        ("BAHAN" "Pasir Beton"    "m3"    0.494 320000.0)
        ("BAHAN" "Batu Pecah 2/3" "m3"    0.770 340000.0)
        ("BAHAN" "Air Kerja"      "liter" 215.0    50.0)
        ("UPAH"  "Pekerja"        "OH"    1.650 135000.0)
        ("UPAH"  "Tukang Batu"    "OH"    0.275 165000.0)
        ("UPAH"  "Kepala Tukang"  "OH"    0.028 180000.0)
        ("UPAH"  "Mandor"         "OH"    0.083 185000.0)))
    (list "A.4.1.1.10" "Beton Struktur K-300 (fc' 24.9 MPa)" "m3" 10.0
      '(("BAHAN" "Semen Portland" "kg"    413.0  1500.0)
        ("BAHAN" "Pasir Beton"    "m3"    0.486 320000.0)
        ("BAHAN" "Batu Pecah 2/3" "m3"    0.756 340000.0)
        ("BAHAN" "Air Kerja"      "liter" 215.0    50.0)
        ("UPAH"  "Pekerja"        "OH"    1.650 135000.0)
        ("UPAH"  "Tukang Batu"    "OH"    0.275 165000.0)
        ("UPAH"  "Kepala Tukang"  "OH"    0.028 180000.0)
        ("UPAH"  "Mandor"         "OH"    0.083 185000.0)))
    (list "A.4.1.1.17" "Pembesian 1 kg Besi Polos / Ulir" "kg" 10.0
      '(("BAHAN" "Besi Beton (Polos/Ulir)" "kg" 1.050 14500.0)
        ("BAHAN" "Kawat Beton / Bendrat"   "kg" 0.015 22000.0)
        ("UPAH"  "Pekerja"                 "OH" 0.007 135000.0)
        ("UPAH"  "Tukang Besi"             "OH" 0.007 165000.0)
        ("UPAH"  "Kepala Tukang"           "OH" 0.0007 180000.0)
        ("UPAH"  "Mandor"                  "OH" 0.0004 185000.0)))
    (list "A.4.1.1.23" "Bekisting Balok / Kolom (2x Pakai)" "m2" 10.0
      '(("BAHAN" "Kayu Kelas III / Kaso"   "m3"  0.040 2800000.0)
        ("BAHAN" "Paku 5-12 cm"            "kg"  0.400 22000.0)
        ("BAHAN" "Minyak Bekisting"        "ltr" 0.200 25000.0)
        ("BAHAN" "Plywood Tebal 9 mm"      "lbr" 0.350 135000.0)
        ("UPAH"  "Pekerja"                 "OH"  0.660 135000.0)
        ("UPAH"  "Tukang Kayu"             "OH"  0.330 165000.0)
        ("UPAH"  "Kepala Tukang"           "OH"  0.033 180000.0)
        ("UPAH"  "Mandor"                  "OH"  0.033 185000.0)))
    (list "A.4.4.1.9" "Pasangan Dinding Bata Merah 1:4" "m2" 10.0
      '(("BAHAN" "Bata Merah"     "bh" 70.0   950.0)
        ("BAHAN" "Semen Portland" "kg" 11.50  1500.0)
        ("BAHAN" "Pasir Pasang"   "m3" 0.043 310000.0)
        ("UPAH"  "Pekerja"        "OH" 0.300 135000.0)
        ("UPAH"  "Tukang Batu"    "OH" 0.100 165000.0)
        ("UPAH"  "Kepala Tukang"  "OH" 0.010 180000.0)
        ("UPAH"  "Mandor"         "OH" 0.015 185000.0)))
    (list "A.4.4.1.25" "Pasangan Bata Ringan / Hebel 10 cm" "m2" 10.0
      '(("BAHAN" "Bata Ringan 10x20x60" "m3" 0.105 780000.0)
        ("BAHAN" "Mortar Perekat Instan" "kg" 4.200 3200.0)
        ("UPAH"  "Pekerja"               "OH" 0.180 135000.0)
        ("UPAH"  "Tukang Batu"           "OH" 0.090 165000.0)
        ("UPAH"  "Mandor"                "OH" 0.009 185000.0)))
    (list "A.4.4.2.4" "Plesteran 1SP : 4PP Tebal 15 mm" "m2" 10.0
      '(("BAHAN" "Semen Portland" "kg" 6.240 1500.0)
        ("BAHAN" "Pasir Pasang"   "m3" 0.024 310000.0)
        ("UPAH"  "Pekerja"        "OH" 0.300 135000.0)
        ("UPAH"  "Tukang Batu"    "OH" 0.150 165000.0)
        ("UPAH"  "Kepala Tukang"  "OH" 0.015 180000.0)
        ("UPAH"  "Mandor"         "OH" 0.015 185000.0)))
    (list "A.4.4.2.27" "Pekerjaan Acian Dinding" "m2" 10.0
      '(("BAHAN" "Semen Portland" "kg" 3.250 1500.0)
        ("UPAH"  "Pekerja"        "OH" 0.200 135000.0)
        ("UPAH"  "Tukang Batu"    "OH" 0.100 165000.0)
        ("UPAH"  "Kepala Tukang"  "OH" 0.010 180000.0)
        ("UPAH"  "Mandor"         "OH" 0.010 185000.0)))
    (list "A.4.4.3.35" "Pasang Granit Tile 60x60 cm" "m2" 10.0
      '(("BAHAN" "Granit 60x60 cm" "m2" 1.050 185000.0)
        ("BAHAN" "Semen Portland"  "kg" 9.800 1500.0)
        ("BAHAN" "Pasir Pasang"    "m3" 0.045 310000.0)
        ("BAHAN" "Semen Warna/Nat" "kg" 1.300 18000.0)
        ("UPAH"  "Pekerja"         "OH" 0.620 135000.0)
        ("UPAH"  "Tukang Batu"     "OH" 0.350 165000.0)
        ("UPAH"  "Kepala Tukang"   "OH" 0.035 180000.0)
        ("UPAH"  "Mandor"          "OH" 0.031 185000.0)))
    (list "A.4.7.1.10" "Pengecatan Dinding Baru (1 Plamir+2 Cat)" "m2" 10.0
      '(("BAHAN" "Plamir Tembok"  "kg" 0.100 28000.0)
        ("BAHAN" "Cat Dasar"      "kg" 0.100 45000.0)
        ("BAHAN" "Cat Penutup 2x" "kg" 0.260 65000.0)
        ("UPAH"  "Pekerja"        "OH" 0.020 135000.0)
        ("UPAH"  "Tukang Cat"     "OH" 0.063 165000.0)
        ("UPAH"  "Kepala Tukang"  "OH" 0.0063 180000.0)
        ("UPAH"  "Mandor"         "OH" 0.003 185000.0)))
    (list "A.4.5.1.7" "Plafon Gypsum 9mm + Rangka Hollow" "m2" 10.0
      '(("BAHAN" "Gypsumboard 9mm (1.2x2.4)" "lbr" 0.364 82000.0)
        ("BAHAN" "Rangka Hollow 40x40/20x40" "m'"  4.200 16500.0)
        ("BAHAN" "Sekrup & Compound"         "ls"  1.000 12000.0)
        ("UPAH"  "Pekerja"                   "OH"  0.150 135000.0)
        ("UPAH"  "Tukang Kayu/Plafon"        "OH"  0.150 165000.0)
        ("UPAH"  "Mandor"                    "OH"  0.008 185000.0)))
    (list "A.5.1.1.29" "Pipa PVC AW DN 100 (4 inch) Terpasang" "m'" 10.0
      '(("BAHAN" "Pipa PVC AW DN100"    "m'" 1.200 95000.0)
        ("BAHAN" "Lem, Fitting & Support" "ls" 1.000 33250.0)
        ("UPAH"  "Pekerja"              "OH" 0.081 135000.0)
        ("UPAH"  "Tukang Pipa"          "OH" 0.135 165000.0)
        ("UPAH"  "Mandor"               "OH" 0.004 185000.0)))
    (list "A.MEP.DUCT" "Ducting BJLS 60 Lengkap Support" "m2" 12.0
      '(("BAHAN" "Pelat BJLS 60 + Flange" "m2" 1.150 135000.0)
        ("BAHAN" "Hanger Rod & Siku"     "ls" 1.000 32000.0)
        ("BAHAN" "Sealant & Baut"        "ls" 1.000 15000.0)
        ("UPAH"  "Pekerja"               "OH" 0.250 135000.0)
        ("UPAH"  "Tukang Ducting"        "OH" 0.350 175000.0)
        ("UPAH"  "Mandor"                "OH" 0.015 185000.0)))
    (list "A.MEP.LMP" "Instalasi Titik Lampu Kabel NYM 3x2.5mm2" "titik" 10.0
      '(("BAHAN" "Kabel NYM 3x2.5 mm2"   "m'" 12.00 14500.0)
        ("BAHAN" "Conduit PVC 20mm + T-Dus" "ls" 1.00 28000.0)
        ("UPAH"  "Tukang Listrik"        "OH" 0.350 175000.0)
        ("UPAH"  "Pembantu Tukang"       "OH" 0.200 135000.0)))))

;;; Hitung harga satuan satu entri AHSP: (totBahan totUpah totDasar overhead hsp)
(defun tc:ahsp-calc (entry profPct / totB totU totD ov hsp)
  (setq totB 0.0 totU 0.0)
  (foreach comp (nth 4 entry)
    (if (= (car comp) "BAHAN")
      (setq totB (+ totB (* (nth 3 comp) (nth 4 comp))))
      (setq totU (+ totU (* (nth 3 comp) (nth 4 comp))))))
  (setq totD (+ totB totU)
        ov (* totD (/ profPct 100.0))
        hsp (+ totD ov))
  (list totB totU totD ov hsp))

;;; ---------- 1. TC_QSAHS: Analisa Harga Satuan Pekerjaan SNI ----
(defun c:TC_QSAHS ( / *error* db idx wageMult matMult profPct entry res
                      totB totU totD ov hsp adjB adjU adjD adjOv adjHsp
                      lines rows fn id act)
  (defun *error* (msg)
    (if (not (wcmatch (strcase (if msg msg "")) "*CANCEL*,*QUIT*,*EXIT*"))
      (princ (strcat "\nTC_QSAHS error: " msg)))
    (princ))

  (setq db (tc:ahsp-db) idx 3 wageMult 1.0 matMult 1.0 profPct 10.0)
  (setq fn
    (tc:dcl-write
      '("tc_qsahs : dialog { label = \"[THOMAS-CAD QS] Analisa Harga Satuan Pekerjaan (AHSP SNI / PUPR)\";"
        " : popup_list { key = \"item\"; label = \"Pilih Item Pekerjaan\"; edit_width = 48; }"
        " : edit_box { key = \"wm\"; label = \"Faktor Penyesuaian Upah (1.0 = Standar)\"; edit_width = 10; }"
        " : edit_box { key = \"mm\"; label = \"Faktor Penyesuaian Bahan (1.0 = Standar)\"; edit_width = 10; }"
        " : edit_box { key = \"prof\"; label = \"Overhead & Profit (%)\"; edit_width = 10; }"
        " ok_cancel; }")))
  (setq id (load_dialog fn))
  (if (and (> id 0) (new_dialog "tc_qsahs" id))
    (progn
      (tc:dcl-fill "item"
        (mapcar '(lambda (x) (strcat (nth 0 x) " - " (nth 1 x) " (" (nth 2 x) ")")) db))
      (set_tile "item" (itoa idx))
      (set_tile "wm" (tc:fmt wageMult 2)) (set_tile "mm" (tc:fmt matMult 2))
      (set_tile "prof" (tc:fmt profPct 1))
      (action_tile "accept"
        "(setq idx (atoi (get_tile \"item\")) wageMult (max 0.1 (tc:num (get_tile \"wm\") 1.0)) matMult (max 0.1 (tc:num (get_tile \"mm\") 1.0)) profPct (max 0.0 (tc:num (get_tile \"prof\") 10.0)))(done_dialog 1)")
      (action_tile "cancel" "(done_dialog 0)")
      (setq act (start_dialog))))
  (tc:dcl-cleanup id fn)

  (if (= act 1)
    (progn
      (setq entry (nth idx db)
            totB 0.0 totU 0.0 rows nil
            lines (list (strcat (nth 0 entry) " : " (nth 1 entry) "  [Satuan: " (nth 2 entry) "]")
                        "----------------------------------------------------------------"))
      (foreach c (nth 4 entry)
        (setq adjB (if (= (car c) "BAHAN") (* (nth 4 c) matMult) (* (nth 4 c) wageMult))
              adjD (* (nth 3 c) adjB))
        (if (= (car c) "BAHAN") (setq totB (+ totB adjD)) (setq totU (+ totU adjD)))
        (setq rows (append rows
                     (list (list (nth 0 c) (nth 1 c) (nth 2 c)
                                 (tc:fmt (nth 3 c) 4) (tc:fmt adjB 0) (tc:fmt adjD 0))))
              lines (append lines
                      (list (strcat "[" (nth 0 c) "] " (nth 1 c) " | "
                                    (tc:fmt (nth 3 c) 4) " " (nth 2 c) " x Rp " (tc:fmt adjB 0)
                                    " = Rp " (tc:fmt adjD 0))))))
      (setq totD (+ totB totU)
            ov (* totD (/ profPct 100.0))
            hsp (+ totD ov))
      (setq lines (append lines
                    (list "----------------------------------------------------------------"
                          (strcat "A. Jumlah Tenaga Kerja (Upah) : Rp " (tc:fmt totU 0))
                          (strcat "B. Jumlah Harga Bahan         : Rp " (tc:fmt totB 0))
                          (strcat "C. Jumlah Dasar (A + B)       : Rp " (tc:fmt totD 0))
                          (strcat "D. Overhead & Profit (" (tc:fmt profPct 1) "%)  : Rp " (tc:fmt ov 0))
                          (strcat "E. HARGA SATUAN PEKERJAAN     : Rp " (tc:fmt hsp 0) " / " (nth 2 entry)))))
      (setq rows (append rows
                   (list (list "SUBTOTAL" "Jumlah Tenaga Kerja (A)" "-" "-" "-" (tc:fmt totU 0))
                         (list "SUBTOTAL" "Jumlah Harga Bahan (B)" "-" "-" "-" (tc:fmt totB 0))
                         (list "OVERHEAD" (strcat "Profit (" (tc:fmt profPct 1) "%)") "-" "-" "-" (tc:fmt ov 0))
                         (list "TOTAL HSP" (strcat "Harga Satuan / " (nth 2 entry)) "-" "-" "-" (tc:fmt hsp 0)))))
      (tc:show-report
        (strcat "AHS " (nth 0 entry) " - " (nth 1 entry))
        lines
        '("Kat" "Uraian Komponen" "Sat" "Koef" "Harga Satuan" "Jumlah (Rp)")
        rows
        "QS_AHS_Analisa")))
  (princ))

;;; ---------- 2. TC_QSRAB: BOQ, BOM & RAB Builder Multi-Item -----
(defun c:TC_QSRAB ( / *error* db idx divList divIdx desc unit vol hsp ppnPct
                      items fn id act entry calc ss i e fac a l qty
                      totAll ppnVal grandTot byDiv rows lines)
  (defun *error* (msg)
    (if (not (wcmatch (strcase (if msg msg "")) "*CANCEL*,*QUIT*,*EXIT*"))
      (princ (strcat "\nTC_QSRAB error: " msg)))
    (princ))

  (setq db (tc:ahsp-db)
        divList '("I. PEK. PERSIAPAN & TANAH" "II. PEK. STRUKTUR" "III. PEK. ARSITEKTUR" "IV. PEK. MEP")
        idx 3 divIdx 1
        entry (nth idx db)
        desc (nth 1 entry)
        unit (nth 2 entry)
        calc (tc:ahsp-calc entry 10.0)
        hsp (nth 4 calc)
        vol 10.0 ppnPct 11.0 items nil)

  (defun tc:rab-list ( / out)
    (setq out nil)
    (foreach it items
      (setq out (append out
                  (list (strcat (nth 0 it) " | " (nth 1 it) " | " (tc:fmt (nth 3 it) 2) " " (nth 2 it)
                                " x Rp " (tc:fmt (nth 4 it) 0) " = Rp " (tc:fmt (nth 5 it) 0))))))
    (if out out '("(Belum ada item RAB. Pilih AHSP atau isi manual lalu klik '+ Tambah ke RAB'.)")))

  (setq fn
    (tc:dcl-write
      '("tc_qsrab : dialog { label = \"[THOMAS-CAD QS] Generator BOQ, BOM & RAB (AHSP Terintegrasi)\";"
        " : row {"
        "  : boxed_column { label = \"Tambah Item Pekerjaan\"; width = 46;"
        "   : popup_list { key = \"div\"; label = \"Divisi\"; edit_width = 30; }"
        "   : popup_list { key = \"ahsp\"; label = \"Template AHSP\"; edit_width = 34; }"
        "   : edit_box { key = \"desc\"; label = \"Uraian\"; edit_width = 34; }"
        "   : edit_box { key = \"unit\"; label = \"Satuan\"; edit_width = 10; }"
        "   : edit_box { key = \"vol\"; label = \"Volume\"; edit_width = 12; }"
        "   : edit_box { key = \"hsp\"; label = \"Harga Satuan (Rp)\"; edit_width = 14; } }"
        "  : boxed_column { label = \"Opsi\"; width = 26;"
        "   : button { key = \"cadlen\"; label = \"Ambil Panjang CAD (m)\"; }"
        "   : button { key = \"cadarea\"; label = \"Ambil Luas CAD (m2)\"; }"
        "   : button { key = \"cadblk\"; label = \"Ambil Jml Blok CAD\"; }"
        "   : edit_box { key = \"ppn\"; label = \"PPN (%)\"; edit_width = 8; } } }"
        " : row {"
        "  : button { key = \"add\"; label = \"+ Tambah ke RAB\"; is_default = true; }"
        "  : button { key = \"del\"; label = \"Hapus Terakhir\"; }"
        "  : button { key = \"clr\"; label = \"Kosongkan\"; } }"
        " : boxed_column { label = \"Daftar Item BOQ / RAB\";"
        "  : list_box { key = \"lst\"; width = 76; height = 9; } }"
        " : row {"
        "  : button { key = \"rep\"; label = \"Generate Tabel RAB -> CAD / CSV\"; }"
        "  : button { key = \"cancel\"; label = \"Tutup\"; is_cancel = true; } } }")))

  (setq act 9)
  (while (member act '(9 3 4 5))
    (setq id (load_dialog fn))
    (if (and (> id 0) (new_dialog "tc_qsrab" id))
      (progn
        (tc:dcl-fill "div" divList)
        (tc:dcl-fill "ahsp" (mapcar '(lambda (x) (strcat (nth 0 x) " - " (nth 1 x))) db))
        (set_tile "div" (itoa divIdx)) (set_tile "ahsp" (itoa idx))
        (set_tile "desc" desc) (set_tile "unit" unit)
        (set_tile "vol" (tc:fmt vol 2)) (set_tile "hsp" (tc:fmt hsp 0))
        (set_tile "ppn" (tc:fmt ppnPct 1))
        (tc:dcl-fill "lst" (tc:rab-list))
        (action_tile "ahsp"
          (strcat "(setq idx (atoi $value) entry (nth idx db) desc (nth 1 entry) unit (nth 2 entry)"
                  " hsp (nth 4 (tc:ahsp-calc entry 10.0)))"
                  "(set_tile \"desc\" desc)(set_tile \"unit\" unit)(set_tile \"hsp\" (tc:fmt hsp 0))"))
        (action_tile "div" "(setq divIdx (atoi $value))")
        (action_tile "cadlen"  "(setq desc (get_tile \"desc\") unit \"m'\" hsp (tc:num (get_tile \"hsp\") 0.0))(done_dialog 3)")
        (action_tile "cadarea" "(setq desc (get_tile \"desc\") unit \"m2\" hsp (tc:num (get_tile \"hsp\") 0.0))(done_dialog 4)")
        (action_tile "cadblk"  "(setq desc (get_tile \"desc\") unit \"unit\" hsp (tc:num (get_tile \"hsp\") 0.0))(done_dialog 5)")
        (action_tile "add"
          (strcat "(setq desc (get_tile \"desc\") unit (get_tile \"unit\")"
                  " vol (max 0.0 (tc:num (get_tile \"vol\") 0.0))"
                  " hsp (max 0.0 (tc:num (get_tile \"hsp\") 0.0)))"
                  "(setq items (append items (list (list (nth divIdx divList) desc unit vol hsp (* vol hsp)))))"
                  "(tc:dcl-fill \"lst\" (tc:rab-list))"))
        (action_tile "del" "(if items (setq items (reverse (cdr (reverse items)))))(tc:dcl-fill \"lst\" (tc:rab-list))")
        (action_tile "clr" "(setq items nil)(tc:dcl-fill \"lst\" (tc:rab-list))")
        (action_tile "rep" "(setq ppnPct (max 0.0 (tc:num (get_tile \"ppn\") 11.0)))(done_dialog 2)")
        (action_tile "cancel" "(done_dialog 0)")
        (setq act (start_dialog))))
    (if (> id 0) (vl-catch-all-apply 'unload_dialog (list id)))

    (cond
      ((= act 3)
       (princ "\nPilih garis/polyline untuk ambil panjang total: ")
       (if (setq ss (ssget '((0 . "LINE,LWPOLYLINE,POLYLINE,ARC,SPLINE,CIRCLE"))))
         (progn
           (setq fac (tc:unit-factor (tc:unit-guess)) i 0 vol 0.0)
           (repeat (sslength ss)
             (if (setq l (tc:ent-length (ssname ss i))) (setq vol (+ vol (* l fac))))
             (setq i (1+ i))))))
      ((= act 4)
       (princ "\nPilih polyline tertutup/hatch untuk ambil luas total: ")
       (if (setq ss (ssget '((0 . "LWPOLYLINE,POLYLINE,CIRCLE,ELLIPSE,HATCH,REGION"))))
         (progn
           (setq fac (tc:unit-factor (tc:unit-guess)) i 0 vol 0.0)
           (repeat (sslength ss)
             (if (setq a (tc:ent-area (ssname ss i))) (setq vol (+ vol (* a fac fac))))
             (setq i (1+ i))))))
      ((= act 5)
       (princ "\nPilih blok untuk hitung jumlah unit: ")
       (if (setq ss (ssget '((0 . "INSERT"))))
         (setq vol (float (sslength ss)))))))
  (if (and fn (findfile fn)) (vl-file-delete fn))

  (if (and (= act 2) items)
    (progn
      (setq totAll 0.0 byDiv nil rows nil lines nil)
      (foreach it items
        (setq totAll (+ totAll (nth 5 it))
              byDiv (tc:assoc-add (nth 0 it) (nth 5 it) byDiv)))
      (setq ppnVal (* totAll (/ ppnPct 100.0))
            grandTot (+ totAll ppnVal)
            i 1)
      (foreach it items
        (setq rows (append rows
                     (list (list (itoa i) (nth 0 it) (nth 1 it) (nth 2 it)
                                 (tc:fmt (nth 3 it) 2) (tc:fmt (nth 4 it) 0)
                                 (tc:fmt (nth 5 it) 0)
                                 (tc:fmt (if (> totAll 0.0) (* 100.0 (/ (nth 5 it) totAll)) 0.0) 1))))
              lines (append lines
                      (list (strcat (itoa i) ". [" (nth 0 it) "] " (nth 1 it) " | "
                                    (tc:fmt (nth 3 it) 2) " " (nth 2 it) " x Rp " (tc:fmt (nth 4 it) 0)
                                    " = Rp " (tc:fmt (nth 5 it) 0))))
              i (1+ i)))
      (setq lines (append lines (list "----------------------------------------------------------------"
                                      "REKAP PER DIVISI:")))
      (foreach dv byDiv
        (setq lines (append lines
                      (list (strcat "  " (car dv) " : Rp " (tc:fmt (cdr dv) 0)
                                    " (" (tc:fmt (if (> totAll 0.0) (* 100.0 (/ (cdr dv) totAll)) 0.0) 1) "%)")))))
      (setq lines (append lines
                    (list "----------------------------------------------------------------"
                          (strcat "SUBTOTAL PEKERJAAN : Rp " (tc:fmt totAll 0))
                          (strcat "PPN (" (tc:fmt ppnPct 1) "%)        : Rp " (tc:fmt ppnVal 0))
                          (strcat "GRAND TOTAL RAB    : Rp " (tc:fmt grandTot 0))))
            rows (append rows
                   (list (list "-" "-" "SUBTOTAL PEKERJAAN" "-" "-" "-" (tc:fmt totAll 0) "100.0")
                         (list "-" "-" (strcat "PPN " (tc:fmt ppnPct 1) "%") "-" "-" "-" (tc:fmt ppnVal 0) "-")
                         (list "-" "-" "GRAND TOTAL RAB" "-" "-" "-" (tc:fmt grandTot 0) "-"))))
      (tc:show-report
        "QS - Rencana Anggaran Biaya (RAB & BOQ)"
        lines
        '("No" "Divisi" "Uraian Pekerjaan" "Sat" "Vol" "Harga Satuan" "Jumlah (Rp)" "Bobot(%)")
        rows
        "QS_RAB_BOQ")))
  (princ))

;;; ---------- 3. TC_AUTOBOM: Master Auto-BOM Seluruh Gambar ------
(defun c:TC_AUTOBOM ( / *error* uFac ss i e ed typ lay l a
                        ductL ductC pipeL pipeC supC lightC sprC wallL roomA symC
                        lines rows)
  (defun *error* (msg)
    (if (not (wcmatch (strcase (if msg msg "")) "*CANCEL*,*QUIT*,*EXIT*"))
      (princ (strcat "\nTC_AUTOBOM error: " msg)))
    (princ))

  (setq uFac (tc:unit-factor (tc:unit-guess))
        ss (ssget "_X" (list (cons 410 (getvar "CTAB"))))
        ductL 0.0 ductC 0 pipeL 0.0 pipeC 0 supC 0 lightC 0 sprC 0 wallL 0.0 roomA 0.0 symC 0)
  (if (not ss)
    (alert "Tidak ada objek di tab gambar aktif.")
    (progn
      (setq i 0)
      (repeat (sslength ss)
        (setq e (ssname ss i) i (1+ i)
              ed (entget e)
              typ (cdr (assoc 0 ed))
              lay (strcase (cdr (assoc 8 ed))))
        (cond
          ((= lay "TCAD_MEP_DUCT_CL")
           (if (setq l (tc:ent-length e)) (setq ductL (+ ductL (* l uFac)) ductC (1+ ductC))))
          ((= lay "TCAD_PIPE_CL")
           (if (setq l (tc:ent-length e)) (setq pipeL (+ pipeL (* l uFac)) pipeC (1+ pipeC))))
          ((and (= lay "TCAD_MEP_SUPPORT") (= typ "LINE"))
           (setq supC (1+ supC)))
          ((and (= lay "TCAD_MEP_LIGHT") (= typ "CIRCLE"))
           (setq lightC (1+ lightC)))
          ((and (= lay "TCAD_MEP_FIRE") (= typ "CIRCLE"))
           (setq sprC (1+ sprC)))
          ((and (= lay "TCAD_ARC_WALL") (= typ "LWPOLYLINE"))
           (if (setq l (tc:ent-length e)) (setq wallL (+ wallL (* 0.5 l uFac)))))
          ((and (= lay "TCAD_QS_AREA") (setq a (tc:ent-area e)))
           (setq roomA (+ roomA (* a uFac uFac))))
          ((and (= lay "TCAD_SYMBOLS") (= typ "INSERT"))
           (setq symC (1+ symC)))))
      (setq lines
        (list (strcat "Master Auto-BOM Scan Tab: " (getvar "CTAB") " (" (itoa (sslength ss)) " objek dipindai)")
              "----------------------------------------------------------------"
              (strcat "HVAC Ducting (TCAD_MEP_DUCT_CL) : " (tc:fmt ductL 2) " m' (" (itoa ductC) " segmen)")
              (strcat "Pipa MEP (TCAD_PIPE_CL)         : " (tc:fmt pipeL 2) " m' (" (itoa pipeC) " segmen)")
              (strcat "Support / Hanger MEP            : " (itoa supC) " set")
              (strcat "Titik Lampu (TCAD_MEP_LIGHT)    : " (itoa lightC) " titik")
              (strcat "Head Sprinkler (TCAD_MEP_FIRE)  : " (itoa sprC) " head")
              (strcat "Dinding Arsitek (TCAD_ARC_WALL) : " (tc:fmt wallL 2) " m'")
              (strcat "Area Terukur (TCAD_QS_AREA)     : " (tc:fmt roomA 2) " m2")
              (strcat "Block Simbol (TCAD_SYMBOLS)     : " (itoa symC) " unit")))
      (setq rows
        (list (list "HVAC Ducting (Centerline)" (tc:fmt ductL 2) "m'")
              (list "Pipa MEP (Centerline)" (tc:fmt pipeL 2) "m'")
              (list "Support / Hanger Duct & Pipa" (itoa supC) "set")
              (list "Titik Lampu" (itoa lightC) "titik")
              (list "Head Sprinkler" (itoa sprC) "head")
              (list "Dinding Arsitek (Double-Line)" (tc:fmt wallL 2) "m'")
              (list "Area Terukur QS" (tc:fmt roomA 2) "m2")
              (list "Block Simbol Teknik" (itoa symC) "unit")))
      (tc:show-report "QS - Master Auto-BOM Seluruh Gambar" lines '("Elemen Terdeteksi" "Volume / Qty" "Satuan") rows "QS_Master_AutoBOM")))
  (princ))

(princ)
