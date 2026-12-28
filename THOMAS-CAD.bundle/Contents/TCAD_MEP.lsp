;;; ---------------------------------------------------------------
;;; TCAD_MEP.lsp - Engineer MEP Suite untuk THOMAS-CAD v2.0
;;; Standar   : ASHRAE (Equal Friction), Hazen-Williams,
;;;             PUIL 2011/2020, SNI 6197 (Pencahayaan)
;;; Commands  : TC_MEPDUCT, TC_MEPCOOL, TC_MEPPIPE, TC_MEPELEC,
;;;             TC_MEPPANEL, TC_MEPLUX, TC_MEPTAG
;;; Compatible: AutoCAD 2018-2026 (Windows)
;;; ---------------------------------------------------------------
(vl-load-com)

;;; ---------- Helper: Darcy-Weisbach Friction Factor (Swamee-Jain)
(defun tc:darcy-f (re relRough / term)
  (cond
    ((<= re 0.0) 0.02)
    ((< re 2300.0) (/ 64.0 re))
    (t
     (setq term (+ (/ relRough 3.7) (/ 5.74 (tc:pow re 0.9))))
     (/ 0.25 (tc:pow (tc:log10 term) 2.0)))))

;;; Friction rate Pa/m untuk udara (rho=1.2 kg/m3, mu=1.81e-5, eps=0.00015m)
(defun tc:air-dp (qM3s diaM / area vel re f)
  (setq area (* 0.25 (tc:pi) diaM diaM)
        vel (/ qM3s area)
        re (/ (* 1.2 vel diaM) 1.81e-5)
        f (tc:darcy-f re (/ 0.00015 diaM)))
  (* f (/ 1.0 diaM) 0.5 1.2 vel vel))

;;; Solve Equivalent Round Diameter (m) via bisection untuk target Pa/m
(defun tc:solve-duct-de (qM3s targetDp / lo hi mid dp i)
  (setq lo 0.05 hi 3.0 i 0)
  (repeat 32
    (setq mid (* 0.5 (+ lo hi))
          dp (tc:air-dp qM3s mid))
    (if (> dp targetDp)
      (setq lo mid)
      (setq hi mid))
    (setq i (1+ i)))
  (* 0.5 (+ lo hi)))

;;; Huebscher: De (mm) dari rectangular a x b (mm)
(defun tc:huebscher (a b)
  (/ (* 1.30 (tc:pow (* a b) 0.625))
     (tc:pow (+ a b) 0.25)))

;;; Solve lebar W (mm) untuk tinggi H (mm) & De (mm)
(defun tc:solve-rect-w (deMm hMm / lo hi mid i)
  (setq lo 50.0 hi (* deMm 8.0) i 0)
  (repeat 28
    (setq mid (* 0.5 (+ lo hi)))
    (if (< (tc:huebscher mid hMm) deMm)
      (setq lo mid)
      (setq hi mid))
    (setq i (1+ i)))
  (* 50.0 (tc:ceil (/ (* 0.5 (+ lo hi)) 50.0))))

;;; ---------- 1. HVAC Duct Calculator (ASHRAE Equal Friction) ----
(defun c:TC_MEPDUCT ( / *error* qVal qUnit dpTarget ductH ductLen uIdx doDraw
                        qM3s qLs qCfm qM3h deM deMm wMm hMm deActMm
                        areaRect velMs velFpm vpPa dpAct dpTotPa dpTotIn
                        bjls maxSide statusV lines rows fn id act
                        p1 p2 ang dx dy nx ny halfW fac mid)
  (defun *error* (msg)
    (if (not (wcmatch (strcase (if msg msg "")) "*CANCEL*,*QUIT*,*EXIT*"))
      (princ (strcat "\nTC_MEPDUCT error: " msg)))
    (princ))

  (setq qVal 1200.0 qUnit 0 dpTarget 0.80 ductH 350.0 ductLen 20.0
        uIdx (tc:unit-guess) doDraw "1")
  (setq fn
    (tc:dcl-write
      '("tc_mepduct : dialog { label = \"[THOMAS-CAD MEP] HVAC Duct Calculator (ASHRAE Equal Friction)\";"
        " : image { key = \"prev\"; width = 44; height = 5; fixed_height = true; color = 250; }"
        " : boxed_column { label = \"Parameter Aliran Udara\";"
        "  : edit_box { key = \"q\"; label = \"Debit Udara (Q)\"; edit_width = 12; }"
        "  : popup_list { key = \"qu\"; label = \"Satuan Debit\"; }"
        "  : edit_box { key = \"dp\"; label = \"Target Friction (Pa/m)\"; edit_width = 12; }"
        "  : edit_box { key = \"dh\"; label = \"Tinggi Duct H (mm, 0=rasio 1.5:1)\"; edit_width = 12; }"
        "  : edit_box { key = \"dl\"; label = \"Panjang Lurus Duct (m)\"; edit_width = 12; } }"
        " : boxed_column { label = \"Gambar Otomatis\";"
        "  : popup_list { key = \"unit\"; label = \"Satuan Gambar CAD\"; }"
        "  : toggle { key = \"draw\"; label = \"Gambar duct double-line + label ukuran di CAD\"; } }"
        " ok_cancel; }")))
  (setq id (load_dialog fn))
  (if (and (> id 0) (new_dialog "tc_mepduct" id))
    (progn
      (tc:dcl-fill "qu" '("CFM (ft3/min)" "L/s (liter/detik)" "m3/h (CMH)"))
      (tc:dcl-fill "unit" '("Millimeter (mm)" "Centimeter (cm)" "Meter (m)"))
      (tc:preview-duct "prev")
      (set_tile "q" (tc:fmt qVal 1)) (set_tile "qu" (itoa qUnit))
      (set_tile "dp" (tc:fmt dpTarget 2)) (set_tile "dh" (tc:fmt ductH 0))
      (set_tile "dl" (tc:fmt ductLen 1)) (set_tile "unit" (itoa uIdx))
      (set_tile "draw" doDraw)
      (action_tile "accept"
        "(setq qVal (max 1.0 (tc:num (get_tile \"q\") 1200.0)) qUnit (atoi (get_tile \"qu\")) dpTarget (max 0.1 (tc:num (get_tile \"dp\") 0.8)) ductH (max 0.0 (tc:num (get_tile \"dh\") 0.0)) ductLen (max 0.1 (tc:num (get_tile \"dl\") 10.0)) uIdx (atoi (get_tile \"unit\")) doDraw (get_tile \"draw\"))(done_dialog 1)")
      (action_tile "cancel" "(done_dialog 0)")
      (setq act (start_dialog))))
  (tc:dcl-cleanup id fn)

  (if (= act 1)
    (progn
      ;; Konversi semua ke m3/s
      (setq qM3s
        (cond
          ((= qUnit 0) (* qVal 0.000471947)) ; CFM -> m3/s
          ((= qUnit 1) (/ qVal 1000.0))      ; L/s -> m3/s
          (t (/ qVal 3600.0))))              ; m3/h -> m3/s
      (setq qLs  (* qM3s 1000.0)
            qCfm (/ qM3s 0.000471947)
            qM3h (* qM3s 3600.0)
            deM  (tc:solve-duct-de qM3s dpTarget)
            deMm (* deM 1000.0))
      (if (<= ductH 0.0)
        ;; Asumsi aspect ratio ~1.5:1
        (setq hMm (* 50.0 (tc:ceil (/ (* deMm 0.78) 50.0)))
              wMm (tc:solve-rect-w deMm hMm))
        (setq hMm (* 50.0 (tc:ceil (/ ductH 50.0)))
              wMm (tc:solve-rect-w deMm hMm)))
      (setq hMm (max 100.0 hMm)
            wMm (max 100.0 wMm)
            deActMm (tc:huebscher wMm hMm)
            areaRect (* (/ wMm 1000.0) (/ hMm 1000.0))
            velMs (/ qM3s areaRect)
            velFpm (* velMs 196.85)
            vpPa (* 0.5 1.2 velMs velMs)
            dpAct (tc:air-dp qM3s (/ deActMm 1000.0))
            dpTotPa (* dpAct ductLen)
            dpTotIn (/ dpTotPa 248.84)
            maxSide (max wMm hMm)
            bjls (cond
                   ((<= maxSide 300.0) "BJLS 50 (0.5 mm)")
                   ((<= maxSide 750.0) "BJLS 60 (0.6 mm)")
                   ((<= maxSide 1350.0) "BJLS 80 (0.8 mm)")
                   ((<= maxSide 2100.0) "BJLS 100 (1.0 mm)")
                   (t "BJLS 120 (1.2 mm) + Stiffener"))
            statusV (cond
                      ((<= velMs 6.0) "IDEAL (Rendah Kebisingan / Cabang)")
                      ((<= velMs 8.5) "OK (Main Duct Kantor/Gedung)")
                      ((<= velMs 11.0) "TINGGI (Cek Akustik / Main Riser)")
                      (t "TERLALU CEPAT! Perbesar Duct atau Turunkan Friction")))
      (setq lines
        (list (strcat "Debit : " (tc:fmt qCfm 0) " CFM  |  " (tc:fmt qLs 1) " L/s  |  " (tc:fmt qM3h 0) " m3/h")
              "----------------------------------------------------------------"
              (strcat "Round Duct Ekuivalen (De) : Dia. " (tc:fmt deMm 0) " mm  (standar: " (tc:fmt (* 50.0 (tc:ceil (/ deMm 50.0))) 0) " mm)")
              (strcat "RECTANGULAR DUCT (W x H)  : " (tc:fmt wMm 0) " x " (tc:fmt hMm 0) " mm  (Rasio " (tc:fmt (/ wMm hMm) 2) ":1)")
              (strcat "De Aktual (Huebscher)     : " (tc:fmt deActMm 1) " mm")
              (strcat "Kecepatan Aktual          : " (tc:fmt velMs 2) " m/s  (" (tc:fmt velFpm 0) " fpm)")
              (strcat "Velocity Pressure (Pv)    : " (tc:fmt vpPa 1) " Pa")
              (strcat "Friction Rate Aktual      : " (tc:fmt dpAct 2) " Pa/m  (Target: " (tc:fmt dpTarget 2) " Pa/m)")
              (strcat "Total Drop (" (tc:fmt ductLen 1) " m)        : " (tc:fmt dpTotPa 1) " Pa  (" (tc:fmt dpTotIn 3) " in.wg)")
              (strcat "Rekomendasi Pelat SMACNA  : " bjls)
              (strcat "Evaluasi Kecepatan        : " statusV)))
      (setq rows
        (list (list "Debit (CFM / L/s / CMH)" (strcat (tc:fmt qCfm 0) " / " (tc:fmt qLs 1) " / " (tc:fmt qM3h 0)) "-")
              (list "Round Duct Ekuivalen" (strcat "Dia. " (tc:fmt deMm 0)) "mm")
              (list "Rectangular Duct (WxH)" (strcat (tc:fmt wMm 0) " x " (tc:fmt hMm 0)) "mm")
              (list "Kecepatan Aktual" (strcat (tc:fmt velMs 2) " (" (tc:fmt velFpm 0) " fpm)") "m/s")
              (list "Velocity Pressure" (tc:fmt vpPa 1) "Pa")
              (list "Friction Aktual" (tc:fmt dpAct 2) "Pa/m")
              (list (strcat "Total Drop L=" (tc:fmt ductLen 1) "m") (tc:fmt dpTotPa 1) "Pa")
              (list "Pelat SMACNA" bjls "-")
              (list "Status" statusV "-")))
      (if (= doDraw "1")
        (if (and (setq p1 (getpoint "\nKlik titik awal duct: "))
                 (setq p2 (getpoint p1 "\nKlik titik akhir duct: ")))
          (progn
            (tc:ensure-layer "TCAD_MEP_DUCT" 4)
            (tc:ensure-layer "TCAD_MEP_DUCT_CL" 8)
            (tc:ensure-layer "TCAD_MEP_TEXT" 2)
            (setq fac (/ 0.001 (tc:unit-factor uIdx)) ; mm -> unit gambar
                  halfW (* 0.5 wMm fac)
                  ang (angle p1 p2)
                  nx (* (- (sin ang)) halfW)
                  ny (* (cos ang) halfW)
                  mid (list (* 0.5 (+ (car p1) (car p2))) (* 0.5 (+ (cadr p1) (cadr p2)))))
            (tc:add-lwpoly
              (list (list (+ (car p1) nx) (+ (cadr p1) ny))
                    (list (+ (car p2) nx) (+ (cadr p2) ny))
                    (list (- (car p2) nx) (- (cadr p2) ny))
                    (list (- (car p1) nx) (- (cadr p1) ny)))
              t "TCAD_MEP_DUCT")
            (tc:add-line p1 p2 "TCAD_MEP_DUCT_CL")
            (tc:add-text
              mid
              (strcat (tc:fmt wMm 0) "x" (tc:fmt hMm 0) " | " (tc:fmt qCfm 0) "CFM | " (tc:fmt velMs 1) "m/s")
              (max (* 0.25 halfW) (* 120.0 fac)) "MC" "TCAD_MEP_TEXT"))))
      (tc:show-report "MEP - HVAC Duct Calculator (ASHRAE)" lines '("Parameter" "Nilai" "Satuan") rows "MEP_Duct_Calc")))
  (princ))

;;; ---------- 2. Cooling Load Calculator -------------------------
(defun c:TC_MEPCOOL ( / *error* area H rIdx occ equipW sunGlass
                        types baseBtu btuRoom btuOcc btuEq btuSun
                        btuTot kw tr pk cfm ls lines rows fn id act)
  (defun *error* (msg)
    (if (not (wcmatch (strcase (if msg msg "")) "*CANCEL*,*QUIT*,*EXIT*"))
      (princ (strcat "\nTC_MEPCOOL error: " msg)))
    (princ))

  ;; (nama BTU/h per m2 standar tropis Indonesia)
  (setq types
    '(("Rumah / Apartemen (550 BTU/h/m2)" 550.0)
      ("Kantor Standar (650 BTU/h/m2)" 650.0)
      ("Ruang Rapat / Aula (800 BTU/h/m2)" 800.0)
      ("Ruko / Retail / Toko (750 BTU/h/m2)" 750.0)
      ("Restoran / Kafe (950 BTU/h/m2)" 950.0)
      ("Ruang Server / Data (1300 BTU/h/m2)" 1300.0)))

  (setq area 45.0 H 3.2 rIdx 1 occ 6.0 equipW 1200.0 sunGlass 4.0)
  (setq fn
    (tc:dcl-write
      '("tc_mepcool : dialog { label = \"[THOMAS-CAD MEP] Cooling Load Calculator (HVAC)\";"
        " : edit_box { key = \"area\"; label = \"Luas Ruangan (m2)\"; edit_width = 10; }"
        " : edit_box { key = \"h\"; label = \"Tinggi Plafon (m)\"; edit_width = 10; }"
        " : popup_list { key = \"type\"; label = \"Fungsi Ruangan\"; }"
        " : edit_box { key = \"occ\"; label = \"Jumlah Orang\"; edit_width = 10; }"
        " : edit_box { key = \"eq\"; label = \"Daya Lampu + Peralatan (W)\"; edit_width = 10; }"
        " : edit_box { key = \"sun\"; label = \"Luas Kaca Kena Matahari (m2)\"; edit_width = 10; }"
        " ok_cancel; }")))
  (setq id (load_dialog fn))
  (if (and (> id 0) (new_dialog "tc_mepcool" id))
    (progn
      (tc:dcl-fill "type" (mapcar 'car types))
      (set_tile "area" (tc:fmt area 1)) (set_tile "h" (tc:fmt H 2))
      (set_tile "type" (itoa rIdx)) (set_tile "occ" (tc:fmt occ 0))
      (set_tile "eq" (tc:fmt equipW 0)) (set_tile "sun" (tc:fmt sunGlass 1))
      (action_tile "accept"
        "(setq area (max 1.0 (tc:num (get_tile \"area\") 45.0)) H (max 2.0 (tc:num (get_tile \"h\") 3.2)) rIdx (atoi (get_tile \"type\")) occ (max 0.0 (tc:num (get_tile \"occ\") 0.0)) equipW (max 0.0 (tc:num (get_tile \"eq\") 0.0)) sunGlass (max 0.0 (tc:num (get_tile \"sun\") 0.0)))(done_dialog 1)")
      (action_tile "cancel" "(done_dialog 0)")
      (setq act (start_dialog))))
  (tc:dcl-cleanup id fn)

  (if (= act 1)
    (progn
      (setq baseBtu (cadr (nth rIdx types))
            btuRoom (* area baseBtu (/ H 3.0))
            btuOcc (* occ 450.0)
            btuEq (* equipW 3.412)
            btuSun (* sunGlass 1000.0)
            btuTot (* (+ btuRoom btuOcc btuEq btuSun) 1.10) ; +10% safety factor
            kw (/ btuTot 3412.14)
            tr (/ btuTot 12000.0)
            pk (/ btuTot 9000.0)
            cfm (* tr 400.0)
            ls (* cfm 0.471947))
      (setq lines
        (list (strcat "Ruangan : " (car (nth rIdx types)) "  |  " (tc:fmt area 1) " m2 x " (tc:fmt H 2) " m")
              "----------------------------------------------------------------"
              (strcat "Beban Ruangan & Volume : " (tc:fmt btuRoom 0) " BTU/h")
              (strcat "Beban Penghuni         : " (tc:fmt btuOcc 0) " BTU/h  (" (tc:fmt occ 0) " org)")
              (strcat "Beban Lampu & Alat     : " (tc:fmt btuEq 0) " BTU/h  (" (tc:fmt equipW 0) " W)")
              (strcat "Beban Radiasi Kaca     : " (tc:fmt btuSun 0) " BTU/h  (" (tc:fmt sunGlass 1) " m2)")
              "----------------------------------------------------------------"
              (strcat "TOTAL (+10% SF)        : " (tc:fmt btuTot 0) " BTU/h")
              (strcat "Kapasitas Pendinginan  : " (tc:fmt kw 2) " kW  |  " (tc:fmt tr 2) " TR  |  ~" (tc:fmt pk 1) " PK")
              (strcat "Estimasi Airflow       : " (tc:fmt cfm 0) " CFM  (" (tc:fmt ls 1) " L/s)")))
      (setq rows
        (list (list "Total Beban (+10% SF)" (tc:fmt btuTot 0) "BTU/h")
              (list "Kapasitas (kW)" (tc:fmt kw 2) "kW")
              (list "Kapasitas (TR)" (tc:fmt tr 2) "TR")
              (list "Rekomendasi AC (PK)" (tc:fmt pk 1) "PK")
              (list "Airflow (CFM)" (tc:fmt cfm 0) "CFM")
              (list "Airflow (L/s)" (tc:fmt ls 1) "L/s")))
      (tc:show-report "MEP - Cooling Load Calculator" lines '("Uraian" "Nilai" "Satuan") rows "MEP_Cooling_Load")))
  (princ))

;;; ---------- 3. Pipe Sizing Calculator (Hazen-Williams) ---------
(defun c:TC_MEPPIPE ( / *error* qVal qUnit matIdx vMax Lpipe
                        mats cVal dns dnSel dnM qM3s vel hlM100
                        hlTot barTot kpaTot statusP lines rows fn id act)
  (defun *error* (msg)
    (if (not (wcmatch (strcase (if msg msg "")) "*CANCEL*,*QUIT*,*EXIT*"))
      (princ (strcat "\nTC_MEPPIPE error: " msg)))
    (princ))

  (setq mats
    '(("PVC / uPVC (C=150)" 150.0)
      ("PPR / HDPE (C=140)" 140.0)
      ("Copper / Tembaga (C=130)" 130.0)
      ("Black Steel / Chiller (C=120)" 120.0)
      ("Galvanized Iron GI (C=100)" 100.0)))
  (setq dns '(15 20 25 32 40 50 65 80 100 125 150 200 250 300))

  (setq qVal 2.5 qUnit 0 matIdx 1 vMax 1.8 Lpipe 50.0)
  (setq fn
    (tc:dcl-write
      '("tc_meppipe : dialog { label = \"[THOMAS-CAD MEP] Pipe Sizing (Hazen-Williams)\";"
        " : edit_box { key = \"q\"; label = \"Debit Air (Q)\"; edit_width = 12; }"
        " : popup_list { key = \"qu\"; label = \"Satuan Debit\"; }"
        " : popup_list { key = \"mat\"; label = \"Material Pipa\"; }"
        " : edit_box { key = \"vmax\"; label = \"Batas Kecepatan Max (m/s)\"; edit_width = 12; }"
        " : edit_box { key = \"len\"; label = \"Panjang Pipa (m)\"; edit_width = 12; }"
        " ok_cancel; }")))
  (setq id (load_dialog fn))
  (if (and (> id 0) (new_dialog "tc_meppipe" id))
    (progn
      (tc:dcl-fill "qu" '("L/s (liter/detik)" "L/min (LPM)" "GPM (US gal/min)"))
      (tc:dcl-fill "mat" (mapcar 'car mats))
      (set_tile "q" (tc:fmt qVal 2)) (set_tile "qu" (itoa qUnit))
      (set_tile "mat" (itoa matIdx)) (set_tile "vmax" (tc:fmt vMax 2))
      (set_tile "len" (tc:fmt Lpipe 1))
      (action_tile "accept"
        "(setq qVal (max 0.01 (tc:num (get_tile \"q\") 2.5)) qUnit (atoi (get_tile \"qu\")) matIdx (atoi (get_tile \"mat\")) vMax (max 0.3 (tc:num (get_tile \"vmax\") 1.8)) Lpipe (max 0.5 (tc:num (get_tile \"len\") 50.0)))(done_dialog 1)")
      (action_tile "cancel" "(done_dialog 0)")
      (setq act (start_dialog))))
  (tc:dcl-cleanup id fn)

  (if (= act 1)
    (progn
      (setq qM3s
        (cond
          ((= qUnit 0) (/ qVal 1000.0))
          ((= qUnit 1) (/ qVal 60000.0))
          (t (* qVal 0.00006309))))
      (setq cVal (cadr (nth matIdx mats))
            dnSel nil)
      ;; pilih DN terkecil yang kecepatannya <= vMax
      (foreach dn dns
        (if (and (not dnSel)
                 (<= (/ qM3s (* 0.25 (tc:pi) (/ dn 1000.0) (/ dn 1000.0))) vMax))
          (setq dnSel dn)))
      (if (not dnSel) (setq dnSel (last dns)))
      (setq dnM (/ dnSel 1000.0)
            vel (/ qM3s (* 0.25 (tc:pi) dnM dnM))
            ;; Hazen-Williams: hf/L = 10.67 * Q^1.852 / (C^1.852 * D^4.87)
            hlM100 (* 100.0 (/ (* 10.67 (tc:pow qM3s 1.852))
                               (* (tc:pow cVal 1.852) (tc:pow dnM 4.87))))
            hlTot (* hlM100 (/ Lpipe 100.0))
            kpaTot (* hlTot 9.81)
            barTot (/ kpaTot 100.0)
            statusP (if (<= vel vMax) "AMAN" "KECEPATAN MELEBIHI BATAS!"))
      (setq lines
        (list (strcat "Material : " (car (nth matIdx mats)) "  |  Q = " (tc:fmt (* qM3s 1000.0) 2) " L/s (" (tc:fmt (* qM3s 60000.0) 1) " LPM)")
              "----------------------------------------------------------------"
              (strcat "UKURAN PIPA REKOMENDASI : DN " (itoa dnSel) " mm")
              (strcat "Kecepatan Aktual        : " (tc:fmt vel 2) " m/s  (max " (tc:fmt vMax 2) " m/s) -> " statusP)
              (strcat "Headloss per 100 m      : " (tc:fmt hlM100 2) " m / 100m")
              (strcat "Total Headloss (" (tc:fmt Lpipe 1) " m) : " (tc:fmt hlTot 2) " m  |  " (tc:fmt kpaTot 1) " kPa  |  " (tc:fmt barTot 3) " bar")))
      (setq rows
        (list (list "Debit" (tc:fmt (* qM3s 1000.0) 2) "L/s")
              (list "Diameter Nominal" (strcat "DN " (itoa dnSel)) "mm")
              (list "Kecepatan Aktual" (tc:fmt vel 2) "m/s")
              (list "Headloss / 100m" (tc:fmt hlM100 2) "m")
              (list (strcat "Total Drop L=" (tc:fmt Lpipe 1) "m") (tc:fmt hlTot 2) "m")
              (list "Tekanan Hilang" (tc:fmt barTot 3) "bar")
              (list "Status" statusP "-")))
      (tc:show-report "MEP - Pipe Sizing (Hazen-Williams)" lines '("Parameter" "Nilai" "Satuan") rows "MEP_Pipe_Sizing")))
  (princ))

;;; ---------- 4. Electrical Cable, MCB & Voltage Drop (PUIL) -----
(defun c:TC_MEPELEC ( / *error* pKw phIdx pf Lcab matIdx vdMax
                        vLine ib mcbList mcb cables cabSel rho
                        vdV vdPct statusVd lines rows fn id act)
  (defun *error* (msg)
    (if (not (wcmatch (strcase (if msg msg "")) "*CANCEL*,*QUIT*,*EXIT*"))
      (princ (strcat "\nTC_MEPELEC error: " msg)))
    (princ))

  (setq mcbList '(6 10 16 20 25 32 40 50 63 80 100 125 160 200 250 320 400 500 630)
        ;; (mm2 KHA_Cu_A)
        cables '((1.5 15.0) (2.5 21.0) (4.0 28.0) (6.0 36.0) (10.0 50.0)
                 (16.0 68.0) (25.0 89.0) (35.0 110.0) (50.0 134.0) (70.0 171.0)
                 (95.0 207.0) (120.0 239.0) (150.0 272.0) (185.0 310.0) (240.0 364.0) (300.0 419.0)))

  (setq pKw 15.0 phIdx 1 pf 0.85 Lcab 40.0 matIdx 0 vdMax 3.0)
  (setq fn
    (tc:dcl-write
      '("tc_mepelec : dialog { label = \"[THOMAS-CAD MEP] Kabel, MCB & Voltage Drop (PUIL)\";"
        " : edit_box { key = \"kw\"; label = \"Daya Beban (kW)\"; edit_width = 10; }"
        " : popup_list { key = \"ph\"; label = \"Sistem Fasa\"; }"
        " : edit_box { key = \"pf\"; label = \"Power Factor (cos phi)\"; edit_width = 10; }"
        " : edit_box { key = \"len\"; label = \"Panjang Kabel (m)\"; edit_width = 10; }"
        " : popup_list { key = \"mat\"; label = \"Konduktor\"; }"
        " : edit_box { key = \"vd\"; label = \"Batas Voltage Drop (%)\"; edit_width = 10; }"
        " ok_cancel; }")))
  (setq id (load_dialog fn))
  (if (and (> id 0) (new_dialog "tc_mepelec" id))
    (progn
      (tc:dcl-fill "ph" '("1-Phase (220 V)" "3-Phase (380 V)"))
      (tc:dcl-fill "mat" '("Tembaga / Cu (NYM/NYY)" "Aluminium / Al (NAYY)"))
      (set_tile "kw" (tc:fmt pKw 2)) (set_tile "ph" (itoa phIdx))
      (set_tile "pf" (tc:fmt pf 2)) (set_tile "len" (tc:fmt Lcab 1))
      (set_tile "mat" (itoa matIdx)) (set_tile "vd" (tc:fmt vdMax 1))
      (action_tile "accept"
        "(setq pKw (max 0.1 (tc:num (get_tile \"kw\") 15.0)) phIdx (atoi (get_tile \"ph\")) pf (tc:clamp (tc:num (get_tile \"pf\") 0.85) 0.5 1.0) Lcab (max 1.0 (tc:num (get_tile \"len\") 40.0)) matIdx (atoi (get_tile \"mat\")) vdMax (max 0.5 (tc:num (get_tile \"vd\") 3.0)))(done_dialog 1)")
      (action_tile "cancel" "(done_dialog 0)")
      (setq act (start_dialog))))
  (tc:dcl-cleanup id fn)

  (if (= act 1)
    (progn
      (setq vLine (if (= phIdx 0) 220.0 380.0)
            ib (if (= phIdx 0)
                 (/ (* pKw 1000.0) (* vLine pf))
                 (/ (* pKw 1000.0) (* (sqrt 3.0) vLine pf)))
            mcb (tc:ceil-list (* ib 1.25) mcbList)
            rho (if (= matIdx 0) 0.0175 0.0283) ; ohm*mm2/m
            cabSel nil)
      ;; pilih kabel terkecil yang memenuhi KHA >= MCB dan VD <= vdMax
      (foreach c cables
        (setq vdV (if (= phIdx 0)
                    (/ (* 2.0 rho Lcab ib) (car c))
                    (/ (* (sqrt 3.0) rho Lcab ib) (car c)))
              vdPct (* (/ vdV vLine) 100.0))
        (if (and (not cabSel)
                 (>= (* (cadr c) (if (= matIdx 0) 1.0 0.78)) mcb)
                 (<= vdPct vdMax))
          (setq cabSel (list (car c) vdV vdPct (cadr c)))))
      (if (not cabSel)
        (setq c (last cables)
              vdV (if (= phIdx 0) (/ (* 2.0 rho Lcab ib) (car c)) (/ (* (sqrt 3.0) rho Lcab ib) (car c)))
              cabSel (list (car c) vdV (* (/ vdV vLine) 100.0) (cadr c))))
      (setq statusVd (if (<= (caddr cabSel) vdMax) "AMAN (Sesuai PUIL)" "PERBESAR / PARALEL KABEL!"))
      (setq lines
        (list (strcat "Sistem : " (if (= phIdx 0) "1-Phase 220V" "3-Phase 380V") "  |  " (tc:fmt pKw 2) " kW  |  cos phi=" (tc:fmt pf 2))
              "----------------------------------------------------------------"
              (strcat "Arus Beban (Ib)       : " (tc:fmt ib 2) " A")
              (strcat "MCB / MCCB (125% Ib)  : " (itoa mcb) " A  (" (if (= phIdx 0) "1P" "3P") ")")
              (strcat "UKURAN KABEL          : " (if (= matIdx 0) "Cu " "Al ") (tc:fmt (car cabSel) 1) " mm2  (KHA ~" (tc:fmt (* (cadddr cabSel) (if (= matIdx 0) 1.0 0.78)) 0) " A)")
              (strcat "Voltage Drop (" (tc:fmt Lcab 1) " m) : " (tc:fmt (cadr cabSel) 2) " V  (" (tc:fmt (caddr cabSel) 2) "%)  -> " statusVd)))
      (setq rows
        (list (list "Arus Beban (Ib)" (tc:fmt ib 2) "A")
              (list "Breaker (MCB/MCCB)" (itoa mcb) "A")
              (list "Kabel Rekomendasi" (strcat (if (= matIdx 0) "Cu " "Al ") (tc:fmt (car cabSel) 1)) "mm2")
              (list "Voltage Drop (V)" (tc:fmt (cadr cabSel) 2) "V")
              (list "Voltage Drop (%)" (tc:fmt (caddr cabSel) 2) "%")
              (list "Status" statusVd "-")))
      (tc:show-report "MEP - Kabel, MCB & Voltage Drop (PUIL)" lines '("Parameter" "Nilai" "Satuan") rows "MEP_Kabel_PUIL")))
  (princ))

;;; ---------- 5. Panel Load Schedule 3-Phase Balancing -----------
(defun c:TC_MEPPANEL ( / *error* rVA sVA tVA totVA iR iS iT avg maxDev unbal
                         mainA mcbList mainMcb lines rows fn id act)
  (defun *error* (msg)
    (if (not (wcmatch (strcase (if msg msg "")) "*CANCEL*,*QUIT*,*EXIT*"))
      (princ (strcat "\nTC_MEPPANEL error: " msg)))
    (princ))

  (setq mcbList '(10 16 20 25 32 40 50 63 80 100 125 160 200 250 320 400 500 630)
        rVA 12500.0 sVA 11800.0 tVA 13100.0)
  (setq fn
    (tc:dcl-write
      '("tc_meppanel : dialog { label = \"[THOMAS-CAD MEP] Panel Load Schedule & Balancing R-S-T\";"
        " : edit_box { key = \"r\"; label = \"Total Beban Fasa R (VA)\"; edit_width = 12; }"
        " : edit_box { key = \"s\"; label = \"Total Beban Fasa S (VA)\"; edit_width = 12; }"
        " : edit_box { key = \"t\"; label = \"Total Beban Fasa T (VA)\"; edit_width = 12; }"
        " ok_cancel; }")))
  (setq id (load_dialog fn))
  (if (and (> id 0) (new_dialog "tc_meppanel" id))
    (progn
      (set_tile "r" (tc:fmt rVA 0)) (set_tile "s" (tc:fmt sVA 0)) (set_tile "t" (tc:fmt tVA 0))
      (action_tile "accept"
        "(setq rVA (max 0.0 (tc:num (get_tile \"r\") 0.0)) sVA (max 0.0 (tc:num (get_tile \"s\") 0.0)) tVA (max 0.0 (tc:num (get_tile \"t\") 0.0)))(done_dialog 1)")
      (action_tile "cancel" "(done_dialog 0)")
      (setq act (start_dialog))))
  (tc:dcl-cleanup id fn)

  (if (= act 1)
    (progn
      (setq totVA (+ rVA sVA tVA)
            iR (/ rVA 220.0) iS (/ sVA 220.0) iT (/ tVA 220.0)
            avg (/ totVA 3.0)
            maxDev (if (> avg 0.0)
                     (max (abs (- rVA avg)) (abs (- sVA avg)) (abs (- tVA avg)))
                     0.0)
            unbal (if (> avg 0.0) (* (/ maxDev avg) 100.0) 0.0)
            mainA (/ totVA (* (sqrt 3.0) 380.0))
            mainMcb (tc:ceil-list (* mainA 1.25) mcbList))
      (setq lines
        (list (strcat "Total Daya Panel : " (tc:fmt totVA 0) " VA  (" (tc:fmt (/ totVA 1000.0) 2) " kVA)")
              "----------------------------------------------------------------"
              (strcat "Fasa R : " (tc:fmt rVA 0) " VA  |  Arus: " (tc:fmt iR 1) " A")
              (strcat "Fasa S : " (tc:fmt sVA 0) " VA  |  Arus: " (tc:fmt iS 1) " A")
              (strcat "Fasa T : " (tc:fmt tVA 0) " VA  |  Arus: " (tc:fmt iT 1) " A")
              "----------------------------------------------------------------"
              (strcat "Ketidakseimbangan (Unbalance) : " (tc:fmt unbal 1) "%  -> " (if (<= unbal 10.0) "SEIMBANG (OK <=10%)" "RE-BALANCE BEBAN!"))
              (strcat "Arus Utama 3-Phase            : " (tc:fmt mainA 1) " A")
              (strcat "Rekomendasi MCCB Utama (3P)   : " (itoa mainMcb) " A")))
      (setq rows
        (list (list "Fasa R" (tc:fmt rVA 0) (tc:fmt iR 1) "A")
              (list "Fasa S" (tc:fmt sVA 0) (tc:fmt iS 1) "A")
              (list "Fasa T" (tc:fmt tVA 0) (tc:fmt iT 1) "A")
              (list "Total Panel" (tc:fmt totVA 0) (tc:fmt mainA 1) "A (3P)")
              (list "Unbalance %" (tc:fmt unbal 1) (if (<= unbal 10.0) "OK" "REBALANCE") "%")
              (list "MCCB Utama 3P" (itoa mainMcb) "-" "A")))
      (tc:show-report "MEP - Panel Load Schedule" lines '("Uraian" "Daya (VA)" "Arus" "Satuan") rows "MEP_Panel_Schedule")))
  (princ))

;;; ---------- 6. Lighting Calculator + Auto-Array Lampu ----------
(defun c:TC_MEPLUX ( / *error* L W lux lmLamp wLamp cu mf doDraw uIdx
                       area nCalc nx ny nTot luxAct wM2 statusE
                       fac p1 x0 y0 dx dy ix iy rad lines rows fn id act)
  (defun *error* (msg)
    (if (not (wcmatch (strcase (if msg msg "")) "*CANCEL*,*QUIT*,*EXIT*"))
      (princ (strcat "\nTC_MEPLUX error: " msg)))
    (princ))

  (setq L 8.0 W 6.0 lux 350.0 lmLamp 3600.0 wLamp 36.0 cu 0.65 mf 0.80
        doDraw "1" uIdx (tc:unit-guess))
  (setq fn
    (tc:dcl-write
      '("tc_meplux : dialog { label = \"[THOMAS-CAD MEP] Lighting Calculator (Lumen Method)\";"
        " : edit_box { key = \"l\"; label = \"Panjang Ruang L (m)\"; edit_width = 10; }"
        " : edit_box { key = \"w\"; label = \"Lebar Ruang W (m)\"; edit_width = 10; }"
        " : edit_box { key = \"lux\"; label = \"Target Lux (SNI 6197)\"; edit_width = 10; }"
        " : edit_box { key = \"lm\"; label = \"Lumen per Lampu (lm)\"; edit_width = 10; }"
        " : edit_box { key = \"wl\"; label = \"Daya per Lampu (W)\"; edit_width = 10; }"
        " : edit_box { key = \"cu\"; label = \"CU (0.50-0.80)\"; edit_width = 10; }"
        " : edit_box { key = \"mf\"; label = \"MF (0.70-0.85)\"; edit_width = 10; }"
        " : popup_list { key = \"unit\"; label = \"Satuan Gambar\"; }"
        " : toggle { key = \"draw\"; label = \"Gambar titik grid lampu otomatis di CAD\"; }"
        " ok_cancel; }")))
  (setq id (load_dialog fn))
  (if (and (> id 0) (new_dialog "tc_meplux" id))
    (progn
      (tc:dcl-fill "unit" '("Millimeter (mm)" "Centimeter (cm)" "Meter (m)"))
      (set_tile "l" (tc:fmt L 2)) (set_tile "w" (tc:fmt W 2))
      (set_tile "lux" (tc:fmt lux 0)) (set_tile "lm" (tc:fmt lmLamp 0))
      (set_tile "wl" (tc:fmt wLamp 0)) (set_tile "cu" (tc:fmt cu 2))
      (set_tile "mf" (tc:fmt mf 2)) (set_tile "unit" (itoa uIdx)) (set_tile "draw" doDraw)
      (action_tile "accept"
        "(setq L (max 1.0 (tc:num (get_tile \"l\") 8.0)) W (max 1.0 (tc:num (get_tile \"w\") 6.0)) lux (max 20.0 (tc:num (get_tile \"lux\") 350.0)) lmLamp (max 100.0 (tc:num (get_tile \"lm\") 3600.0)) wLamp (max 1.0 (tc:num (get_tile \"wl\") 36.0)) cu (tc:clamp (tc:num (get_tile \"cu\") 0.65) 0.2 1.0) mf (tc:clamp (tc:num (get_tile \"mf\") 0.80) 0.3 1.0) uIdx (atoi (get_tile \"unit\")) doDraw (get_tile \"draw\"))(done_dialog 1)")
      (action_tile "cancel" "(done_dialog 0)")
      (setq act (start_dialog))))
  (tc:dcl-cleanup id fn)

  (if (= act 1)
    (progn
      (setq area (* L W)
            nCalc (/ (* lux area) (* lmLamp cu mf))
            nx (max 1 (tc:ceil (sqrt (* nCalc (/ L W)))))
            ny (max 1 (tc:ceil (/ nCalc nx)))
            nTot (* nx ny)
            luxAct (/ (* nTot lmLamp cu mf) area)
            wM2 (/ (* nTot wLamp) area)
            statusE (if (<= wM2 12.0) "HEMAT ENERGI (OK <= 12 W/m2)" "DI ATAS 12 W/m2 (Cek LED efisien)"))
      (setq lines
        (list (strcat "Ruang " (tc:fmt L 2) " x " (tc:fmt W 2) " m  (" (tc:fmt area 2) " m2)  |  Target: " (tc:fmt lux 0) " Lux")
              "----------------------------------------------------------------"
              (strcat "Jumlah Hitung (N)       : " (tc:fmt nCalc 2) " titik")
              (strcat "REKOMENDASI GRID        : " (itoa nx) " x " (itoa ny) " = " (itoa nTot) " lampu")
              (strcat "Lux Aktual Tercapai     : " (tc:fmt luxAct 0) " Lux")
              (strcat "Total Daya Lampu        : " (tc:fmt (* nTot wLamp) 0) " W  (" (tc:fmt wM2 2) " W/m2)")
              (strcat "Evaluasi Energi SNI     : " statusE)))
      (setq rows
        (list (list "Luas Ruangan" (tc:fmt area 2) "m2")
              (list "Grid Lampu" (strcat (itoa nx) " x " (itoa ny)) (strcat (itoa nTot) " titik"))
              (list "Lux Aktual" (tc:fmt luxAct 0) "lux")
              (list "Total Daya" (tc:fmt (* nTot wLamp) 0) "W")
              (list "Intensitas Daya" (tc:fmt wM2 2) "W/m2")
              (list "Evaluasi" statusE "-")))
      (if (= doDraw "1")
        (if (setq p1 (getpoint "\nKlik sudut kiri-bawah ruangan untuk auto-array lampu: "))
          (progn
            (setq fac (/ 1.0 (tc:unit-factor uIdx)) ; m -> unit gambar
                  x0 (car p1) y0 (cadr p1)
                  dx (/ (* L fac) nx)
                  dy (/ (* W fac) ny)
                  rad (* 0.22 fac)
                  ix 0)
            (tc:ensure-layer "TCAD_MEP_LIGHT" 2)
            (tc:add-lwpoly
              (list (list x0 y0) (list (+ x0 (* L fac)) y0)
                    (list (+ x0 (* L fac)) (+ y0 (* W fac))) (list x0 (+ y0 (* W fac))))
              t "TCAD_MEP_LIGHT")
            (repeat nx
              (setq iy 0)
              (repeat ny
                (tc:add-circle
                  (list (+ x0 (* (+ ix 0.5) dx)) (+ y0 (* (+ iy 0.5) dy)))
                  rad "TCAD_MEP_LIGHT")
                (setq iy (1+ iy)))
              (setq ix (1+ ix))))))
      (tc:show-report "MEP - Lighting Calculator (Lumen)" lines '("Parameter" "Nilai" "Satuan") rows "MEP_Lighting")))
  (princ))

;;; ---------- 7. Auto-Label Dimensi/Panjang Pipa & Duct ----------
(defun c:TC_MEPTAG ( / *error* prefix uIdx fac ss i e len mid th cnt fn id act)
  (defun *error* (msg)
    (if (not (wcmatch (strcase (if msg msg "")) "*CANCEL*,*QUIT*,*EXIT*"))
      (princ (strcat "\nTC_MEPTAG error: " msg)))
    (princ))

  (setq prefix "PVC DN100" uIdx (tc:unit-guess) th (tc:text-height-default))
  (setq fn
    (tc:dcl-write
      '("tc_meptag : dialog { label = \"[THOMAS-CAD MEP] Auto-Label Pipa & Duct\";"
        " : edit_box { key = \"pre\"; label = \"Label Ukuran/Jenis\"; edit_width = 24; }"
        " : popup_list { key = \"unit\"; label = \"Satuan Gambar\"; }"
        " : edit_box { key = \"th\"; label = \"Tinggi Teks\"; edit_width = 10; }"
        " ok_cancel; }")))
  (setq id (load_dialog fn))
  (if (and (> id 0) (new_dialog "tc_meptag" id))
    (progn
      (tc:dcl-fill "unit" '("Millimeter (mm)" "Centimeter (cm)" "Meter (m)"))
      (set_tile "pre" prefix) (set_tile "unit" (itoa uIdx)) (set_tile "th" (tc:fmt th 2))
      (action_tile "accept"
        "(setq prefix (get_tile \"pre\") uIdx (atoi (get_tile \"unit\")) th (max 0.1 (tc:num (get_tile \"th\") 250.0)))(done_dialog 1)")
      (action_tile "cancel" "(done_dialog 0)")
      (setq act (start_dialog))))
  (tc:dcl-cleanup id fn)

  (if (= act 1)
    (progn
      (princ "\nPilih garis / polyline pipa atau duct: ")
      (setq ss (ssget '((0 . "LINE,LWPOLYLINE,POLYLINE,ARC"))))
      (if (not ss)
        (alert "Tidak ada objek yang dipilih.")
        (progn
          (setq fac (tc:unit-factor uIdx) i 0 cnt 0)
          (tc:ensure-layer "TCAD_MEP_TAG" 2)
          (repeat (sslength ss)
            (setq e (ssname ss i) i (1+ i)
                  len (tc:ent-length e)
                  mid (tc:ent-center e))
            (if (and len mid)
              (progn
                (tc:add-text mid (strcat prefix "  L=" (tc:fmt (* len fac) 2) "m") th "MC" "TCAD_MEP_TAG")
                (setq cnt (1+ cnt)))))
          (princ (strcat "\n[THOMAS-CAD] " (itoa cnt) " label pipa/duct dibuat."))))))
  (princ))

(princ)
