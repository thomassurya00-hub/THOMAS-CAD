;;; ---------------------------------------------------------------
;;; TCAD_TOOLS.lsp - Productivity & Drawing Index Suite (v5.0)
;;; Commands  : TC_DWGINDEX (Daftar Gambar Otomatis),
;;;             TC_AUTODIM  (Auto-Dimensi Polyline/Garis),
;;;             TC_SLOPE    (Kalkulator & Tag Kemiringan),
;;;             TC_PURGEALL (Quick Clean & Audit DWG)
;;; Compatible: AutoCAD 2018-2026 (Windows)
;;; ---------------------------------------------------------------
(vl-load-com)

;;; ---------- 1. TC_DWGINDEX: Daftar Gambar Otomatis -----------
(defun tc:frame-title (f / best d res p txt)
  ;; Cari teks judul terpanjang di dalam frame (selain nomor gambar)
  (setq best nil)
  (if *bpg-txt*
    (foreach x *bpg-txt*
      (setq p (car x) txt (cadr x))
      (if (and (< (nth 1 f) (car p) (nth 3 f))
               (< (nth 2 f) (cadr p) (nth 4 f)))
        (setq res txt))))
  (if res res "-"))

(defun c:TC_DWGINDEX ( / *error* srcMode mode pat sortIdx frames pages i f no
                         w h scaleEst lays doc lay rows lines fn id act)
  (defun *error* (msg)
    (if (not (wcmatch (strcase (if msg msg "")) "*CANCEL*,*QUIT*,*EXIT*"))
      (princ (strcat "\nTC_DWGINDEX error: " msg)))
    (princ))

  (setq srcMode 0 mode "0" pat "*KOP*" sortIdx "0")
  (setq fn
    (tc:dcl-write
      '("tc_dwgidx : dialog { label = \"[THOMAS-CAD] Daftar Gambar Otomatis (Drawing List)\";"
        " : popup_list { key = \"src\"; label = \"Sumber Daftar\"; }"
        " : popup_list { key = \"mode\"; label = \"Deteksi Frame\"; }"
        " : edit_box { key = \"pat\"; label = \"Nama Layer / Blok\"; edit_width = 22; }"
        " : popup_list { key = \"sort\"; label = \"Urutan Frame\"; }"
        " ok_cancel; }")))
  (setq id (load_dialog fn))

  (defun tc:di-sync ()
    (mode_tile "mode" (if (= srcMode 0) 0 1))
    (mode_tile "pat"  (if (= srcMode 0) 0 1))
    (mode_tile "sort" (if (= srcMode 0) 0 1)))

  (if (and (> id 0) (new_dialog "tc_dwgidx" id))
    (progn
      (tc:dcl-fill "src"  '("Scan Frame KOP di Model Space (seperti TOM)" "Scan Layout Tabs (Paper Space)"))
      (tc:dcl-fill "mode" '("Layer frame" "Nama blok"))
      (tc:dcl-fill "sort" '("Kiri>kanan, baris atas dulu"
                            "Kiri>kanan, baris bawah dulu"
                            "Atas>bawah, kolom kiri dulu"
                            "Atas>bawah, kolom kanan dulu"))
      (set_tile "src" (itoa srcMode)) (set_tile "mode" mode)
      (set_tile "pat" pat) (set_tile "sort" sortIdx)
      (tc:di-sync)
      (action_tile "src" "(setq srcMode (atoi $value))(tc:di-sync)")
      (action_tile "accept"
        "(setq srcMode (atoi (get_tile \"src\")) mode (get_tile \"mode\") pat (get_tile \"pat\") sortIdx (get_tile \"sort\"))(done_dialog 1)")
      (action_tile "cancel" "(done_dialog 0)")
      (setq act (start_dialog))))
  (tc:dcl-cleanup id fn)

  (if (= act 1)
    (progn
      (setq rows nil lines nil)
      (if (= srcMode 0)
        (progn
          (setq *bpg-txt* (bpg:texts)
                frames (bpg:scan mode pat)
                pages (if frames (bpg:sort frames sortIdx)))
          (if (not pages)
            (alert (strcat "Tidak ada frame KOP ditemukan untuk pola '" pat "'."))
            (progn
              (setq i 1
                    lines (list (strcat "Daftar Gambar Model Space (" (itoa (length pages)) " lembar)")
                                "----------------------------------------------------------------"))
              (foreach f pages
                (setq no (bpg:number f)
                      w (- (nth 3 f) (nth 1 f))
                      h (- (nth 4 f) (nth 2 f))
                      ;; Estimasi skala terhadap A3 (420 mm) bila unit mm
                      scaleEst (if (> w 500.0) (strcat "1:" (itoa (tc:round (/ w 420.0)))) "Fit")
                      rows (append rows (list (list (itoa i) no "Model" (strcat (tc:fmt w 0) "x" (tc:fmt h 0)) scaleEst)))
                      lines (append lines (list (strcat (itoa i) ". " no "  |  " (tc:fmt w 0) "x" (tc:fmt h 0) "  |  Est. " scaleEst)))
                      i (1+ i))))))
        ;; Mode 1: Layout Tabs
        (progn
          (setq doc (vla-get-activedocument (vlax-get-acad-object))
                lays (vla-get-layouts doc)
                i 1
                lines (list "Daftar Gambar Layout Tabs" "----------------------------------------------------------------"))
          (vlax-for lay lays
            (if (/= (strcase (vla-get-name lay)) "MODEL")
              (progn
                (setq rows (append rows (list (list (itoa i) (vla-get-name lay) "Layout" (vla-get-canonicalmedianame lay) "1:1")))
                      lines (append lines (list (strcat (itoa i) ". " (vla-get-name lay) "  |  " (vla-get-canonicalmedianame lay))))
                      i (1+ i)))))))
      (if rows
        (tc:show-report
          "DAFTAR GAMBAR (DRAWING LIST)"
          lines
          '("No" "Nomor / Nama Lembar" "Ruang" "Ukuran" "Skala")
          rows
          "THOMAS-CAD_Daftar_Gambar"))))
  (princ))

;;; ---------- 2. TC_AUTODIM: Auto-Dimensi Polyline & Garis -------
(defun c:TC_AUTODIM ( / *error* offDist ss i e ed typ pts j p1 p2 ang dPt cnt oldCmd)
  (defun *error* (msg)
    (if oldCmd (setvar "CMDECHO" oldCmd))
    (if (not (wcmatch (strcase (if msg msg "")) "*CANCEL*,*QUIT*,*EXIT*"))
      (princ (strcat "\nTC_AUTODIM error: " msg)))
    (princ))

  (setq offDist (getdist (strcat "\nJarak offset garis dimensi <" (tc:fmt (* 2.5 (tc:text-height-default)) 1) ">: ")))
  (if (not offDist) (setq offDist (* 2.5 (tc:text-height-default))))
  (princ "\nPilih LINE atau POLYLINE yang akan diberi dimensi otomatis: ")
  (setq ss (ssget '((0 . "LINE,LWPOLYLINE"))))
  (if ss
    (progn
      (setq oldCmd (getvar "CMDECHO"))
      (setvar "CMDECHO" 0)
      (tc:ensure-layer "TCAD_DIM" 2)
      (setq i 0 cnt 0)
      (repeat (sslength ss)
        (setq e (ssname ss i) i (1+ i)
              ed (entget e)
              typ (cdr (assoc 0 ed)))
        (cond
          ((= typ "LINE")
           (setq p1 (cdr (assoc 10 ed))
                 p2 (cdr (assoc 11 ed))
                 ang (angle p1 p2)
                 dPt (polar (list (* 0.5 (+ (car p1) (car p2))) (* 0.5 (+ (cadr p1) (cadr p2))))
                            (+ ang (/ (tc:pi) 2.0)) offDist))
           (command "_.DIMALIGNED" p1 p2 dPt)
           (vl-catch-all-apply 'vla-put-layer (list (vlax-ename->vla-object (entlast)) "TCAD_DIM"))
           (setq cnt (1+ cnt)))
          ((= typ "LWPOLYLINE")
           (setq pts nil)
           (foreach x ed (if (= (car x) 10) (setq pts (append pts (list (cdr x))))))
           (if (= 1 (logand 1 (cdr (assoc 70 ed))))
             (setq pts (append pts (list (car pts)))))
           (setq j 0)
           (repeat (1- (length pts))
             (setq p1 (nth j pts)
                   p2 (nth (1+ j) pts)
                   j (1+ j))
             (if (> (distance p1 p2) 1e-4)
               (progn
                 (setq ang (angle p1 p2)
                       dPt (polar (list (* 0.5 (+ (car p1) (car p2))) (* 0.5 (+ (cadr p1) (cadr p2))))
                                  (+ ang (/ (tc:pi) 2.0)) offDist))
                 (command "_.DIMALIGNED" p1 p2 dPt)
                 (vl-catch-all-apply 'vla-put-layer (list (vlax-ename->vla-object (entlast)) "TCAD_DIM"))
                 (setq cnt (1+ cnt))))))))
      (setvar "CMDECHO" oldCmd)
      (princ (strcat "\n[THOMAS-CAD] " (itoa cnt) " dimensi dibuat di layer TCAD_DIM."))))
  (princ))

;;; ---------- 3. TC_SLOPE: Kalkulator & Tag Kemiringan -----------
(defun c:TC_SLOPE ( / *error* p1 p2 dx dy pct rat deg ang mid sz)
  (defun *error* (msg)
    (if (not (wcmatch (strcase (if msg msg "")) "*CANCEL*,*QUIT*,*EXIT*"))
      (princ (strcat "\nTC_SLOPE error: " msg)))
    (princ))

  (if (and (setq p1 (getpoint "\nKlik titik awal kemiringan: "))
           (setq p2 (getpoint p1 "\nKlik titik akhir kemiringan: ")))
    (progn
      (setq dx (abs (- (car p2) (car p1)))
            dy (abs (- (cadr p2) (cadr p1))))
      (if (< dx 1e-6)
        (alert "Garis vertikal (kemiringan 90 derajat / tak hingga).")
        (progn
          (setq pct (* (/ dy dx) 100.0)
                rat (if (> dy 1e-6) (/ dx dy) 9999.0)
                deg (* (/ (atan (/ dy dx)) (tc:pi)) 180.0)
                ang (angle p1 p2)
                mid (list (* 0.5 (+ (car p1) (car p2))) (* 0.5 (+ (cadr p1) (cadr p2))))
                sz (tc:text-height-default))
          (tc:ensure-layer "TCAD_SLOPE" 3)
          (tc:add-line p1 p2 "TCAD_SLOPE")
          (tc:add-text (list (car mid) (+ (cadr mid) (* sz 1.1)))
            (strcat "SLOPE " (tc:fmt pct 2) "% (1:" (tc:fmt rat 1) " | " (tc:fmt deg 1) " deg)")
            sz "C" "TCAD_SLOPE")
          (princ (strcat "\n[THOMAS-CAD] Slope = " (tc:fmt pct 2) "% | 1:" (tc:fmt rat 1) " | " (tc:fmt deg 2) " deg"))))))
  (princ))

;;; ---------- 4. TC_PURGEALL: Quick Clean & Audit DWG ------------
(defun c:TC_PURGEALL ( / oldCmd)
  (setq oldCmd (getvar "CMDECHO"))
  (setvar "CMDECHO" 0)
  (command "_.-PURGE" "_A" "*" "_N")
  (command "_.-PURGE" "_R" "*" "_N")
  (command "_.AUDIT" "_Y")
  (setvar "CMDECHO" oldCmd)
  (princ "\n[THOMAS-CAD] Gambar dibersihkan (PURGE All + Regapps + AUDIT).")
  (princ))

(princ)
