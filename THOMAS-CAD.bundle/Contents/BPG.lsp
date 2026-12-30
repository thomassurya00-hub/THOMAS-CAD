;;; ---------------------------------------------------------------
;;; BPG.lsp  -  Batch Plot Gabung: semua frame di Model -> 1 PDF
;;; Command : TOM
;;; Author  : By Thomas Surya
;;; Objects : frame berupa BLOK atau POLYLINE TERTUTUP di Model
;;; Output  : satu file PDF multi-halaman
;;; Needs   : AutoCAD full (bukan LT), Windows
;;; Load    : APPLOAD -> BPG.lsp, lalu ketik TOM
;;; Cara    : tiap frame dibuatkan page setup sementara (BPG_001..),
;;;           lalu salinan gambar di-PUBLISH jadi PDF multi-sheet.
;;; ---------------------------------------------------------------
(vl-load-com)

;;; ---------- util -----------------------------------------------
(defun bpg:get (k cfg) (cdr (assoc k cfg)))

(defun bpg:put (k v cfg)
  (if (assoc k cfg)
    (subst (cons k v) (assoc k cfg) cfg)
    (cons (cons k v) cfg)))

;; escape karakter wildcard pada nama layer / blok
(defun bpg:esc (s / i c r)
  (setq i 1 r "")
  (repeat (strlen s)
    (setq c (substr s i 1))
    (if (member c '("#" "@" "." "*" "?" "~" "[" "]" "-" "," "`"))
      (setq r (strcat r "`" c))
      (setq r (strcat r c)))
    (setq i (1+ i)))
  r)

(defun bpg:pos (item lst / p)
  (if (setq p (member item lst))
    (- (length lst) (length p))
    0))

(defun bpg:varlist (v)
  (vlax-safearray->list (vlax-variant-value v)))

;;; ---------- profil (tersimpan di registry) ---------------------
(defun bpg:default ()
  (list (cons "mode" "0") (cons "pattern" "*KOP*")
        (cons "sort" "0") (cons "device" "DWG To PDF.pc3")
        (cons "media" "ISO_full_bleed_A3_(420.00_x_297.00_MM)")
        (cons "ctb" "monochrome.ctb") (cons "orient" "0")
        (cons "fit" "1") (cons "scale" "100") (cons "lw" "1")
        (cons "flip" "0") (cons "folder" (getvar "DWGPREFIX"))
        (cons "name" (vl-filename-base (getvar "DWGNAME")))
        (cons "stamp" "0") (cons "open" "1")
        (cons "tepi" nil) (cons "share" "0")
        (cons "wa" "") (cons "gdir" "") (cons "auto" "0") (cons "rar" "0") (cons "fast" "0") (cons "anim" "1")))

(defun bpg:load (n / s saved cfg)
  (setq cfg (bpg:default))
  (if (setq s (getenv (strcat "BPGProfil" n)))
    (progn
      (setq saved (read s))
      (foreach p saved (setq cfg (bpg:put (car p) (cdr p) cfg)))))
  cfg)

(defun bpg:save (n cfg)
  (setenv (strcat "BPGProfil" n) (vl-prin1-to-string cfg)))

;;; ---------- frame ----------------------------------------------
(defun bpg:effname (e)
  (vla-get-effectivename (vlax-ename->vla-object e)))

(defun bpg:match (e mode pat / ed typ)
  (setq ed (entget e) typ (cdr (assoc 0 ed)))
  (if (= mode "0")                     ; berdasarkan layer
    (and (wcmatch (strcase (cdr (assoc 8 ed))) (strcase pat))
         (or (= typ "INSERT")
             (and (= typ "LWPOLYLINE")
                  (= 1 (logand 1 (cdr (assoc 70 ed)))))))
    (and (= typ "INSERT")              ; berdasarkan nama blok
         (wcmatch (strcase (bpg:effname e)) (strcase pat)))))

(defun bpg:box (e / mn mx)
  (if (not (vl-catch-all-error-p
             (vl-catch-all-apply 'vla-getboundingbox
               (list (vlax-ename->vla-object e) 'mn 'mx))))
    (progn
      (setq mn (vlax-safearray->list mn)
            mx (vlax-safearray->list mx))
      (list e (car mn) (cadr mn) (car mx) (cadr mx)))))

;; a berada di dalam b ?
(defun bpg:inside (a b / tol)
  (setq tol (* 0.002 (- (nth 3 b) (nth 1 b))))
  (and (>= (nth 1 a) (- (nth 1 b) tol))
       (>= (nth 2 a) (- (nth 2 b) tol))
       (<= (nth 3 a) (+ (nth 3 b) tol))
       (<= (nth 4 a) (+ (nth 4 b) tol))))

;; buang garis tepi dalam dan frame yang dobel
(defun bpg:clean (lst / out f)
  (foreach f lst
    (if (not (vl-some '(lambda (g) (bpg:inside f g)) out))
      (progn
        (setq out (vl-remove-if '(lambda (g) (bpg:inside g f)) out))
        (setq out (append out (list f))))))
  out)

(defun bpg:collect (ss mode pat / i e b lst)
  (setq i 0)
  (if ss
    (repeat (sslength ss)
      (setq e (ssname ss i) i (1+ i))
      (if (and (bpg:match e mode pat) (setq b (bpg:box e)))
        (setq lst (cons b lst)))))
  (bpg:clean (reverse lst)))

(defun bpg:scan (mode pat)
  (bpg:collect
    (ssget "_X" '((0 . "INSERT,LWPOLYLINE") (410 . "Model")))
    mode pat))

;;; ---------- tepi cetak -----------------------------------------
;; m = (kiri bawah kanan atas), perbandingan terhadap ukuran frame
(defun bpg:expand (lst m)
  (if m
    (mapcar
      '(lambda (f / w h)
         (setq w (- (nth 3 f) (nth 1 f)) h (- (nth 4 f) (nth 2 f)))
         (list (car f)
               (- (nth 1 f) (* (car m) w))
               (- (nth 2 f) (* (cadr m) h))
               (+ (nth 3 f) (* (caddr m) w))
               (+ (nth 4 f) (* (cadddr m) h))))
      lst)
    lst))

;; user menunjuk tepi terluar pada SATU frame, berlaku untuk semua
(defun bpg:picktepi (frames / p1 p2 x1 y1 x2 y2 f w h osm)
  (setq osm (getvar "OSMODE"))
  (setvar "OSMODE" 1)
  (if (and (setq p1 (getpoint "\nPada SATU frame, klik sudut terluar pertama: "))
           (setq p2 (getcorner p1 "\nKlik sudut terluar di seberangnya: ")))
    (progn
      (setq p1 (trans p1 1 0) p2 (trans p2 1 0)
            x1 (min (car p1) (car p2)) x2 (max (car p1) (car p2))
            y1 (min (cadr p1) (cadr p2)) y2 (max (cadr p1) (cadr p2))
            f (vl-some
                '(lambda (g)
                   (if (and (< x1 (bpg:cx g) x2) (< y1 (bpg:cy g) y2)) g))
                frames))))
  (setvar "OSMODE" osm)
  (if f
    (progn
      (setq w (bpg:w f) h (bpg:h f))
      (list (/ (- (nth 1 f) x1) w) (/ (- (nth 2 f) y1) h)
            (/ (- x2 (nth 3 f)) w) (/ (- y2 (nth 4 f)) h)))))

;;; ---------- urutan ---------------------------------------------
(defun bpg:cx (f) (/ (+ (nth 1 f) (nth 3 f)) 2.0))
(defun bpg:cy (f) (/ (+ (nth 2 f) (nth 4 f)) 2.0))

(defun bpg:by (lst key cmp)
  (mapcar '(lambda (i) (nth i lst))
          (vl-sort-i (mapcar key lst) cmp)))

;; kelompokkan per baris/kolom lalu urutkan isinya
(defun bpg:group (lst key1 cmp1 key2 cmp2 size / s ref grp out f)
  (setq s (bpg:by lst key1 cmp1))
  (foreach f s
    (if (and grp (> (abs (- (apply key1 (list f)) ref)) (* 0.5 (apply size (list f)))))
      (setq out (append out (bpg:by (reverse grp) key2 cmp2))
            grp nil))
    (if (not grp) (setq ref (apply key1 (list f))))
    (setq grp (cons f grp)))
  (if grp (setq out (append out (bpg:by (reverse grp) key2 cmp2))))
  out)

(defun bpg:h (f) (- (nth 4 f) (nth 2 f)))
(defun bpg:w (f) (- (nth 3 f) (nth 1 f)))

(defun bpg:sort (lst s)
  (cond
    ((< (length lst) 2) lst)
    ((= s "0") (bpg:group lst 'bpg:cy '> 'bpg:cx '< 'bpg:h)) ; baris atas
    ((= s "1") (bpg:group lst 'bpg:cy '< 'bpg:cx '< 'bpg:h)) ; baris bawah
    ((= s "2") (bpg:group lst 'bpg:cx '< 'bpg:cy '> 'bpg:w)) ; kolom kiri
    ((= s "3") (bpg:group lst 'bpg:cx '> 'bpg:cy '> 'bpg:w)) ; kolom kanan
    (t lst)))                                               ; urutan pilih

;;; ---------- plotter --------------------------------------------
(defun bpg:setups ()
  (vla-get-plotconfigurations
    (vla-get-activedocument (vlax-get-acad-object))))

(defun bpg:delsetups ( / lst)
  (vlax-for p (bpg:setups)
    (if (wcmatch (vla-get-name p) "BPG_*") (setq lst (cons p lst))))
  (foreach p lst (vl-catch-all-apply 'vla-delete (list p))))

(defun bpg:setdevice (ps dev)
  (vl-catch-all-apply 'vla-put-configname (list ps dev))
  (vla-refreshplotdeviceinfo ps))

(defun bpg:pt2 (p / a)
  (setq a (vlax-make-safearray vlax-vbDouble '(0 . 1)))
  (vlax-safearray-fill a (list (car p) (cadr p)))
  a)

(defun bpg:makesetup (name f cfg / ps p1 p2 pw ph land rot)
  (setq ps (vla-add (bpg:setups) name :vlax-true))
  (bpg:setdevice ps (bpg:get "device" cfg))
  (vla-put-canonicalmedianame ps (bpg:get "media" cfg))
  (vla-put-paperunits ps 1)
  ;; jendela plot memakai koordinat DCS
  (setq p1 (trans (list (nth 1 f) (nth 2 f) 0.0) 0 2)
        p2 (trans (list (nth 3 f) (nth 4 f) 0.0) 0 2))
  (vla-setwindowtoplot ps (bpg:pt2 p1) (bpg:pt2 p2))
  (vla-put-plottype ps 4)
  (if (= (bpg:get "fit" cfg) "1")
    (progn (vla-put-usestandardscale ps :vlax-true)
           (vla-put-standardscale ps 0))
    (progn (vla-put-usestandardscale ps :vlax-false)
           (vla-setcustomscale ps 1.0 (atof (bpg:get "scale" cfg)))))
  (vla-put-centerplot ps :vlax-true)
  ;; rotasi
  (vla-getpapersize ps 'pw 'ph)
  (setq land (cond ((= (bpg:get "orient" cfg) "1") t)
                   ((= (bpg:get "orient" cfg) "2") nil)
                   (t (>= (bpg:w f) (bpg:h f))))
        rot (if (= land (> pw ph)) 0 1))
  (if (= (bpg:get "flip" cfg) "1") (setq rot (+ rot 2)))
  (vla-put-plotrotation ps rot)
  (if (/= (bpg:get "ctb" cfg) "(tanpa)")
    (progn
      (vl-catch-all-apply 'vla-put-stylesheet (list ps (bpg:get "ctb" cfg)))
      (vla-put-plotwithplotstyles ps :vlax-true)))
  (vla-put-plotwithlineweights ps
    (if (= (bpg:get "lw" cfg) "1") :vlax-true :vlax-false)))

;;; ---------- preview --------------------------------------------
;; 1 halaman di jendela preview AutoCAD; page setup Model dikembalikan
(defun bpg:preview (f cfg / doc lay bak ps res)
  (setq doc (vla-get-activedocument (vlax-get-acad-object))
        lay (vla-get-activelayout doc))
  (bpg:delsetups)
  (setq bak (vla-add (bpg:setups) "BPG_BAK" :vlax-true))
  (vla-copyfrom bak lay)
  (bpg:makesetup "BPG_PRE" f cfg)
  (setq ps (vla-item (bpg:setups) "BPG_PRE"))
  (vla-copyfrom lay ps)
  (princ "\nTekan Esc atau Enter untuk menutup preview.")
  (setq res (vl-catch-all-apply 'vla-displayplotpreview
              (list (vla-get-plot doc) 1)))
  (vla-copyfrom lay bak)
  (bpg:delsetups)
  (if (vl-catch-all-error-p res)
    (alert (strcat "Preview gagal: " (vl-catch-all-error-message res)))))

;;; ---------- bagikan --------------------------------------------
;; teks aman untuk string PowerShell bertanda kutip tunggal
(defun bpg:psq (str / i c r)
  (setq i 1 r "")
  (repeat (strlen str)
    (setq c (substr str i 1))
    (cond ((= c "'") (setq r (strcat r "''")))
          ((/= c "\"") (setq r (strcat r c))))
    (setq i (1+ i)))
  (strcat "'" r "'"))

(defun bpg:ps (script)
  (startapp "powershell"
    (strcat "-NoProfile -WindowStyle Hidden -Command \"" script "\"")))

;; buka WhatsApp Desktop -> cari nama -> tempel PDF (-> kirim bila auto)
(defun bpg:whatsapp (pdf name auto after / file)
  (setq file (strcat "Set-Clipboard -LiteralPath " (bpg:psq pdf) ";")
        name (vl-string-trim " " name))
  (if (= name "")
    (progn
      (bpg:ps (strcat file "Start-Process 'whatsapp://'" after))
      (alert "PDF sudah disalin.\nPilih chat, tekan Ctrl+V, lalu Kirim."))
    (bpg:ps
      (strcat
        "$w=New-Object -ComObject WScript.Shell;"
        "try{"
        "Set-Clipboard -Value " (bpg:psq name) ";"
        "Start-Process 'whatsapp://' -ErrorAction Stop;"
        ;; tunggu jendela WhatsApp, maksimal 20 detik
        "$ok=$false;foreach($i in 1..20){Start-Sleep 1;"
        "if($w.AppActivate('WhatsApp')){$ok=$true;break}};"
        "if(-not $ok){throw 'Jendela WhatsApp tidak ditemukan.'};"
        "Start-Sleep 3;$null=$w.AppActivate('WhatsApp');"
        "$w.SendKeys('{ESC}');Start-Sleep 1;"
        "$w.SendKeys('^%/');Start-Sleep 1;"
        "$w.SendKeys('^a');$w.SendKeys('^v');Start-Sleep 3;"
        "$w.SendKeys('{ENTER}');Start-Sleep 2;"
        file
        ;; panggil ulang WhatsApp ke depan, coba sampai 5 kali
        "Start-Process 'whatsapp://';$ok=$false;"
        "foreach($i in 1..5){Start-Sleep 1;"
        "if($w.AppActivate('WhatsApp')){$ok=$true;break}};"
        (if (= auto "1")
          ;; kirim otomatis hanya bila fokus terbukti di WhatsApp
          "if(-not $ok){throw 'Fokus WhatsApp tidak bisa dipastikan.'};"
          "")
        "Start-Sleep 1;$w.SendKeys('^v');"
        (if (= auto "1")
          (strcat "Start-Sleep 4;"
                  "if($w.AppActivate('WhatsApp')){$w.SendKeys('{ENTER}')}")
          "")
        "}catch{"
        file
        "$null=$w.Popup('WhatsApp gagal: '+$_.Exception.Message+' PDF sudah disalin, tempel manual.')"
        "}"
        after))))

(defun bpg:gdrive (pdf dir / dst)
  (if (and (/= dir "") (vl-file-directory-p (vl-string-right-trim "\\" dir)))
    (progn
      (setq dst (strcat (vl-string-right-trim "\\" dir) "\\"
                        (vl-filename-base pdf) ".pdf"))
      (cond
        ((= (strcase dst) (strcase pdf))
         (princ "\nPDF sudah berada di folder Google Drive."))
        ((and (findfile dst) (not (vl-file-delete dst)))
         (alert "File di Google Drive sedang terbuka, tidak bisa diganti."))
        ((vl-file-copy pdf dst)
         (princ (strcat "\nDisalin ke Google Drive: " dst)))
        (t (alert "Gagal menyalin ke folder Google Drive."))))
    (progn
      (startapp "explorer" "https://drive.google.com/drive/my-drive")
      (startapp "explorer" (strcat "/select,\"" pdf "\""))
      (alert "Seret file PDF yang tersorot ke halaman Google Drive."))))

;; how: 0 tidak, 1 WhatsApp, 2 Google Drive, 3 keduanya
(defun bpg:share (pdf how name dir auto after)
  (if (and pdf (findfile pdf))
    (progn
      (if (member how '("2" "3")) (bpg:gdrive pdf dir))
      (if (member how '("1" "3")) (bpg:whatsapp pdf name auto after)))
    (alert "Belum ada PDF. Buat PDF dulu.")))

;;; ---------- RAR ------------------------------------------------
(defun bpg:rarexe ()
  (vl-some
    '(lambda (p) (if (and p (findfile p)) p))
    (list (vl-registry-read "HKEY_LOCAL_MACHINE\\SOFTWARE\\WinRAR" "exe64")
          (strcat (cond ((getenv "ProgramW6432")) ("C:\\Program Files"))
                  "\\WinRAR\\WinRAR.exe")
          "C:\\Program Files (x86)\\WinRAR\\WinRAR.exe")))

;; jalankan dan tunggu sampai selesai
(defun bpg:run (cmd / sh)
  (setq sh (vlax-create-object "WScript.Shell"))
  (vl-catch-all-apply 'vlax-invoke-method (list sh 'Run cmd 0 :vlax-true))
  (vlax-release-object sh))

;; cari file xref: path tersimpan, relatif terhadap gambar, atau sefolder
(defun bpg:findxref (p / dir nm)
  (setq dir (getvar "DWGPREFIX")
        nm (strcat (vl-filename-base p)
                   (cond ((vl-filename-extension p)) (".dwg"))))
  (cond
    ((and (wcmatch p "?:*,\\\\*") (findfile p)) (findfile p))
    ((findfile (strcat dir p)))
    ((findfile (strcat dir nm)))
    ((findfile p))
    ((findfile nm))))

;; semua xref DWG (termasuk nested) -> (ditemukan hilang)
(defun bpg:xrefs ( / b p f names found lost)
  (setq b (tblnext "BLOCK" t))
  (while b
    (if (= 4 (logand 4 (cdr (assoc 70 b))))
      (progn
        (setq p (cdr (assoc 1 b)) f (bpg:findxref p))
        (cond
          ((not f) (setq lost (cons p lost)))
          ((not (member (strcase (strcat (vl-filename-base f) ".dwg")) names))
           (setq names (cons (strcase (strcat (vl-filename-base f) ".dwg")) names)
                 found (cons f found))))))
    (setq b (tblnext "BLOCK")))
  (list found lost))

;; arsip berisi PDF + salinan DWG + xref, nama sama dengan PDF
(defun bpg:makerar (pdf / name dir dwg base out exe q refs files msg)
  (setq name (vl-filename-base pdf)
        base (substr pdf 1 (- (strlen pdf) 4))
        dir (strcat (getvar "TEMPPREFIX") "bpgrar_" (itoa (getvar "MILLISECS")))
        dwg (strcat dir "\\" name ".dwg")
        exe (bpg:rarexe)
        out (strcat base (if exe ".rar" ".zip")))
  (vl-mkdir dir)
  (command "_.SAVE" dwg)
  (while (> (getvar "CMDACTIVE") 0) (command ""))
  (cond
    ((not (findfile dwg)) (alert "Salinan DWG gagal, arsip tidak dibuat."))
    ((and (findfile out) (not (vl-file-delete out)))
     (alert "Arsip lama sedang terbuka, tutup dulu."))
    (t
     (setq q "\""
           refs (bpg:xrefs)
           files (append (list pdf dwg) (car refs)))
     (if exe
       (bpg:run (strcat q exe q " a -ep -ibck " q out q
                        (apply 'strcat
                          (mapcar '(lambda (f) (strcat " " q f q)) files))))
       (bpg:run (strcat "powershell -NoProfile -Command \"Compress-Archive -LiteralPath "
                        (bpg:psq (car files))
                        (apply 'strcat
                          (mapcar '(lambda (f) (strcat "," (bpg:psq f))) (cdr files)))
                        " -DestinationPath " (bpg:psq out) "\"")))
     (princ (strcat "\nXref dimasukkan: " (itoa (length (car refs)))))
     (cond
       ((not (findfile out)) (alert "Arsip gagal dibuat."))
       (exe (princ (strcat "\nRAR: " out)))
       (t (alert (strcat "WinRAR tidak ditemukan, dibuat ZIP:\n" out))))))
  (vl-file-delete dwg)
  (vl-catch-all-apply 'vl-file-delete (list dir)))

;;; ---------- animasi loading ------------------------------------
;; roket ke bulan (jendela kecil di pojok kanan bawah):
;; ringan, hanya digambar ulang saat progress berubah.
;; Progress dibaca dari jendela "Publish Job Progress" AutoCAD tiap 4 detik.
(defun bpg:flag () (strcat (getvar "TEMPPREFIX") "bpg_anim.flag"))

(defun bpg:anim-start (total / fh sh)
  (if (setq fh (open (bpg:flag) "w"))
    (progn
      (close fh)
      (setq sh (vlax-create-object "WScript.Shell"))
      (vl-catch-all-apply 'vlax-invoke-method
        (list sh 'Run
          (strcat "powershell -NoProfile -STA -WindowStyle Hidden -Command \""
      "$flag=" (bpg:psq (bpg:flag)) ";$total=[Math]::Max(1," (itoa total) ");"
      "Add-Type -AssemblyName System.Windows.Forms,System.Drawing,UIAutomationClient,UIAutomationTypes;"
      "$wa=[Windows.Forms.Screen]::PrimaryScreen.WorkingArea;$w=360;$h=140;"
      "$f=New-Object Windows.Forms.Form;$f.FormBorderStyle='None';$f.StartPosition='Manual';"
      "$f.Location=New-Object Drawing.Point(($wa.Right-$w-12),($wa.Bottom-$h-12));"
      "$f.TopMost=$true;$f.ShowInTaskbar=$false;$f.ClientSize=New-Object Drawing.Size($w,$h);"
      "$p=New-Object Windows.Forms.PictureBox;$p.Dock='Fill';$f.Controls.Add($p);"
      "$bmp=New-Object Drawing.Bitmap($w,$h);$g=[Drawing.Graphics]::FromImage($bmp);"
      "$g.SmoothingMode='AntiAlias';$g.TextRenderingHint='ClearTypeGridFit';$p.Image=$bmp;"
      "function col($r,$gr,$b){[Drawing.Color]::FromArgb($r,$gr,$b)};"
      "function pt([float]$x,[float]$y){New-Object Drawing.PointF($x,$y)};"
      "$bg=col 20 24 36;"
      "$bdr=New-Object Drawing.Pen((col 52 65 85),1);"
      "$star=New-Object Drawing.SolidBrush([Drawing.Color]::SlateGray);"
      "$moon=New-Object Drawing.SolidBrush((col 226 232 240));"
      "$crater=New-Object Drawing.SolidBrush((col 148 163 184));"
      "$glow=New-Object Drawing.Pen([Drawing.Color]::FromArgb(90,253,224,71),3);"
      "$arcPen=New-Object Drawing.Pen((col 71 85 105),1.5);$arcPen.DashStyle='Dash';"
      "$trailPen=New-Object Drawing.Pen((col 56 189 248),2.5);"
      "$padPen=New-Object Drawing.Pen((col 148 163 184),3);"
      "$nose=New-Object Drawing.SolidBrush((col 248 113 113));"
      "$body=New-Object Drawing.SolidBrush((col 241 245 249));"
      "$win=New-Object Drawing.SolidBrush((col 56 189 248));"
      "$fin=New-Object Drawing.SolidBrush((col 239 68 68));"
      "$flame=New-Object Drawing.SolidBrush((col 251 146 60));"
      "$fCore=New-Object Drawing.SolidBrush((col 254 240 138));"
      "$track=New-Object Drawing.SolidBrush((col 51 65 85));"
      "$barRun=New-Object Drawing.SolidBrush((col 56 189 248));"
      "$barDone=New-Object Drawing.SolidBrush((col 34 197 94));"
      "$wBr=[Drawing.Brushes]::White;"
      "$sBr=New-Object Drawing.SolidBrush((col 180 192 208));"
      "$xBr=New-Object Drawing.SolidBrush((col 120 136 160));"
      "$f1=New-Object Drawing.Font('Segoe UI',12,[Drawing.FontStyle]::Bold);"
      "$f2=New-Object Drawing.Font('Segoe UI',8.5);"
      "$rFmt=New-Object Drawing.StringFormat;$rFmt.Alignment='Far';"
      "$stars=@(@(18,16),@(52,26),@(88,12),@(118,34),@(146,18),@(182,14),@(215,28),@(248,16),@(274,30),@(292,14),@(68,52),@(136,64),@(202,58),@(258,60),@(338,68));"
      "$script:k=0;$script:tot=$total;$script:n=0;$script:end=0;$script:last='';$script:dlg=$null;"
      "$all=[Windows.Automation.Condition]::TrueCondition;"
      "function finddlg{"
      "$ids=@(Get-Process acad -ErrorAction SilentlyContinue|ForEach-Object{$_.Id});"
      "foreach($wn in [Windows.Automation.AutomationElement]::RootElement.FindAll('Children',$all)){"
      "if($ids -contains $wn.Current.ProcessId){"
      "if($wn.Current.Name -like '*Publish Job Progress*'){$script:dlg=$wn;return};"
      "foreach($c in $wn.FindAll('Children',$all)){"
      "if($c.Current.Name -like '*Publish Job Progress*'){$script:dlg=$c;return}}}}};"
      "function prog{try{"
      "if(-not $script:dlg){finddlg};"
      "if($script:dlg){foreach($e in $script:dlg.FindAll('Descendants',$all)){"
      "if($e.Current.Name -match 'Sheet (\\d+) Of (\\d+)'){"
      "$script:k=[int]$matches[1];$script:tot=[Math]::Max(1,[int]$matches[2]);return}}}"
      "}catch{$script:dlg=$null}};"
      "function rxy([double]$u){"
      "$rx=32.0+254.0*$u;$ry=60.0-16.0*$u-68.0*$u*(1.0-$u);"
      "$dy=-84.0+136.0*$u;"
      "$ang=[Math]::Atan2($dy,254.0)*180.0/[Math]::PI;"
      "@($rx,$ry,$ang)};"
      "function draw([int]$pct,[int]$k,[int]$tot,[int]$end){"
      "$g.Clear($bg);"
      "foreach($st in $stars){$g.FillEllipse($star,$st[0],$st[1],2,2)};"
      "$pts=New-Object 'Drawing.PointF[]' 21;"
      "for($i=0;$i -le 20;$i++){$q=rxy ($i/20.0);$pts[$i]=pt $q[0] $q[1]};"
      "$g.DrawLines($arcPen,$pts);"
      "$u=[Math]::Max(0.0,[Math]::Min(1.0,$pct/100.0));"
      "if($u -gt 0.0){$sp=[Math]::Max(2,[int]([Math]::Ceiling($u*20)));"
      "$tp=New-Object 'Drawing.PointF[]' ($sp+1);"
      "for($i=0;$i -le $sp;$i++){$q=rxy ($u*$i/$sp);$tp[$i]=pt $q[0] $q[1]};"
      "$g.DrawLines($trailPen,$tp)};"
      "$g.DrawLine($padPen,18,62,46,62);"
      "if($end -gt 0){$g.DrawEllipse($glow,297,21,44,44)};"
      "$g.FillEllipse($moon,300,24,38,38);"
      "$g.FillEllipse($crater,308,33,8,8);$g.FillEllipse($crater,321,42,10,10);$g.FillEllipse($crater,319,29,5,5);"
      "$rq=rxy $u;$sv=$g.Save();"
      "$g.TranslateTransform([float]$rq[0],[float]$rq[1]);$g.RotateTransform([float]$rq[2]);"
      "if($end -eq 0 -and $pct -lt 100){"
      "$g.FillPolygon($flame,@((pt -13 -3),(pt -23 0),(pt -13 3)));"
      "$g.FillPolygon($fCore,@((pt -13 -1.5),(pt -18 0),(pt -13 1.5)))};"
      "$g.FillPolygon($fin,@((pt -12 -4),(pt -15 -9),(pt -6 -4)));"
      "$g.FillPolygon($fin,@((pt -12 4),(pt -15 9),(pt -6 4)));"
      "$g.FillRectangle($body,-12,-5,18,10);"
      "$g.FillPolygon($nose,@((pt 6 -5),(pt 15 0),(pt 6 5)));"
      "$g.FillEllipse($win,-1,-3,6,6);"
      "$g.Restore($sv);"
      "if($end -gt 0){$a='Mendarat! 100%';$r='Selesai';$b='Proses publish selesai';$bar=$barDone}"
      "elseif($k -gt 0){$sisa=[Math]::Max(0,$tot-$k+1);$a=('{0}%' -f $pct);$r=('Hal {0} / {1}' -f $k,$tot);$b=('Sisa {0} halaman' -f $sisa);$bar=$barRun}"
      "else{$a='Menyiapkan...';$r=('{0} hal' -f $tot);$b='Menunggu info progress AutoCAD...';$bar=$barRun};"
      "$g.DrawString($a,$f1,$wBr,14,79);"
      "$g.DrawString($r,$f2,$sBr,[float]346,[float]83,$rFmt);"
      "$g.FillRectangle($track,16,105,328,10);"
      "$bw=[int][Math]::Round(328*$pct/100.0);if($bw -gt 0){$g.FillRectangle($bar,16,105,$bw,10)};"
      "$g.DrawString($b,$f2,$sBr,14,120);"
      "$g.DrawString('x',$f2,$xBr,343,3);"
      "$g.DrawRectangle($bdr,0,0,$w-1,$h-1);"
      "$p.Invalidate()};"
      "$p.add_MouseClick({param($s,$e);if($e.X -ge 334 -and $e.Y -le 22){$f.Close()}});"
      "$t=New-Object Windows.Forms.Timer;$t.Interval=1000;"
      "$t.add_Tick({$script:n++;"
      "if($script:end -eq 0 -and ($script:n -eq 1 -or $script:n % 4 -eq 0)){prog};"
      "if($script:end -eq 0 -and -not (Test-Path -LiteralPath $flag)){$script:end=1}elseif($script:end -gt 0){$script:end++};"
      "$pct=0;if($script:k -gt 0 -and $script:tot -gt 0){$pct=[int][Math]::Floor(($script:k-1)*100/$script:tot)};"
      "if($script:end -gt 0){$pct=100};$pct=[Math]::Max(0,[Math]::Min(100,$pct));"
      "$st=('{0}|{1}|{2}|{3}' -f $pct,$script:k,$script:tot,([int]($script:end -gt 0)));"
      "if($st -ne $script:last){$script:last=$st;draw $pct $script:k $script:tot $script:end};"
      "if($script:end -gt 2 -or $script:n -gt 1800){$f.Close()}});"
      "$f.add_Shown({$script:last=('0|0|{0}|0' -f $script:tot);draw 0 0 $script:tot 0;$t.Start()});"
      "$f.add_FormClosed({$t.Stop();$t.Dispose();$g.Dispose();$bmp.Dispose()});"
      "$null=$f.ShowDialog()"
      "\"")
          1 :vlax-false))
      (vlax-release-object sh))))

(defun bpg:anim-stop ()
  (if (findfile (bpg:flag)) (vl-file-delete (bpg:flag))))

;;; ---------- DSD + publish --------------------------------------
(defun bpg:writedsd (dsd dwg pdf folder n / fh i nm)
  (setq fh (open dsd "w") i 1)
  (foreach s '("[DWF6Version]" "Ver=1" "[DWF6MinorVersion]" "MinorVer=1")
    (write-line s fh))
  (repeat n
    (setq nm (substr (itoa (+ 1000 i)) 2))
    (foreach s (list (strcat "[DWF6Sheet:Hal-" nm "]")
                     (strcat "DWG=" dwg)
                     "Layout=Model"
                     (strcat "Setup=BPG_" nm)
                     (strcat "OriginalSheetPath=" dwg)
                     "Has Plot Port=0"
                     "Has3DDWF=0")
      (write-line s fh))
    (setq i (1+ i)))
  (foreach s (list "[Target]" "Type=6"
                   (strcat "DWF=" pdf)
                   (strcat "OUT=" folder)
                   "PWD="
                   "[AutoCAD Block Data]" "IncludeBlockInfo=0"
                   "BlockTmplFilePath="
                   "[SheetSet Properties]" "IsSheetSet=FALSE"
                   "IsHomogeneous=FALSE" "SheetSet Name=" "NoOfCopies=1"
                   "PlotStampOn=FALSE" "ViewFile=FALSE" "JobID=0"
                   "SelectionSetName=" "AcadProfile=" "CategoryName="
                   "LogFilePath=" "IncludeLayer=TRUE" "LineMerge=FALSE"
                   "CurrentPrecision=" "PromptForDwfName=FALSE"
                   "PwdProtectPublishedDWF=FALSE" "PromptForPwd=FALSE"
                   "RepublishingMarkups=FALSE"
                   "PublishSheetSetMetadata=FALSE"
                   "PublishMaterials=FALSE")
    (write-line s fh))
  (close fh))

(defun bpg:plot (frames cfg / folder pdf dsd i how wa fast src t0)
  (setq folder (bpg:get "folder" cfg))
  (if (/= (substr folder (strlen folder)) "\\")
    (setq folder (strcat folder "\\")))
  (setq pdf (strcat folder (bpg:get "name" cfg)
                    (if (= (bpg:get "stamp" cfg) "1")
                      (menucmd "M=$(edtime,$(getvar,date),_YYYYMODD_HHMM)")
                      "")
                    ".pdf"))
  (cond
    ((not (vl-file-directory-p (vl-string-right-trim "\\" folder)))
     (alert (strcat "Folder tidak ditemukan:\n" folder)))
    ((and (findfile pdf) (not (vl-file-delete pdf)))
     (alert "PDF lama masih terbuka. Tutup dulu, lalu ulangi."))
    (t
     (bpg:delsetups)
     (setq i 1)
     (foreach f frames
       (bpg:makesetup (strcat "BPG_" (substr (itoa (+ 1000 i)) 2)) f cfg)
       (setq i (1+ i)))
     (setvar "FILEDIA" 0)
     (setq fast (and (= (bpg:get "fast" cfg) "1") (= 1 (getvar "WRITESTAT"))))
     (if fast
       ;; mode cepat: save file asli, publish langsung gambar yang terbuka
       (progn
         (setq *bpg-tmpdwg* nil
               src (strcat (getvar "DWGPREFIX") (getvar "DWGNAME")))
         (command "_.QSAVE"))
       ;; SAVE (bukan QSAVE) membuat salinan; gambar asli tidak disimpan.
       ;; Salinan di folder yang sama supaya xref relatif tetap terbaca.
       (progn
         (setq *bpg-tmpdwg* (strcat (getvar "DWGPREFIX") "_bpg_temp_"
                                    (itoa (getvar "MILLISECS")) ".dwg")
               src *bpg-tmpdwg*)
         (command "_.SAVE" *bpg-tmpdwg*)
         (while (> (getvar "CMDACTIVE") 0) (command ""))
         (bpg:delsetups)))
     (if (not (findfile src))
       (alert "Salinan sementara gagal dibuat. Cek izin tulis folder gambar.")
       (progn
         (setq dsd (vl-filename-mktemp "bpg.dsd"))
         (bpg:writedsd dsd src pdf folder (length frames))
         (setq t0 (getvar "MILLISECS"))
         (setvar "BACKGROUNDPLOT" 0)
         (if (= (bpg:get "anim" cfg) "1")
           (bpg:anim-start (length frames)))
         (command "_.-PUBLISH" dsd)
         (while (> (getvar "CMDACTIVE") 0) (command ""))
         (bpg:anim-stop)
         (vl-file-delete dsd)
         (if fast
           (progn (bpg:delsetups) (command "_.QSAVE"))
           (vl-file-delete *bpg-tmpdwg*))
         (princ (strcat "\nWaktu publish: "
                        (itoa (/ (- (getvar "MILLISECS") t0) 1000)) " detik"))
         (if (findfile pdf)
           (progn
             (princ (strcat "\nSelesai: " (itoa (length frames))
                            " halaman -> " pdf))
             (if (= (bpg:get "rar" cfg) "1") (bpg:makerar pdf))
             (setenv "BPGLastPDF" pdf)
             ;; bila dikirim WA, PDF/folder dibuka setelah proses WA
             ;; supaya fokus WhatsApp tidak direbut
             (setq how (bpg:get "open" cfg)
                   wa (member (bpg:get "share" cfg) '("1" "3")))
             (if (not wa)
               (progn
                 (if (member how '("1" "3"))
                   (startapp "explorer" (strcat "\"" pdf "\"")))
                 (if (member how '("2" "3"))
                   (startapp "explorer" (strcat "/select,\"" pdf "\"")))))
             (bpg:share pdf (bpg:get "share" cfg)
                        (bpg:get "wa" cfg) (bpg:get "gdir" cfg)
                        (bpg:get "auto" cfg)
                        (strcat
                          (if (member how '("1" "3"))
                            (strcat ";Start-Process -FilePath " (bpg:psq pdf))
                            "")
                          (if (member how '("2" "3"))
                            (strcat ";Start-Process -FilePath "
                                    (bpg:psq (vl-filename-directory pdf)))
                            ""))))
           (alert "PDF tidak terbentuk. Tekan F2 dan cek pesan publish.")))))))

;;; ---------- dialog ---------------------------------------------
(defun bpg:dcl ( / file fh)
  (setq file (vl-filename-mktemp "bpg.dcl") fh (open file "w"))
  (foreach s '(
    "bpg : dialog { label = \"[THOMAS-CAD] - Batch Plot Gabung (1 PDF)  |  By Thomas Surya\";"
    " : image { key = \"banner\"; width = 90; height = 1.2; fixed_height = true; color = 250; }"
    " : boxed_radio_row { label = \"Profil\"; key = \"profil\";"
    "  : radio_button { key = \"1\"; label = \"Profil A\"; }"
    "  : radio_button { key = \"2\"; label = \"Profil B\"; }"
    "  : radio_button { key = \"3\"; label = \"Profil C\"; } }"
    " : row {"
    "  : boxed_column { label = \"1. Sumber Frame\"; width = 36;"
    "   : popup_list { key = \"mode\"; label = \"Deteksi\"; }"
    "   : edit_box { key = \"pattern\"; label = \"Nama\"; edit_width = 24; }"
    "   : button { key = \"sample\"; label = \"Ambil dari contoh  <\"; }"
    "   : button { key = \"pick\"; label = \"Pilih frame (window)  <\"; }"
    "   : popup_list { key = \"sort\"; label = \"Urutan\"; }"
    "   : button { key = \"tepi\"; label = \"Atur tepi cetak (2 titik)  <\"; }"
    "   : button { key = \"notepi\"; label = \"Reset tepi cetak\"; } }"
    "  : boxed_column { label = \"2. Kertas dan Gaya Cetak\"; width = 50;"
    "   : popup_list { key = \"device\"; label = \"Printer\"; edit_width = 34; }"
    "   : popup_list { key = \"media\"; label = \"Kertas\"; edit_width = 34; }"
    "   : popup_list { key = \"ctb\"; label = \"CTB\"; edit_width = 34; }"
    "   : popup_list { key = \"orient\"; label = \"Orientasi\"; edit_width = 34; }"
    "   : toggle { key = \"fit\"; label = \"Fit to paper\"; }"
    "   : edit_box { key = \"scale\"; label = \"Skala  1 :\"; edit_width = 8; }"
    "   : toggle { key = \"lw\"; label = \"Cetak lineweight\"; }"
    "   : toggle { key = \"flip\"; label = \"Putar 180 derajat\"; } }"
    "  : boxed_column { label = \"Halaman (klik untuk centang)\"; width = 40;"
    "   : list_box { key = \"pages\"; height = 16; width = 40; }"
    "   : row { : button { key = \"all\"; label = \"Centang semua\"; }"
    "           : button { key = \"none\"; label = \"Kosongkan\"; } }"
    "   : text { key = \"count\"; width = 36; } } }"
    " : boxed_column { label = \"3. Hasil PDF\";"
    "  : row { : edit_box { key = \"folder\"; label = \"Folder\"; edit_width = 62; }"
    "          : button { key = \"browse\"; label = \"Cari...\"; fixed_width = true; } }"
    "  : edit_box { key = \"name\"; label = \"Nama file\"; edit_width = 40; }"
    "  : row { : toggle { key = \"stamp\"; label = \"Tambah tanggal-jam\"; }"
    "          : popup_list { key = \"open\"; label = \"Buka setelah publish\"; edit_width = 18; }"
    "          : toggle { key = \"rar\"; label = \"Buat RAR (PDF + DWG)\"; } }"
    "  : row { : toggle { key = \"fast\"; label = \"Mode cepat (file DWG asli ikut di-SAVE)\"; }"
    "          : toggle { key = \"anim\"; label = \"Tampilkan progress roket\"; } } }"
    " : boxed_column { label = \"4. Bagikan\";"
    "  : row { : popup_list { key = \"share\"; label = \"Setelah jadi\"; edit_width = 18; }"
    "          : edit_box { key = \"wa\"; label = \"Nama kontak WA\"; edit_width = 18; }"
    "          : button { key = \"send\"; label = \"Kirim PDF terakhir\"; } }"
    "  : toggle { key = \"auto\"; label = \"WA: langsung kirim tanpa konfirmasi (pastikan nama kontak benar)\"; }"
    "  : row { : edit_box { key = \"gdir\"; label = \"Folder GDrive\"; edit_width = 55; }"
    "          : button { key = \"gbrowse\"; label = \"Cari...\"; fixed_width = true; } } }"
    " : row {"
    "  : button { key = \"go\"; label = \"BUAT 1 PDF\"; is_default = true; }"
    "  : edit_box { key = \"prevpage\"; label = \"Hal.\"; edit_width = 4; fixed_width = true; }"
    "  : button { key = \"preview\"; label = \"Preview halaman  <\"; }"
    "  : button { key = \"save\"; label = \"Simpan profil\"; }"
    "  : button { key = \"cancel\"; label = \"Tutup\"; is_cancel = true; } } }")
    (write-line s fh))
  (close fh)
  file)

(defun bpg:fill (key lst)
  (start_list key)
  (mapcar 'add_list lst)
  (end_list))

(defun bpg:banner ( / w h)
  (setq w (dimx_tile "banner") h (dimy_tile "banner"))
  (start_image "banner")
  (fill_image 0 0 w h 250)
  (fill_image 0 0 (/ w 3) (/ h 4) 4)
  (fill_image (/ w 3) 0 (/ w 3) (/ h 4) 2)
  (fill_image (* 2 (/ w 3)) 0 (/ w 3) (/ h 4) 6)
  (end_image))

;; isi daftar kertas sesuai printer; kembalikan nama kanonik
(defun bpg:medialist (tmp dev cur / names)
  (bpg:setdevice tmp dev)
  (setq names (bpg:varlist (vla-getcanonicalmedianames tmp)))
  (bpg:fill "media"
    (mapcar '(lambda (m) (vla-getlocalemedianame tmp m)) names))
  (set_tile "media" (itoa (bpg:pos cur names)))
  names)

(defun bpg:read (cfg)
  (foreach k '("mode" "pattern" "sort" "orient" "fit" "scale" "lw"
               "flip" "folder"  "name" "stamp" "open" "share" "wa" "gdir" "auto" "rar" "fast" "anim")
    (setq cfg (bpg:put k (get_tile k) cfg)))
  (setq cfg (bpg:put "device" (nth (atoi (get_tile "device")) *bpg-dev*) cfg))
  (setq cfg (bpg:put "media" (nth (atoi (get_tile "media")) *bpg-med*) cfg))
  (bpg:put "ctb" (nth (atoi (get_tile "ctb")) *bpg-ctb*) cfg))

(defun bpg:browse (key / sh fld path)
  (setq sh (vlax-create-object "Shell.Application")
        fld (vlax-invoke-method sh 'BrowseForFolder 0 "Pilih folder PDF" 0))
  (if fld
    (progn
      (setq path (vlax-get-property (vlax-get-property fld 'Self) 'Path))
      (set_tile key path)
      (vlax-release-object fld)))
  (vlax-release-object sh))

;; otomatis: UCS World, tampak atas, tanpa putaran view
(defun bpg:planview ()
  (if (/= 1 (getvar "WORLDUCS"))
    (command "_.UCS" "_W"))
  (if (not (equal (getvar "VIEWDIR") '(0.0 0.0 1.0) 1e-6))
    (command "_.PLAN" "_W"))
  (if (not (equal (getvar "VIEWTWIST") 0.0 1e-6))
    (command "_.DVIEW" "" "_TW" 0 "")))

;;; ---------- checklist halaman ----------------------------------
;; memakai variabel lokal c:TOM : frames cfg pages off
;; pecah teks (termasuk kode format MTEXT) jadi kata,
;; ambil yang berpola nomor gambar, contoh ABD-WK-RS-EL-201
(defun bpg:findno (str / i c w res)
  (setq i 1 w "")
  (repeat (1+ (strlen str))
    (setq c (substr str i 1) i (1+ i))
    (if (member c '("" " " ";" "{" "}" "\\" "\n" "\t"))
      (progn
        (if (and (not res) (wcmatch w "@*-*-*#"))
          (setq res w))
        (setq w ""))
      (setq w (strcat w c))))
  res)

(defun bpg:str (ed / r)
  (setq r "")
  (foreach x ed
    (if (member (car x) '(1 3)) (setq r (strcat r (cdr x)))))
  r)

;; titik dalam blok -> titik di ruang induk
(defun bpg:xf (p ed base / ins sx sy a x y)
  (setq ins (cdr (assoc 10 ed))
        sx (cdr (assoc 41 ed)) sy (cdr (assoc 42 ed)) a (cdr (assoc 50 ed))
        x (* sx (- (car p) (car base))) y (* sy (- (cadr p) (cadr base))))
  (list (+ (car ins) (- (* x (cos a)) (* y (sin a))))
        (+ (cadr ins) (+ (* x (sin a)) (* y (cos a))))))

;; (titik nomor) dari satu entitas: teks, atau isi blok + atribut
(defun bpg:enttext (e / ed typ no out base name a)
  (setq ed (entget e) typ (cdr (assoc 0 ed)))
  (cond
    ((member typ '("TEXT" "MTEXT" "ATTRIB"))
     (if (setq no (bpg:findno (bpg:str ed)))
       (setq out (list (list (cdr (assoc 10 ed)) no)))))
    ((= typ "INSERT")
     (setq name (cdr (assoc 2 ed))
           base (cdr (assoc 10 (tblsearch "BLOCK" name))))
     (foreach x (bpg:blocktext name)
       (setq out (cons (list (bpg:xf (car x) ed base) (cadr x)) out)))
     (if (= (cdr (assoc 66 ed)) 1)
       (progn
         (setq a (entnext e))
         (while (and a (= (cdr (assoc 0 (entget a))) "ATTRIB"))
           (setq out (append (bpg:enttext a) out)
                 a (entnext a)))))))
  out)

;; isi definisi blok (disimpan supaya tidak dibaca berulang)
(defun bpg:blocktext (name / e out hit)
  (if (setq hit (assoc name *bpg-cache*))
    (cdr hit)
    (progn
      (setq e (cdr (assoc -2 (tblsearch "BLOCK" name))))
      (while e
        (if (/= (cdr (assoc 0 (entget e))) "ATTDEF")
          (setq out (append (bpg:enttext e) out)))
        (setq e (entnext e)))
      (setq *bpg-cache* (cons (cons name out) *bpg-cache*))
      out)))

(defun bpg:texts ( / ss i out)
  (setq *bpg-cache* nil i 0
        ss (ssget "_X" '((0 . "TEXT,MTEXT,INSERT") (410 . "Model"))))
  (if ss
    (repeat (sslength ss)
      (setq out (append (bpg:enttext (ssname ss i)) out)
            i (1+ i))))
  out)

;; nomor gambar di frame: yang paling dekat sudut kanan bawah (etiket)
(defun bpg:number (f / best d res p)
  (foreach x *bpg-txt*
    (setq p (car x))
    (if (and (< (nth 1 f) (car p) (nth 3 f))
             (< (nth 2 f) (cadr p) (nth 4 f)))
      (progn
        (setq d (distance (list (car p) (cadr p))
                          (list (nth 3 f) (nth 2 f))))
        (if (or (not best) (< d best))
          (setq best d res (cadr x))))))
  (cond (res) ("(nomor tidak terbaca)")))

(defun bpg:item (i / f)
  (setq f (nth i pages))
  (strcat (if (member (car f) off) "[   ]  " "[X]  ")
          "Hal " (itoa (1+ i)) "   " (nth i *bpg-lbl*)))

(defun bpg:chosen ()
  (vl-remove-if '(lambda (f) (member (car f) off)) pages))

(defun bpg:count ()
  (set_tile "count"
    (strcat "Dicetak " (itoa (length (bpg:chosen))) " dari "
            (itoa (length pages)) " halaman")))

(defun bpg:drawlist ( / i)
  (setq i -1)
  (bpg:fill "pages"
    (mapcar '(lambda (f) (bpg:item (setq i (1+ i)))) pages))
  (bpg:count))

(defun bpg:refresh ()
  (if (not frames)
    (setq frames (bpg:scan (bpg:get "mode" cfg) (bpg:get "pattern" cfg))))
  (setq pages (if frames (bpg:sort frames (bpg:get "sort" cfg)))
        *bpg-lbl* (mapcar 'bpg:number pages))
  (bpg:drawlist))

(defun bpg:toggle (i / e)
  (if (setq e (car (nth i pages)))
    (progn
      (setq off (if (member e off) (vl-remove e off) (cons e off)))
      (start_list "pages" 1 i)
      (add_list (bpg:item i))
      (end_list)
      (bpg:count))))

;;; ---------- command --------------------------------------------
(defun c:TOM ( / *error* olds dclfile id tmp prof cfg frames act e ss pat pages off pvn)
  (defun *error* (msg)
    (if olds (mapcar 'setvar '("CMDECHO" "FILEDIA" "BACKGROUNDPLOT" "OSMODE") olds))
    (if dclfile (vl-file-delete dclfile))
    (vl-catch-all-apply 'bpg:delsetups)
    (vl-catch-all-apply 'bpg:anim-stop)
    (if (and *bpg-tmpdwg* (findfile *bpg-tmpdwg*))
      (vl-file-delete *bpg-tmpdwg*))
    (if (not (wcmatch (strcase (if msg msg "")) "*CANCEL*,*QUIT*,*EXIT*"))
      (princ (strcat "\nTOM error: " msg)))
    (princ))

  (cond
    ((/= 1 (getvar "TILEMODE")) (alert "Jalankan TOM di tab Model."))
    ((= 0 (getvar "DWGTITLED")) (alert "Simpan gambar (SAVE) dulu."))
    (t
     (setq olds (mapcar 'getvar '("CMDECHO" "FILEDIA" "BACKGROUNDPLOT" "OSMODE")))
     (setvar "CMDECHO" 0)
     (bpg:planview)
     (bpg:delsetups)
     (setq tmp (vla-add (bpg:setups) "BPG_TEMP" :vlax-true))
     (vla-refreshplotdeviceinfo tmp)
     (setq *bpg-dev* (vl-remove-if-not
                       '(lambda (d) (wcmatch (strcase d) "*PDF*.PC3"))
                       (bpg:varlist (vla-getplotdevicenames tmp)))
           *bpg-ctb* (cons "(tanpa)"
                       (bpg:varlist (vla-getplotstyletablenames tmp)))
           prof (cond ((getenv "BPGLast")) ("1"))
           cfg (bpg:load prof)
           dclfile (bpg:dcl)
           id (load_dialog dclfile)
           act 9
           *bpg-txt* (bpg:texts))
     (while (> act 1)
       (if (not (new_dialog "bpg" id)) (exit))
       (bpg:banner)
       (bpg:fill "mode" '("Layer frame" "Nama blok"))
       (bpg:fill "sort" '("Kiri>kanan, baris atas dulu"
                          "Kiri>kanan, baris bawah dulu"
                          "Atas>bawah, kolom kiri dulu"
                          "Atas>bawah, kolom kanan dulu"
                          "Sesuai urutan pilih"))
       (bpg:fill "share" '("Tidak dibagikan" "WhatsApp" "Google Drive" "WA + GDrive"))
       (bpg:fill "open" '("Tidak dibuka" "File PDF" "Folder hasil" "PDF + Folder"))
       (bpg:fill "orient" '("Otomatis" "Landscape" "Portrait"))
       (bpg:fill "device" *bpg-dev*)
       (bpg:fill "ctb" *bpg-ctb*)
       (set_tile "profil" prof)
       (foreach k '("mode" "pattern" "sort" "orient" "fit" "scale" "lw"
                    "flip" "folder"  "name" "stamp" "open" "share" "wa" "gdir" "auto" "rar" "fast" "anim")
         (set_tile k (bpg:get k cfg)))
       (set_tile "device" (itoa (bpg:pos (bpg:get "device" cfg) *bpg-dev*)))
       (set_tile "ctb" (itoa (bpg:pos (bpg:get "ctb" cfg) *bpg-ctb*)))
       (setq *bpg-med* (bpg:medialist tmp
                         (nth (atoi (get_tile "device")) *bpg-dev*)
                         (bpg:get "media" cfg)))
       (mode_tile "scale" (atoi (bpg:get "fit" cfg)))
       (bpg:refresh)
       (set_tile "prevpage" (itoa (cond (pvn) (1))))

       (action_tile "fit" "(mode_tile \"scale\" (atoi $value))")
       (action_tile "device"
         "(setq *bpg-med* (bpg:medialist tmp (nth (atoi $value) *bpg-dev*) (bpg:get \"media\" cfg)))")
       (action_tile "mode" "(setq cfg (bpg:read cfg) frames nil)(bpg:refresh)")
       (action_tile "pattern" "(setq cfg (bpg:read cfg) frames nil)(bpg:refresh)")
       (action_tile "sort" "(setq cfg (bpg:read cfg))(bpg:refresh)")
       (action_tile "pages" "(if (and (= $reason 1) (/= $value \"\")) (progn (bpg:toggle (atoi $value)) (set_tile \"prevpage\" (itoa (1+ (atoi $value))))))")
       (action_tile "all" "(setq off nil)(bpg:drawlist)")
       (action_tile "none" "(setq off (mapcar 'car pages))(bpg:drawlist)")
       (action_tile "browse" "(bpg:browse \"folder\")")
       (action_tile "gbrowse" "(bpg:browse \"gdir\")")
       (action_tile "send"
         "(bpg:share (getenv \"BPGLastPDF\") (if (= (get_tile \"share\") \"0\") \"1\" (get_tile \"share\")) (get_tile \"wa\") (get_tile \"gdir\") (get_tile \"auto\") \"\")")
       (action_tile "1" "(done_dialog 6)")
       (action_tile "2" "(done_dialog 7)")
       (action_tile "3" "(done_dialog 8)")
       (action_tile "sample" "(setq cfg (bpg:read cfg))(done_dialog 2)")
       (action_tile "pick" "(setq cfg (bpg:read cfg))(done_dialog 3)")
       (action_tile "tepi" "(setq cfg (bpg:read cfg))(done_dialog 5)")
       (action_tile "notepi" "(setq cfg (bpg:put \"tepi\" nil cfg))(set_tile \"count\" \"Tepi cetak direset\")")
       (action_tile "preview" "(setq cfg (bpg:read cfg) pvn (atoi (get_tile \"prevpage\")))(done_dialog 9)")
       (action_tile "save"
         "(setq cfg (bpg:read cfg))(bpg:save prof cfg)(set_tile \"count\" \"Profil tersimpan\")")
       (action_tile "go" "(setq cfg (bpg:read cfg))(done_dialog 1)")
       (action_tile "cancel" "(done_dialog 0)")
       (setq act (start_dialog))

       (cond
         ((= act 9)                       ; preview 1 halaman
          (if (and (> pvn 0) (setq e (nth (1- pvn) pages)))
            (progn
              (bpg:preview (car (bpg:expand (list e) (bpg:get "tepi" cfg))) cfg)
              ;; page setup sementara untuk daftar kertas dibuat ulang
              (setq tmp (vla-add (bpg:setups) "BPG_TEMP" :vlax-true))
              (vla-refreshplotdeviceinfo tmp))
            (alert "Nomor halaman tidak ada.")))
         ((>= act 6)                      ; ganti profil
          (setq prof (itoa (- act 5)) cfg (bpg:load prof) frames nil))
         ((= act 2)                       ; ambil contoh
          (if (setq e (car (entsel "\nKlik satu frame contoh: ")))
            (progn
              (if (and (= (bpg:get "mode" cfg) "1")
                       (= (cdr (assoc 0 (entget e))) "INSERT"))
                (setq pat (bpg:effname e))
                (setq pat (cdr (assoc 8 (entget e)))
                      cfg (bpg:put "mode" "0" cfg)))
              (setq cfg (bpg:put "pattern" (bpg:esc pat) cfg)
                    frames nil))))
         ((= act 3)                       ; pilih frame
          (princ "\nPilih frame (boleh window semua gambar): ")
          (setq ss (ssget '((0 . "INSERT,LWPOLYLINE") (410 . "Model")))
                frames (bpg:collect ss (bpg:get "mode" cfg)
                                    (bpg:get "pattern" cfg))))
         ((= act 5)                       ; atur tepi cetak
          (if (not frames)
            (setq frames (bpg:scan (bpg:get "mode" cfg) (bpg:get "pattern" cfg))))
          (cond
            ((not frames) (alert "Frame tidak ditemukan."))
            ((setq e (bpg:picktepi frames))
             (setq cfg (bpg:put "tepi" e cfg)))
            (t (alert "Kotak yang diklik tidak melingkupi frame."))))))

     (unload_dialog id)
     (vl-file-delete dclfile)
     (setq dclfile nil)
     (bpg:delsetups)

     (if (= act 1)
       (progn
         (setenv "BPGLast" prof)
         (bpg:save prof cfg)
         (cond
           ((not (bpg:chosen))
            (alert "Tidak ada halaman. Cek layer / nama blok atau centang halaman."))
           ((> (length (bpg:chosen)) 999) (alert "Maksimal 999 halaman."))
           (t (bpg:plot (bpg:expand (bpg:chosen) (bpg:get "tepi" cfg)) cfg)))))
     (mapcar 'setvar '("CMDECHO" "FILEDIA" "BACKGROUNDPLOT" "OSMODE") olds)))
  (princ))

;;; ---------- info & auto-update (silent background via GitHub) --
(defun bpg:plugindir ( / f)
  (cond
    ((setq f (findfile "updater.ps1")) (vl-filename-directory f))
    ((setq f (findfile (strcat (getenv "APPDATA")
                               "\\Autodesk\\ApplicationPlugins\\THOMAS-CAD.bundle\\Contents\\updater.ps1")))
     (vl-filename-directory f))
    ((setq f (findfile "C:\\ProgramData\\Autodesk\\ApplicationPlugins\\THOMAS-CAD.bundle\\Contents\\updater.ps1"))
     (vl-filename-directory f))))

(defun bpg:version ( / d f fh v)
  (if (and (setq d (bpg:plugindir))
           (setq f (findfile (strcat d "\\version.txt")))
           (setq fh (open f "r")))
    (progn
      (setq v (read-line fh))
      (close fh)
      (if v (vl-string-trim " \t\r\n" v) "1.0.1"))
    "1.0.1"))

(defun bpg:about ()
  (alert
    (strcat "THOMAS-CAD v" (bpg:version)
            "\nBy Thomas Surya"
            "\n\nPerintah: TOM"
            "\nBatch Plot Gabung: semua frame di Model ke 1 PDF."
            "\nAuto-update aktif lewat GitHub (silent)."))
  (princ))

(defun bpg:autoupdate-run (force / d scr sh)
  (if (and (setq d (bpg:plugindir))
           (setq scr (findfile (strcat d "\\updater.ps1")))
           (vl-file-size scr))
    (progn
      (setq sh (vl-catch-all-apply 'vlax-create-object (list "WScript.Shell")))
      (if (and sh (not (vl-catch-all-error-p sh)))
        (progn
          (vl-catch-all-apply 'vlax-invoke-method
            (list sh 'Run
              (strcat "powershell -NoProfile -ExecutionPolicy Bypass -WindowStyle Hidden -File \"" scr "\""
                      (if force " -Force" ""))
              0 :vlax-false))
          (vl-catch-all-apply 'vlax-release-object (list sh)))))))

(defun bpg:autoupdate () (bpg:autoupdate-run nil))

(defun bpg:update-now ()
  (bpg:autoupdate-run t)
  (princ "\n[THOMAS-CAD] Mengecek update di background...")
  (princ))

;;; ---------- module loader (v5.0: UI, BBS, QS+RAB, STR, ARC, MEP, TOOLS)
(defun bpg:loadmodules ( / d mod)
  (if (setq d (bpg:plugindir))
    (foreach fn '("TCAD_Util.lsp" "TCAD_UI.lsp" "TCAD_BBS.lsp" "TCAD_QS.lsp" "TCAD_QSRAB.lsp" "TCAD_STR.lsp" "TCAD_ARC.lsp" "TCAD_MEP.lsp" "TCAD_MEP2.lsp" "TCAD_TOOLS.lsp")
      (if (setq mod (findfile (strcat d "\\" fn)))
        (vl-catch-all-apply 'load (list mod))))))

;;; ---------- native .NET Ribbon Tab (THOMAS-CAD) ----------------
;; Ribbon Tab THOMAS-CAD dimuat otomatis oleh THOMAS-CAD.Ribbon.Net48.dll
;; (AutoCAD 2018-2024) atau THOMAS-CAD.Ribbon.Net8.dll (AutoCAD 2025-2026).
;; Jika CUIX lama masih terpasang di profil AutoCAD, bersihkan agar tidak bentrok.
(defun bpg:cuix-init ( / acad mgs mg)
  (vl-catch-all-apply
    '(lambda ()
       (setq acad (vlax-get-acad-object)
             mgs  (vla-get-menugroups acad)
             mg   (vl-catch-all-apply 'vla-item (list mgs "THOMAS_CAD")))
       (if (and mg (not (vl-catch-all-error-p mg)))
         (vl-catch-all-apply 'vla-unload (list mg))))))

(defun bpg:add-cmd (pop label cmd help / it)
  (setq it (vla-addmenuitem pop (vla-get-count pop)
             label (strcat (chr 3) (chr 3) cmd " ")))
  (if help (vla-put-helpstring it help))
  it)

(defun bpg:add-sub (parent label items / sub)
  (setq sub (vla-addsubmenu parent (vla-get-count parent) label))
  (foreach x items
    (if (not x)
      (vla-addseparator sub (vla-get-count sub))
      (bpg:add-cmd sub (nth 0 x) (nth 1 x) (nth 2 x))))
  sub)

;;; ---------- menu bar THOMAS-CAD (seperti YQARCH) ---------------
(defun bpg:menu-init ( / acad mgs mg menus pop onbar)
  (vl-catch-all-apply
    '(lambda ()
       (if (= 0 (getvar "MENUBAR")) (setvar "MENUBAR" 1))
       (setq acad (vlax-get-acad-object)
             mgs  (vla-get-menugroups acad)
             mg   (if (vl-catch-all-error-p
                        (setq mg (vl-catch-all-apply 'vla-item (list mgs "ACAD"))))
                    (vla-item mgs 0)
                    mg)
             menus (vla-get-menus mg)
             pop nil
             onbar nil)
       (vlax-for m menus
         (if (= (strcase (vla-get-name m)) "THOMAS-CAD")
           (setq pop m)))
       ;; rebuild bila menu lama (< v5.0)
       (if (and pop (< (vla-get-count pop) 14))
         (progn
           (vl-catch-all-apply 'vla-removefrommenubar (list pop))
           (vl-catch-all-apply 'vla-delete (list pop))
           (setq pop nil)))
       (if (not pop)
         (progn
           (setq pop (vla-add menus "THOMAS-CAD"))
           (bpg:add-cmd pop "Tampilkan Toolbar & Ribbon (TC_BAR)" "TC_BAR"
             "Aktifkan Toolbar docked & Ribbon Tab THOMAS-CAD di layar")
           (bpg:add-cmd pop "Visual Control Hub (TC_HUB)" "TC_HUB"
             "Buka dashboard tombol bergambar THOMAS-CAD")
           (bpg:add-cmd pop "Pipe & Fittings Utility (TC_PIPEFIT)" "TC_PIPEFIT"
             "Library 10 gambar fitting pipa OD/ID + auto-draw")
           (bpg:add-cmd pop "Insert Block & Symbols (TC_SYMBOLS)" "TC_SYMBOLS"
             "Library 10 block simbol teknik: Utara, Potongan, Diffuser, Sprinkler, FD, Valve, Balloon")
           (bpg:add-cmd pop "Batch Plot Gabung (TOM)" "TOM"
             "Gabung semua frame di Model jadi 1 PDF (perintah: TOM)")
           (bpg:add-sub pop "Drawing & CAD Tools"
             '(("Daftar Gambar Otomatis (TC_DWGINDEX)" "TC_DWGINDEX" "Buat tabel Daftar Gambar otomatis dari KOP Model atau Layout")
               ("Auto-Dimensi Cepat (TC_AUTODIM)" "TC_AUTODIM" "Buat dimensi otomatis di semua segmen garis/polyline")
               ("Kalkulator & Tag Kemiringan (TC_SLOPE)" "TC_SLOPE" "Hitung & pasang notasi slope %, 1:N, derajat")
               ("Bersihkan & Audit DWG (TC_PURGEALL)" "TC_PURGEALL" "PURGE All + Regapps + AUDIT dalam 1 klik")))
           (vla-addseparator pop (vla-get-count pop))
           (bpg:add-sub pop "Quantity Surveyor"
             '(("Analisa Harga Satuan AHS SNI (TC_QSAHS)" "TC_QSAHS" "AHSP SNI/PUPR: Upah, Bahan, Koefisien & Profit")
               ("Generator BOQ, BOM & RAB (TC_QSRAB)" "TC_QSRAB" "Buat tabel BOQ/RAB multi-divisi + PPN 11% + ambil volume CAD")
               ("Master Auto-BOM Seluruh Gambar (TC_AUTOBOM)" "TC_AUTOBOM" "Scan otomatis seluruh objek Duct, Pipa, Support, Lampu, Sprinkler, Dinding & Area")
               ("Komposisi Beton SNI 7394 + Ritase (TC_MIXDESIGN)" "TC_MIXDESIGN" "K-100 s.d. K-500: semen, pasir, split, air, admixture, truk & kawat bendrat")
               ("Bar Bending Schedule / BBS (TC_BBS)" "TC_BBS" "Rekap tekukan besi BS 8666/SNI + preview bentuk & tabel CAD/CSV")
               nil
               ("Take-Off Panjang & Pipa (TC_QSLEN)" "TC_QSLEN" "Rekap panjang per layer + waste + luas dinding")
               ("Take-Off Luas & Keliling (TC_QSAREA)" "TC_QSAREA" "Rekap luas polyline tertutup per layer + label")
               ("Hitung Blok & Komponen (TC_QSBLK)" "TC_QSBLK" "Hitung dynamic block & blok reguler ke BOQ")
               ("Rekap Layer Lengkap BOQ (TC_QSLAY)" "TC_QSLAY" "Rekap objek, blok, panjang, dan luas tiap layer")
               nil
               ("Beton, Besi & Bekisting Dimensi (TC_QSCONC)" "TC_QSCONC" "Hitung m3 beton, semen, pasir, split, besi, plywood dari PxLxT")
               ("Galian & Timbunan Cut/Fill (TC_QSEARTH)" "TC_QSEARTH" "Average end area + swell factor + ritase truck")
               ("Nomor Urut & Bubble Tag (TC_QSNUM)" "TC_QSNUM" "Buat nomor urut otomatis dengan lingkaran tag")))
           (bpg:add-sub pop "Engineer - Struktur"
             '(("Balok Beton SNI 2847 (TC_STBEAM)" "TC_STBEAM" "Desain lentur, geser, tulangan & gambar penampang balok")
               ("Kolom Beton SNI 2847 (TC_STCOL)" "TC_STCOL" "Cek aksial phiPn, rasio baja 1-8% & gambar kolom")
               ("Pelat Lantai SNI (TC_STSLAB)" "TC_STSLAB" "Cek 1/2 arah, tebal min, Mu & jarak tulangan")
               ("Pondasi Telapak / Footing (TC_STFOOT)" "TC_STFOOT" "Ukuran footing, tegangan tanah, pons & tulangan")
               ("Bore Pile / Tiang Pancang & Cap (TC_STPILE)" "TC_STPILE" "Jumlah tiang, efisiensi kelompok, pile cap & gambar denah")
               ("Dinding Penahan Tanah (TC_STRET)" "TC_STRET" "Retaining wall Rankine: cek guling, geser & tegangan tanah")
               ("Gaya Geser Gempa SNI 1726 (TC_STSEIS)" "TC_STSEIS" "Hitung SDS, SD1, KDS, Periode Ta, Cs & Base Shear V")
               nil
               ("Berat Baja Profil & Rebar (TC_STSTEEL)" "TC_STSTEEL" "WF, H-Beam, UNP, Siku, Hollow & Rebar D8-D32")
               ("Bar Bending Schedule / BBS (TC_BBS)" "TC_BBS" "Rekap tekukan besi BS 8666/SNI + preview bentuk & tabel CAD/CSV")
               ("Komposisi Beton SNI 7394 (TC_MIXDESIGN)" "TC_MIXDESIGN" "K-100 s.d. K-500: semen, pasir, split, air, ritase & besi")
               ("Generator Grid As + Bubble (TC_STGRID)" "TC_STGRID" "Gambar grid as X-Y otomatis lengkap bubble 1,2,3 / A,B,C")))
           (bpg:add-sub pop "Engineer - Arsitek"
             '(("Kalkulator & Gambar Tangga (TC_ARSTAIR)" "TC_ARSTAIR" "Hitung optrede/antrede, cek Blondel & gambar potongan")
               ("Room Schedule & Luas (TC_ARROOM)" "TC_ARROOM" "Label nama & luas ruang otomatis + tabel schedule")
               ("Generator Dinding Double-Line (TC_ARWALL)" "TC_ARWALL" "Offset centerline jadi dinding double-line + tutup ujung")
               nil
               ("Cat, Keramik, Bata & Plafon (TC_ARMAT)" "TC_ARMAT" "Estimasi liter cat, dus keramik, bata, semen, gypsum")
               ("Kalkulator KDB, KLB & KDH (TC_ARKDB)" "TC_ARKDB" "Cek kepatuhan koefisien tata ruang")
               ("Ramp Disabilitas, Parkir & Saniter (TC_AROPEN)" "TC_AROPEN" "Panjang ramp 1:12 + bordes, SRP parkir, kloset/urinal SNI")
               ("Notasi Level / Elevasi (TC_ARELEV)" "TC_ARELEV" "Klik titik untuk simbol & angka elevasi otomatis")))
           (bpg:add-sub pop "Engineer - MEP"
             '(("Auto-Route Ducting + Support (TC_MEPDROUTE)" "TC_MEPDROUTE" "Gambar route duct + hanger/support otomatis jarak SMACNA + BOM")
               ("HVAC Duct Calculator ASHRAE (TC_MEPDUCT)" "TC_MEPDUCT" "Equal Friction, Huebscher, BJLS SMACNA & auto-draw duct")
               ("Cooling Load Calculator (TC_MEPCOOL)" "TC_MEPCOOL" "Hitung BTU/h, kW, TR, PK & estimasi CFM/L-s")
               nil
               ("Pipe & Fittings Library (TC_PIPEFIT)" "TC_PIPEFIT" "10 gambar fitting pipa OD/ID + auto-draw Single/Double line")
               ("Continuous Pipe Auto-Router (TC_MEPROUTE)" "TC_MEPROUTE" "Routing pipa kontinu + Elbow otomatis, Tee/Wye cabang & Support")
               ("Pipe Sizing Hazen-Williams (TC_MEPPIPE)" "TC_MEPPIPE" "Ukuran DN pipa, kecepatan & headloss air bersih/chiller")
               ("Pump TDH, Daya & NPSHa (TC_MEPPUMP)" "TC_MEPPUMP" "Hitung TDH, kW/HP motor pompa & cek kavitasi NPSHa")
               ("Plumbing, Tangki, Pompa & STP (TC_MEPPLUMB)" "TC_MEPPLUMB" "WSFU/DFU, Hunter, GWT, Roof Tank, Pompa, STP & Air Hujan")
               ("Proteksi Kebakaran NFPA/SNI (TC_MEPFIRE)" "TC_MEPFIRE" "Sprinkler grid, Fire Pump, Reservoir, Hydrant & APAR")
               nil
               ("Kabel, MCB & Voltage Drop PUIL (TC_MEPELEC)" "TC_MEPELEC" "Ukuran kabel Cu/Al, MCB/MCCB & rugi tegangan")
               ("Trafo, Genset, CapBank & Petir (TC_MEPPWR)" "TC_MEPPWR" "Sizing Trafo, Genset+Solar, kVAR, Short-Circuit Isc & Petir")
               ("Panel Schedule & Balancing R-S-T (TC_MEPPANEL)" "TC_MEPPANEL" "Hitung arus fasa R-S-T, unbalance % & MCCB utama")
               ("Lighting Lumen + Auto-Array (TC_MEPLUX)" "TC_MEPLUX" "Hitung jumlah lampu SNI 6197 & gambar grid otomatis")
               ("Auto-Label Pipa & Duct (TC_MEPTAG)" "TC_MEPTAG" "Tempel label ukuran & panjang segmen otomatis")))
           (vla-addseparator pop (vla-get-count pop))
           (bpg:add-cmd pop "Cek Update Sekarang" "(bpg:update-now)"
             "Cek dan terapkan update terbaru THOMAS-CAD dari GitHub")
           (bpg:add-cmd pop "Tentang THOMAS-CAD" "(bpg:about)"
             "Info versi THOMAS-CAD")))
       (vlax-for bm (vla-get-menubar acad)
         (if (= (strcase (vla-get-name bm)) "THOMAS-CAD")
           (setq onbar t)))
       (if (not onbar)
         (vla-insertinmenubar pop (vla-get-count (vla-get-menubar acad)))))))

(vl-catch-all-apply 'bpg:loadmodules)
(vl-catch-all-apply 'bpg:cuix-init)
(vl-catch-all-apply 'bpg:menu-init)
(vl-catch-all-apply 'bpg:autoupdate)

(princ "\n[THOMAS-CAD v5.1] Ribbon + Curved Elbow Router + Gempa SNI 1726 + Auto-BOM + AHS/RAB + TOM dimuat.")
(princ)
