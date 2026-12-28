# THOMAS-CAD v2.1 - Dark Icon Ribbon Toolbar (Mech-Q Style)
# Single-instance floating icon bar with crisp vector GDI+ icons.
# Sends commands directly to active AutoCAD 2018-2026 via COM.

Add-Type -AssemblyName System.Windows.Forms, System.Drawing

$createdNew = $false
$mutex = New-Object Threading.Mutex($true, 'THOMAS_CAD_TOOLBAR_SINGLETON', [ref]$createdNew)
if (-not $createdNew) { exit 0 }

$posFile = Join-Path $env:TEMP 'tcad_bar_pos.txt'

function Send-AcadCmd([string]$cmd) {
    try {
        $acad = [Runtime.InteropServices.Marshal]::GetActiveObject('AutoCAD.Application')
        $doc = $acad.ActiveDocument
        $doc.SendCommand([char]3 + [char]3 + $cmd + ' ')
    } catch {
        [Windows.Forms.MessageBox]::Show(
            "Tidak dapat terhubung ke AutoCAD aktif.`nPastikan gambar sudah terbuka.",
            'THOMAS-CAD', 'OK', 'Information'
        ) | Out-Null
    }
}

# Colors matching AutoCAD / Mech-Q Dark Theme
$cBg      = [Drawing.Color]::FromArgb(43, 52, 64)
$cBar     = [Drawing.Color]::FromArgb(30, 37, 46)
$cHover   = [Drawing.Color]::FromArgb(62, 76, 94)
$cBorder  = [Drawing.Color]::FromArgb(72, 86, 105)
$cCyan    = [Drawing.Color]::FromArgb(105, 195, 245)
$cOrange  = [Drawing.Color]::FromArgb(245, 158, 11)
$cRed     = [Drawing.Color]::FromArgb(248, 113, 113)
$cGreen   = [Drawing.Color]::FromArgb(74, 222, 128)
$cWhite   = [Drawing.Color]::FromArgb(235, 240, 245)
$cMuted   = [Drawing.Color]::FromArgb(160, 174, 192)

function New-Icon([string]$kind, [int]$sz = 34) {
    $bmp = New-Object Drawing.Bitmap($sz, $sz)
    $g = [Drawing.Graphics]::FromImage($bmp)
    $g.SmoothingMode = 'AntiAlias'
    $g.Clear([Drawing.Color]::Transparent)
    $pW = New-Object Drawing.Pen($cWhite, 1.8)
    $pC = New-Object Drawing.Pen($cCyan, 2.0)
    $pO = New-Object Drawing.Pen($cOrange, 1.8)
    $pG = New-Object Drawing.Pen($cGreen, 2.2)
    $bC = New-Object Drawing.SolidBrush($cCyan)
    $bW = New-Object Drawing.SolidBrush($cWhite)
    $bO = New-Object Drawing.SolidBrush($cOrange)
    $bR = New-Object Drawing.SolidBrush($cRed)
    $bG = New-Object Drawing.SolidBrush($cGreen)

    switch ($kind) {
        'tom' {
            $g.FillRectangle($bW, 7, 4, 20, 26)
            $g.FillRectangle($bR, 7, 4, 20, 9)
            $g.DrawLine((New-Object Drawing.Pen($cBg, 1.5)), 11, 18, 23, 18)
            $g.DrawLine((New-Object Drawing.Pen($cBg, 1.5)), 11, 22, 23, 22)
            $g.DrawLine((New-Object Drawing.Pen($cBg, 1.5)), 11, 26, 19, 26)
        }
        'hub' {
            $g.FillRectangle($bC, 5, 5, 10, 10)
            $g.FillRectangle($bW, 19, 5, 10, 10)
            $g.FillRectangle($bO, 5, 19, 10, 10)
            $g.FillRectangle($bC, 19, 19, 10, 10)
        }
        'pipe' {
            $g.FillRectangle($bC, 4, 15, 26, 9)
            $g.FillRectangle($bC, 13, 6, 8, 9)
            $g.DrawRectangle($pW, 4, 15, 26, 9)
            $g.DrawRectangle($pW, 13, 6, 8, 9)
            $g.DrawLine($pO, 4, 19, 30, 19)
        }
        'psize' {
            $g.DrawEllipse($pC, 6, 7, 20, 20)
            $g.DrawEllipse($pW, 10, 11, 12, 12)
            $g.DrawLine($pO, 4, 17, 30, 17)
        }
        'duct' {
            $g.FillRectangle($bC, 4, 11, 20, 16)
            $g.DrawRectangle($pW, 4, 11, 20, 16)
            $g.DrawLine($pW, 4, 11, 11, 6)
            $g.DrawLine($pW, 24, 11, 31, 6)
            $g.DrawLine($pW, 11, 6, 31, 6)
            $g.DrawLine($pW, 31, 6, 31, 22)
            $g.DrawLine($pW, 24, 27, 31, 22)
            $g.DrawLine($pO, 4, 19, 24, 19)
        }
        'cool' {
            $g.DrawLine($pC, 17, 4, 17, 30)
            $g.DrawLine($pC, 4, 17, 30, 17)
            $g.DrawLine($pC, 8, 8, 26, 26)
            $g.DrawLine($pC, 26, 8, 8, 26)
            $g.FillEllipse($bW, 13, 13, 8, 8)
        }
        'qslen' {
            $g.DrawLine($pC, 5, 25, 29, 9)
            $g.DrawLine($pO, 5, 21, 5, 29)
            $g.DrawLine($pO, 29, 5, 29, 13)
            $g.FillEllipse($bW, 3, 23, 4, 4)
            $g.FillEllipse($bW, 27, 7, 4, 4)
        }
        'qsarea' {
            $g.FillRectangle((New-Object Drawing.SolidBrush([Drawing.Color]::FromArgb(120, 105, 195, 245))), 6, 7, 22, 20)
            $g.DrawRectangle($pW, 6, 7, 22, 20)
            $g.DrawLine($pO, 6, 7, 28, 27)
            $g.DrawLine($pO, 28, 7, 6, 27)
        }
        'qsconc' {
            $g.FillRectangle($bW, 6, 6, 22, 22)
            $g.FillRectangle($bC, 6, 6, 22, 7)
            $g.DrawLine((New-Object Drawing.Pen($cBg, 1.4)), 6, 18, 28, 18)
            $g.DrawLine((New-Object Drawing.Pen($cBg, 1.4)), 17, 13, 17, 28)
        }
        'beam' {
            $g.FillRectangle($bC, 5, 5, 24, 5)
            $g.FillRectangle($bC, 14, 10, 6, 14)
            $g.FillRectangle($bC, 5, 24, 24, 5)
            $g.DrawRectangle($pW, 5, 5, 24, 5)
            $g.DrawRectangle($pW, 5, 24, 24, 5)
            $g.DrawLine($pO, 4, 17, 30, 17)
        }
        'col' {
            $g.DrawRectangle($pW, 7, 6, 20, 22)
            $g.DrawRectangle($pC, 10, 9, 14, 16)
            $g.FillEllipse($bO, 10, 9, 4, 4)
            $g.FillEllipse($bO, 20, 9, 4, 4)
            $g.FillEllipse($bO, 10, 21, 4, 4)
            $g.FillEllipse($bO, 20, 21, 4, 4)
        }
        'grid' {
            $g.DrawLine($pC, 9, 10, 9, 29)
            $g.DrawLine($pC, 23, 10, 23, 29)
            $g.DrawLine($pC, 5, 16, 29, 16)
            $g.DrawLine($pC, 5, 25, 29, 25)
            $g.DrawEllipse($pO, 5, 3, 8, 8)
            $g.DrawEllipse($pO, 19, 3, 8, 8)
        }
        'stair' {
            $pts = @(
                (New-Object Drawing.Point(5,28)), (New-Object Drawing.Point(5,22)),
                (New-Object Drawing.Point(11,22)), (New-Object Drawing.Point(11,16)),
                (New-Object Drawing.Point(17,16)), (New-Object Drawing.Point(17,10)),
                (New-Object Drawing.Point(23,10)), (New-Object Drawing.Point(23,5)),
                (New-Object Drawing.Point(29,5)), (New-Object Drawing.Point(29,12)),
                (New-Object Drawing.Point(12,28))
            )
            $g.FillPolygon($bC, $pts)
            $g.DrawPolygon($pW, $pts)
        }
        'room' {
            $g.DrawRectangle($pW, 5, 6, 24, 22)
            $g.DrawLine($pC, 17, 6, 17, 28)
            $g.DrawLine($pC, 5, 17, 29, 17)
            $g.FillRectangle($bO, 15, 26, 6, 3)
        }
        'wall' {
            $g.FillRectangle($bW, 4, 12, 26, 3)
            $g.FillRectangle($bW, 4, 21, 26, 3)
            $g.DrawLine($pO, 4, 18, 30, 18)
        }
        'elec' {
            $pts = @(
                (New-Object Drawing.Point(19,3)), (New-Object Drawing.Point(8,19)),
                (New-Object Drawing.Point(16,19)), (New-Object Drawing.Point(13,31)),
                (New-Object Drawing.Point(26,14)), (New-Object Drawing.Point(18,14))
            )
            $g.FillPolygon($bO, $pts)
            $g.DrawPolygon($pW, $pts)
        }
        'lux' {
            $g.FillEllipse($bO, 10, 5, 14, 14)
            $g.DrawLine($pW, 13, 22, 21, 22)
            $g.DrawLine($pW, 14, 26, 20, 26)
            $g.DrawLine($pC, 17, 1, 17, 4)
            $g.DrawLine($pC, 4, 12, 8, 12)
            $g.DrawLine($pC, 26, 12, 30, 12)
        }
        'bbs' {
            $g.DrawRectangle($pC, 6, 7, 22, 20)
            $g.DrawLine($pO, 6, 7, 13, 14)
            $g.DrawLine($pO, 10, 7, 16, 13)
            $g.FillEllipse($bW, 12, 17, 5, 5)
            $g.FillEllipse($bW, 20, 17, 5, 5)
        }
        'sym' {
            $g.FillEllipse($bC, 9, 5, 16, 16)
            $g.DrawEllipse($pW, 9, 5, 16, 16)
            $g.DrawLine($pO, 17, 21, 9, 30)
            $g.DrawLine($pW, 13, 13, 21, 13)
            $g.DrawLine($pW, 17, 9, 17, 17)
        }
        'upd' {
            $g.DrawArc($pG, 6, 6, 22, 22, -40, 290)
            $pts = @((New-Object Drawing.Point(25,7)), (New-Object Drawing.Point(30,13)), (New-Object Drawing.Point(22,13)))
            $g.FillPolygon($bG, $pts)
        }
    }
    $g.Dispose()
    return $bmp
}

$groups = @(
    @{ Title = 'Plot'; Items = @(
        @{ Icon='tom';    Label='TOM PDF';   Cmd='TOM';        Tip='Batch Plot Gabung ke 1 PDF (TOM)' },
        @{ Icon='hub';    Label='Hub UI';    Cmd='TC_HUB';     Tip='Buka Visual Control Hub (TC_HUB)' }
    )},
    @{ Title = 'Piping'; Items = @(
        @{ Icon='pipe';   Label='Pipe/Fit';  Cmd='TC_PIPEFIT'; Tip='Pipe & Fittings Utility ala Mech-Q (TC_PIPEFIT)' },
        @{ Icon='psize';  Label='Sizing';    Cmd='TC_MEPPIPE'; Tip='Pipe Sizing Hazen-Williams (TC_MEPPIPE)' }
    )},
    @{ Title = 'HVAC'; Items = @(
        @{ Icon='duct';   Label='Duct Calc'; Cmd='TC_MEPDUCT'; Tip='HVAC Duct Calculator ASHRAE (TC_MEPDUCT)' },
        @{ Icon='cool';   Label='Cooling';   Cmd='TC_MEPCOOL'; Tip='Cooling Load BTU/TR/PK (TC_MEPCOOL)' }
    )},
    @{ Title = 'QS / BOQ'; Items = @(
        @{ Icon='qslen';  Label='Panjang';   Cmd='TC_QSLEN';   Tip='Take-Off Panjang per Layer (TC_QSLEN)' },
        @{ Icon='qsarea'; Label='Luas';      Cmd='TC_QSAREA';  Tip='Take-Off Luas & Keliling (TC_QSAREA)' },
        @{ Icon='qsconc'; Label='Beton SNI'; Cmd='TC_MIXDESIGN'; Tip='Komposisi Beton SNI 7394 + Ritase (TC_MIXDESIGN)' },
        @{ Icon='bbs';    Label='BBS Besi';  Cmd='TC_BBS';       Tip='Bar Bending Schedule BS 8666/SNI (TC_BBS)' }
    )},
    @{ Title = 'Structural'; Items = @(
        @{ Icon='beam';   Label='Balok';     Cmd='TC_STBEAM';  Tip='Desain Balok SNI 2847 (TC_STBEAM)' },
        @{ Icon='col';    Label='Kolom';     Cmd='TC_STCOL';   Tip='Desain Kolom SNI 2847 (TC_STCOL)' },
        @{ Icon='grid';   Label='Grid As';   Cmd='TC_STGRID';  Tip='Generator Grid As + Bubble (TC_STGRID)' }
    )},
    @{ Title = 'Architect'; Items = @(
        @{ Icon='stair';  Label='Tangga';    Cmd='TC_ARSTAIR'; Tip='Kalkulator & Gambar Tangga (TC_ARSTAIR)' },
        @{ Icon='room';   Label='Ruang';     Cmd='TC_ARROOM';  Tip='Room Schedule & Luas (TC_ARROOM)' },
        @{ Icon='wall';   Label='Dinding';   Cmd='TC_ARWALL';  Tip='Dinding Double-Line (TC_ARWALL)' }
    )},
    @{ Title = 'Electrical'; Items = @(
        @{ Icon='elec';   Label='PUIL';      Cmd='TC_MEPELEC'; Tip='Kabel, MCB & Voltage Drop (TC_MEPELEC)' },
        @{ Icon='lux';    Label='Lighting';  Cmd='TC_MEPLUX';  Tip='Lumen Method & Array Lampu (TC_MEPLUX)' }
    )},
    @{ Title = 'System'; Items = @(
        @{ Icon='sym';    Label='Symbols';   Cmd='TC_SYMBOLS';       Tip='Insert Block & Simbol Teknik (TC_SYMBOLS)' },
        @{ Icon='upd';    Label='Update';    Cmd='(bpg:update-now)'; Tip='Cek Update GitHub Sekarang' }
    )}
)

$tip = New-Object Windows.Forms.ToolTip
$fTitle = New-Object Drawing.Font('Segoe UI', 7.5, [Drawing.FontStyle]::Bold)
$fBtn   = New-Object Drawing.Font('Segoe UI', 7.5)
$fGrp   = New-Object Drawing.Font('Segoe UI', 7.0)

$form = New-Object Windows.Forms.Form
$form.FormBorderStyle = 'None'
$form.BackColor = $cBg
$form.TopMost = $true
$form.ShowInTaskbar = $false
$form.StartPosition = 'Manual'

# Slim drag header bar
$hdr = New-Object Windows.Forms.Panel
$hdr.BackColor = $cBar
$hdr.Height = 20
$hdr.Dock = 'Top'
$form.Controls.Add($hdr)

$lblTitle = New-Object Windows.Forms.Label
$lblTitle.Text = '  THOMAS-CAD v3.0   |   Drag di sini untuk memindahkan toolbar'
$lblTitle.ForeColor = $cMuted
$lblTitle.Font = $fTitle
$lblTitle.AutoSize = $true
$lblTitle.Location = New-Object Drawing.Point(4, 3)
$hdr.Controls.Add($lblTitle)

$btnClose = New-Object Windows.Forms.Label
$btnClose.Text = 'X'
$btnClose.ForeColor = $cMuted
$btnClose.Font = $fTitle
$btnClose.Size = New-Object Drawing.Size(22, 20)
$btnClose.TextAlign = 'MiddleCenter'
$btnClose.Cursor = 'Hand'
$btnClose.Dock = 'Right'
$btnClose.add_Click({ $form.Close() })
$btnClose.add_MouseEnter({ $btnClose.BackColor = $cRed; $btnClose.ForeColor = $cWhite })
$btnClose.add_MouseLeave({ $btnClose.BackColor = $cBar; $btnClose.ForeColor = $cMuted })
$hdr.Controls.Add($btnClose)

# Drag support
$script:dragging = $false
$script:dragStart = New-Object Drawing.Point(0, 0)
$dragDown = { param($s,$e); if ($e.Button -eq 'Left') { $script:dragging = $true; $script:dragStart = $e.Location } }
$dragMove = { param($s,$e); if ($script:dragging) { $form.Left += ($e.X - $script:dragStart.X); $form.Top += ($e.Y - $script:dragStart.Y) } }
$dragUp   = { param($s,$e); $script:dragging = $false }
foreach ($ctl in @($hdr, $lblTitle)) {
    $ctl.add_MouseDown($dragDown)
    $ctl.add_MouseMove($dragMove)
    $ctl.add_MouseUp($dragUp)
}

# Build Ribbon panels horizontally
$x = 6
$btnW = 54
$btnH = 56
$panelTop = 24
$panelH = 74

foreach ($grp in $groups) {
    $gw = [Math]::Max(58, $grp.Items.Count * ($btnW + 2) + 6)
    $bx = 3
    foreach ($it in $grp.Items) {
        $p = New-Object Windows.Forms.Panel
        $p.Size = New-Object Drawing.Size($btnW, $btnH)
        $p.Location = New-Object Drawing.Point(($x + $bx), $panelTop)
        $p.BackColor = $cBg
        $p.Cursor = 'Hand'

        $pb = New-Object Windows.Forms.PictureBox
        $pb.Image = New-Icon $it.Icon 34
        $pb.Size = New-Object Drawing.Size(34, 34)
        $pb.Location = New-Object Drawing.Point(10, 4)
        $pb.BackColor = [Drawing.Color]::Transparent
        $p.Controls.Add($pb)

        $lb = New-Object Windows.Forms.Label
        $lb.Text = $it.Label
        $lb.ForeColor = $cWhite
        $lb.Font = $fBtn
        $lb.Size = New-Object Drawing.Size($btnW, 16)
        $lb.Location = New-Object Drawing.Point(0, 38)
        $lb.TextAlign = 'MiddleCenter'
        $p.Controls.Add($lb)

        $cmdStr = $it.Cmd
        $enterAct = { $p.BackColor = $cHover }.GetNewClosure()
        $leaveAct = { $p.BackColor = $cBg }.GetNewClosure()
        $clickAct = { Send-AcadCmd $cmdStr }.GetNewClosure()

        foreach ($c in @($p, $pb, $lb)) {
            $c.add_MouseEnter($enterAct)
            $c.add_MouseLeave($leaveAct)
            $c.add_Click($clickAct)
            $tip.SetToolTip($c, $it.Tip)
        }
        $form.Controls.Add($p)
        $bx += ($btnW + 2)
    }

    # Group caption label along bottom
    $gl = New-Object Windows.Forms.Label
    $gl.Text = $grp.Title
    $gl.ForeColor = $cMuted
    $gl.Font = $fGrp
    $gl.Size = New-Object Drawing.Size($gw, 14)
    $gl.Location = New-Object Drawing.Point($x, ($panelTop + $btnH + 2))
    $gl.TextAlign = 'MiddleCenter'
    $form.Controls.Add($gl)

    $x += $gw
    # Subtle vertical divider
    $div = New-Object Windows.Forms.Panel
    $div.BackColor = $cBorder
    $div.Size = New-Object Drawing.Size(1, ($panelH - 6))
    $div.Location = New-Object Drawing.Point($x, ($panelTop + 2))
    $form.Controls.Add($div)
    $x += 5
}

$form.ClientSize = New-Object Drawing.Size(($x + 2), ($panelTop + $panelH + 4))
$form.add_Paint({
    param($s, $e)
    $pen = New-Object Drawing.Pen($cBorder, 1)
    $e.Graphics.DrawRectangle($pen, 0, 0, $form.ClientSize.Width - 1, $form.ClientSize.Height - 1)
    $pen.Dispose()
})

# Restore last position or center top below AutoCAD Ribbon
$wa = [Windows.Forms.Screen]::PrimaryScreen.WorkingArea
$px = [Math]::Max($wa.Left + 8, [int](($wa.Width - $form.Width) / 2))
$py = $wa.Top + 148
if (Test-Path -LiteralPath $posFile) {
    try {
        $parts = (Get-Content -LiteralPath $posFile -Raw).Trim().Split(',')
        if ($parts.Count -eq 2) {
            $tx = [int]$parts[0]; $ty = [int]$parts[1]
            if ($tx -ge $wa.Left -and $tx -lt ($wa.Right - 60) -and $ty -ge $wa.Top -and $ty -lt ($wa.Bottom - 40)) {
                $px = $tx; $py = $ty
            }
        }
    } catch {}
}
$form.Location = New-Object Drawing.Point($px, $py)
$form.add_FormClosed({
    try { Set-Content -LiteralPath $posFile -Value "$($form.Left),$($form.Top)" -Encoding ASCII } catch {}
    $mutex.ReleaseMutex()
    $mutex.Dispose()
})

[Windows.Forms.Application]::Run($form)
