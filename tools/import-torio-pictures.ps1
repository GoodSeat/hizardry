<#
.SYNOPSIS
  Import Torio's free monster illustrations from a local res_org/ folder into res/pictures/<id>.png
  with deterministic black-background flood-fill transparency (no AI used).

.DESCRIPTION
  Maps all 608 PictureIDs defined in tools/torio-picture-map.json to matching source files inside
  -SourceDir (e.g. res_org/01 Monster basic v20/...), removes the exterior black background via
  edge BFS flood-fill + anti-aliased edge feathering, trims empty margins, resizes to fit -MaxSize,
  and outputs transparent PNG files to -OutDir.

  IMPORTANT (License Note):
  Imported third-party images are ignored by .gitignore by default so they are not redistributed
  as raw asset packs in public repositories. Please follow the original author's terms of use
  (Torio / pixiv ID 5887541) and include proper credit when using in your own game.

.EXAMPLE
  powershell -ExecutionPolicy Bypass -File tools/import-torio-pictures.ps1
  powershell -ExecutionPolicy Bypass -File tools/import-torio-pictures.ps1 -Overwrite -MaxSize 512
#>
[CmdletBinding()]
param(
  [string]$SourceDir      = "res_org",
  [string]$MapFile        = "tools/torio-picture-map.json",
  [string]$OutDir         = "res/pictures",
  [int]   $MaxSize        = 512,
  [int]   $BlackThreshold = 20,
  [int]   $FeatherRange   = 32,
  [switch]$Overwrite,
  [string]$Ids = ""
)

Set-StrictMode -Version Latest
$ErrorActionPreference = "Stop"

if (-not (Test-Path $SourceDir)) {
  throw "Source directory not found: $SourceDir. Download Torio's monster pack and extract it into '$SourceDir'."
}
if (-not (Test-Path $MapFile)) {
  throw "Mapping file not found: $MapFile"
}
if (-not (Test-Path $OutDir)) {
  New-Item -ItemType Directory -Path $OutDir -Force | Out-Null
}

$idFilter = $null
if (-not [string]::IsNullOrWhiteSpace($Ids)) {
  $idFilter = @($Ids.Split(",") | ForEach-Object { [int]$_.Trim() })
}

# Load PictureID -> Torio filename mapping
$mapObj = Get-Content $MapFile -Raw -Encoding UTF8 | ConvertFrom-Json
$entries = New-Object System.Collections.Generic.List[object]
foreach ($prop in $mapObj.PSObject.Properties) {
  $idNum = [int]$prop.Name
  if ($idFilter -and ($idFilter -notcontains $idNum)) { continue }
  $entries.Add([PSCustomObject]@{ Id = $idNum; Name = [string]$prop.Value })
}

# Index all image files under SourceDir (prefer Monster packs over unrelated folders)
$fileIndex = @{}
$allImgs = Get-ChildItem -Path $SourceDir -Recurse -File | Where-Object {
  $_.Extension.ToLowerInvariant() -in @(".jpg", ".jpeg", ".png", ".webp")
}
foreach ($f in $allImgs) {
  $full = $f.FullName
  $keyFull = $f.Name.ToLowerInvariant()
  $keyStem = [System.IO.Path]::GetFileNameWithoutExtension($f.Name).ToLowerInvariant()
  if (-not $fileIndex.ContainsKey($keyFull)) { $fileIndex[$keyFull] = $full }
  if (-not $fileIndex.ContainsKey($keyStem)) { $fileIndex[$keyStem] = $full }
}

# Compile fast C# LockBits processor (pure deterministic pixel algorithm, zero external deps)
$csharpCode = @"
using System;
using System.Collections.Concurrent;
using System.Collections.Generic;
using System.Drawing;
using System.Drawing.Drawing2D;
using System.Drawing.Imaging;
using System.Runtime.InteropServices;
using System.Threading;
using System.Threading.Tasks;

public static class TorioImageProcessor
{
    public static string[] ProcessBatch(string[] srcPaths, string[] dstPaths, int maxSize, int blackThreshold, int featherRange)
    {
        var errors = new ConcurrentBag<string>();
        int done = 0;
        int total = srcPaths.Length;
        var opts = new ParallelOptions { MaxDegreeOfParallelism = Math.Min(8, Math.Max(1, Environment.ProcessorCount)) };
        Parallel.For(0, total, opts, i =>
        {
            try
            {
                ProcessOne(srcPaths[i], dstPaths[i], maxSize, blackThreshold, featherRange);
                int cur = Interlocked.Increment(ref done);
                if (cur % 100 == 0 || cur == total)
                {
                    Console.WriteLine("  [" + cur + "/" + total + "]");
                }
            }
            catch (Exception ex)
            {
                errors.Add(dstPaths[i] + ": " + ex.Message);
            }
        });
        return errors.ToArray();
    }

    public static void ProcessOne(string srcPath, string dstPath, int maxSize, int blackThreshold, int featherRange)
    {
        using (var orig = new Bitmap(srcPath))
        {
            int w = orig.Width;
            int h = orig.Height;
            using (var argb = new Bitmap(w, h, PixelFormat.Format32bppArgb))
            {
                using (var g = Graphics.FromImage(argb))
                {
                    g.CompositingMode = CompositingMode.SourceCopy;
                    g.DrawImage(orig, 0, 0, w, h);
                }

                var rect = new Rectangle(0, 0, w, h);
                var data = argb.LockBits(rect, ImageLockMode.ReadWrite, PixelFormat.Format32bppArgb);
                int stride = data.Stride;
                int totalBytes = stride * h;
                byte[] buf = new byte[totalBytes];
                Marshal.Copy(data.Scan0, buf, 0, totalBytes);

                // 1. Check whether border already has alpha transparency
                int borderTotal = 0;
                int borderTransparent = 0;
                for (int x = 0; x < w; x++)
                {
                    borderTotal += 2;
                    if (buf[x * 4 + 3] < 245) borderTransparent++;
                    if (buf[(h - 1) * stride + x * 4 + 3] < 245) borderTransparent++;
                }
                for (int y = 1; y < h - 1; y++)
                {
                    borderTotal += 2;
                    if (buf[y * stride + 3] < 245) borderTransparent++;
                    if (buf[y * stride + (w - 1) * 4 + 3] < 245) borderTransparent++;
                }

                bool alreadyTransparent = borderTotal > 0 && (borderTransparent * 5 >= borderTotal);

                if (!alreadyTransparent)
                {
                    // 2. Exterior BFS flood-fill from image borders for black background
                    bool[] isBg = new bool[w * h];
                    var queue = new Queue<int>(w * 4);

                    Action<int, int> trySeed = (sx, sy) =>
                    {
                        int p = sy * w + sx;
                        if (isBg[p]) return;
                        int off = sy * stride + sx * 4;
                        int b = buf[off];
                        int gg = buf[off + 1];
                        int r = buf[off + 2];
                        int vmax = Math.Max(r, Math.Max(gg, b));
                        if (vmax <= blackThreshold)
                        {
                            isBg[p] = true;
                            queue.Enqueue(p);
                        }
                    };

                    for (int x = 0; x < w; x++) { trySeed(x, 0); trySeed(x, h - 1); }
                    for (int y = 1; y < h - 1; y++) { trySeed(0, y); trySeed(w - 1, y); }

                    while (queue.Count > 0)
                    {
                        int cur = queue.Dequeue();
                        int cx = cur % w;
                        int cy = cur / w;

                        if (cx > 0)     trySeed(cx - 1, cy);
                        if (cx + 1 < w) trySeed(cx + 1, cy);
                        if (cy > 0)     trySeed(cx, cy - 1);
                        if (cy + 1 < h) trySeed(cx, cy + 1);
                    }

                    // 3. Remove isolated 1px JPEG compression specks attached to background
                    int speckLimit = blackThreshold + 12;
                    for (int y = 1; y < h - 1; y++)
                    {
                        int row = y * w;
                        int rowOff = y * stride;
                        for (int x = 1; x < w - 1; x++)
                        {
                            int p = row + x;
                            if (isBg[p]) continue;
                            int bgN = (isBg[p - 1] ? 1 : 0) + (isBg[p + 1] ? 1 : 0)
                                    + (isBg[p - w] ? 1 : 0) + (isBg[p + w] ? 1 : 0);
                            if (bgN >= 3)
                            {
                                int off = rowOff + x * 4;
                                int vmax = Math.Max(buf[off + 2], Math.Max(buf[off + 1], buf[off]));
                                if (vmax <= speckLimit) isBg[p] = true;
                            }
                        }
                    }

                    // 4. Apply alpha = 0 to background and smooth anti-aliased feathering on rim
                    int softCap = blackThreshold + Math.Max(1, featherRange);
                    for (int y = 0; y < h; y++)
                    {
                        int row = y * w;
                        int rowOff = y * stride;
                        for (int x = 0; x < w; x++)
                        {
                            int p = row + x;
                            int off = rowOff + x * 4;
                            if (isBg[p])
                            {
                                buf[off] = 0;
                                buf[off + 1] = 0;
                                buf[off + 2] = 0;
                                buf[off + 3] = 0;
                                continue;
                            }

                            bool touchesBg =
                                (x > 0 && isBg[p - 1]) ||
                                (x + 1 < w && isBg[p + 1]) ||
                                (y > 0 && isBg[p - w]) ||
                                (y + 1 < h && isBg[p + w]);

                            if (touchesBg)
                            {
                                int b = buf[off];
                                int gg = buf[off + 1];
                                int r = buf[off + 2];
                                int vmax = Math.Max(r, Math.Max(gg, b));
                                if (vmax < softCap)
                                {
                                    double t = (double)(vmax - blackThreshold) / Math.Max(1, featherRange);
                                    if (t < 0.0) t = 0.0;
                                    if (t > 1.0) t = 1.0;
                                    int a = (int)Math.Round(t * 255.0);
                                    buf[off + 3] = (byte)a;
                                    // Un-premultiply dark edge against black to eliminate dark halo
                                    if (a > 8 && a < 255)
                                    {
                                        double inv = 255.0 / a;
                                        buf[off]     = (byte)Math.Min(255, (int)Math.Round(b  * inv));
                                        buf[off + 1] = (byte)Math.Min(255, (int)Math.Round(gg * inv));
                                        buf[off + 2] = (byte)Math.Min(255, (int)Math.Round(r  * inv));
                                    }
                                    else if (a <= 8)
                                    {
                                        buf[off] = buf[off + 1] = buf[off + 2] = buf[off + 3] = 0;
                                    }
                                }
                            }
                        }
                    }
                }

                // 5. Find tight non-transparent bounding box (alpha > 12)
                int minX = w, minY = h, maxX = -1, maxY = -1;
                for (int y = 0; y < h; y++)
                {
                    int rowOff = y * stride;
                    for (int x = 0; x < w; x++)
                    {
                        if (buf[rowOff + x * 4 + 3] > 12)
                        {
                            if (x < minX) minX = x;
                            if (x > maxX) maxX = x;
                            if (y < minY) minY = y;
                            if (y > maxY) maxY = y;
                        }
                    }
                }

                Marshal.Copy(buf, 0, data.Scan0, totalBytes);
                argb.UnlockBits(data);

                if (maxX < minX || maxY < minY)
                {
                    minX = 0; minY = 0; maxX = w - 1; maxY = h - 1;
                }
                else
                {
                    int pad = 4;
                    minX = Math.Max(0, minX - pad);
                    minY = Math.Max(0, minY - pad);
                    maxX = Math.Min(w - 1, maxX + pad);
                    maxY = Math.Min(h - 1, maxY + pad);
                }

                int cropW = maxX - minX + 1;
                int cropH = maxY - minY + 1;
                double scale = Math.Min(1.0, (double)maxSize / Math.Max(cropW, cropH));
                int outW = Math.Max(1, (int)Math.Round(cropW * scale));
                int outH = Math.Max(1, (int)Math.Round(cropH * scale));

                using (var dst = new Bitmap(outW, outH, PixelFormat.Format32bppArgb))
                using (var g = Graphics.FromImage(dst))
                using (var ia = new ImageAttributes())
                {
                    g.Clear(Color.Transparent);
                    g.CompositingMode = CompositingMode.SourceCopy;
                    g.CompositingQuality = CompositingQuality.HighQuality;
                    g.InterpolationMode = InterpolationMode.HighQualityBicubic;
                    g.SmoothingMode = SmoothingMode.HighQuality;
                    g.PixelOffsetMode = PixelOffsetMode.HighQuality;
                    ia.SetWrapMode(WrapMode.TileFlipXY);

                    g.DrawImage(
                        argb,
                        new Rectangle(0, 0, outW, outH),
                        minX, minY, cropW, cropH,
                        GraphicsUnit.Pixel,
                        ia
                    );
                    dst.Save(dstPath, ImageFormat.Png);
                }
            }
        }
    }
}
"@

Add-Type -TypeDefinition $csharpCode -ReferencedAssemblies @("System.Drawing")

# Build work list
$jobs = New-Object System.Collections.Generic.List[object]
$skipped = 0
$missing = New-Object System.Collections.Generic.List[string]

foreach ($e in $entries) {
  $outPath = Join-Path $OutDir ("{0}.png" -f $e.Id)
  if ((-not $Overwrite) -and (Test-Path $outPath)) {
    $skipped++
    continue
  }
  $key = $e.Name.ToLowerInvariant()
  if (-not $fileIndex.ContainsKey($key)) {
    $missing.Add(("{0} ({1})" -f $e.Id, $e.Name))
    continue
  }
  $jobs.Add([PSCustomObject]@{
    Id      = $e.Id
    SrcPath = $fileIndex[$key]
    DstPath = (Join-Path (Resolve-Path $OutDir).Path ("{0}.png" -f $e.Id))
  })
}

Write-Host ("Torio Picture Importer: total={0}, to_process={1}, skipped_existing={2}, missing={3}" -f $entries.Count, $jobs.Count, $skipped, $missing.Count)
if ($missing.Count -gt 0) {
  Write-Warning ("Missing source files: " + (($missing | Select-Object -First 10) -join ", "))
}

$sw = [System.Diagnostics.Stopwatch]::StartNew()
$errors = @()
if ($jobs.Count -gt 0) {
  [string[]]$srcArr = @($jobs | ForEach-Object { $_.SrcPath })
  [string[]]$dstArr = @($jobs | ForEach-Object { $_.DstPath })
  $errors = [TorioImageProcessor]::ProcessBatch($srcArr, $dstArr, $MaxSize, $BlackThreshold, $FeatherRange)
}
$done = $jobs.Count - $errors.Count
$sw.Stop()
Write-Host ("Completed: generated={0}, skipped={1}, errors={2}, elapsed={3:N1}s" -f $done, $skipped, $errors.Count, $sw.Elapsed.TotalSeconds)
if ($errors.Count -gt 0) {
  Write-Warning ("Errors: " + ($errors -join "; "))
  exit 1
}
