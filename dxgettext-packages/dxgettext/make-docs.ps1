<#
.SYNOPSIS
  Builds the offline documentation of dxgettext from its SourceForge wiki.

.DESCRIPTION
  Lists the pages of the wiki through the Allura REST API, downloads each page as SourceForge
  renders it and keeps only the rendered Markdown (the markdown_content block), so headings,
  anchors, tables of contents and code look exactly as in the wiki. Links between wiki pages
  become links between the local files, other SourceForge links become absolute, and pictures
  are downloaded into the images subdirectory. Every page gets a frame with a link to the start
  page and to the online version, and a style sheet. index.html leads to Home.html.

  The result is built in a new directory next to OutDir (OutDir.new) and only replaces OutDir when
  every page has been downloaded, so a failed run leaves the previous documentation alone. The old
  OutDir is renamed to OutDir.old first and only deleted once the new one is in place. An existing
  OutDir is only replaced if this script created it (it holds the file .make-docs).

  Needs Internet access, nothing but Windows PowerShell 5.1. Exit code 0 = success.

.PARAMETER OutDir
  The directory to write the documentation to. Default: dxgettext\docs\wiki next to this script.

.PARAMETER Project
  The SourceForge project. Default: dxgettext.

.PARAMETER Wiki
  The mount point of the project's wiki. Default: wiki.

.EXAMPLE
  powershell -NoProfile -ExecutionPolicy Bypass -File make-docs.ps1 -OutDir C:\temp\dxgettext-docs
#>
param(
  [string]$OutDir = (Join-Path $PSScriptRoot 'dxgettext\docs\wiki'),
  [string]$Project = 'dxgettext',
  [string]$Wiki = 'wiki'
)

$ErrorActionPreference = 'Stop'
Set-StrictMode -Version 2.0
# Windows PowerShell 5.1 may not offer TLS 1.2 by itself, which SourceForge requires
[Net.ServicePointManager]::SecurityProtocol = [Net.ServicePointManager]::SecurityProtocol -bor
  [Net.SecurityProtocolType]::Tls12

$SiteRoot = 'https://sourceforge.net'
$WikiPath = "/p/$Project/$Wiki/"
$Marker = '.make-docs'
$Utf8 = New-Object Text.UTF8Encoding($false)

function Get-Bytes([string]$Url) {
  $client = New-Object Net.WebClient
  try {
    $client.Headers['User-Agent'] = 'dxgettext make-docs.ps1'
    return $client.DownloadData($Url)
  } catch [Net.WebException] {
    throw "${Url}: $($_.Exception.Message)"
  } finally {
    $client.Dispose()
  }
}

function Get-Text([string]$Url) {
  return $Utf8.GetString((Get-Bytes $Url))
}

function ConvertTo-HtmlText([string]$Text) {
  return [Net.WebUtility]::HtmlEncode($Text)
}

# The rendered Markdown of a wiki page: the div with the class markdown_content and everything
# up to the </div> that closes it.
function Get-MarkdownContent([string]$Html, [string]$Page) {
  $start = $Html.IndexOf('<div class="markdown_content">')
  if ($start -lt 0) {
    throw "page ${Page}: no markdown_content block found, SourceForge's page layout has changed"
  }
  $depth = 0
  foreach ($m in [regex]::Matches($Html.Substring($start), '<div\b|</div\s*>')) {
    if ($m.Value.StartsWith('</')) { $depth-- } else { $depth++ }
    if ($depth -eq 0) {
      return $Html.Substring($start, $m.Index + $m.Length)
    }
  }
  throw "page ${Page}: the markdown_content block does not end"
}

# A file name (without extension) for a page name or the name of a picture: other characters
# than letters, digits, '_', '.' and '-' become '_', and names that Windows reserves for devices
# (also with an extension) or that this script writes itself (index.html) get a '_' appended.
function Get-SafeBaseName([string]$Name) {
  $base = $Name -replace '[^A-Za-z0-9_.-]', '_'
  if ($base -eq '') { $base = '_' }
  if ($base -match '^(con|prn|aux|nul|com[0-9]|lpt[0-9]|index)$') { $base += '_' }
  return $base
}

# Returns Base + Ext, or Base-2 + Ext, Base-3 + Ext, ... if that name is already in Used (a set that
# ignores case, like Windows file names), and adds the result to Used.
function Get-UniqueFileName($Used, [string]$Base, [string]$Ext) {
  $name = "$Base$Ext"
  $n = 1
  while ($Used.Contains($name)) {
    $n++
    $name = "$Base-$n$Ext"
  }
  [void]$Used.Add($name)
  return $name
}

function New-CaseSensitiveTable {
  return New-Object Collections.Hashtable ([StringComparer]::Ordinal)
}

function New-FileNameSet {
  # the comma keeps PowerShell from unrolling the (empty) set into nothing
  return ,(New-Object 'Collections.Generic.HashSet[string]' ([StringComparer]::OrdinalIgnoreCase))
}

# The colours of the code blocks: Pygments' default style, as SourceForge uses (generated with
# python3 -c "from pygments.formatters import HtmlFormatter; print(HtmlFormatter().get_style_defs('.codehilite'))")
$PygmentsCss = @'
pre { line-height: 125%; }
td.linenos .normal { color: inherit; background-color: transparent; padding-left: 5px; padding-right: 5px; }
span.linenos { color: inherit; background-color: transparent; padding-left: 5px; padding-right: 5px; }
td.linenos .special { color: #000000; background-color: #ffffc0; padding-left: 5px; padding-right: 5px; }
span.linenos.special { color: #000000; background-color: #ffffc0; padding-left: 5px; padding-right: 5px; }
.codehilite .hll { background-color: #ffffcc }
.codehilite { background: #f8f8f8; }
.codehilite .c { color: #3D7B7B; font-style: italic } /* Comment */
.codehilite .err { border: 1px solid #F00 } /* Error */
.codehilite .k { color: #008000; font-weight: bold } /* Keyword */
.codehilite .o { color: #666 } /* Operator */
.codehilite .ch { color: #3D7B7B; font-style: italic } /* Comment.Hashbang */
.codehilite .cm { color: #3D7B7B; font-style: italic } /* Comment.Multiline */
.codehilite .cp { color: #9C6500 } /* Comment.Preproc */
.codehilite .cpf { color: #3D7B7B; font-style: italic } /* Comment.PreprocFile */
.codehilite .c1 { color: #3D7B7B; font-style: italic } /* Comment.Single */
.codehilite .cs { color: #3D7B7B; font-style: italic } /* Comment.Special */
.codehilite .gd { color: #A00000 } /* Generic.Deleted */
.codehilite .ge { font-style: italic } /* Generic.Emph */
.codehilite .ges { font-weight: bold; font-style: italic } /* Generic.EmphStrong */
.codehilite .gr { color: #E40000 } /* Generic.Error */
.codehilite .gh { color: #000080; font-weight: bold } /* Generic.Heading */
.codehilite .gi { color: #008400 } /* Generic.Inserted */
.codehilite .go { color: #717171 } /* Generic.Output */
.codehilite .gp { color: #000080; font-weight: bold } /* Generic.Prompt */
.codehilite .gs { font-weight: bold } /* Generic.Strong */
.codehilite .gu { color: #800080; font-weight: bold } /* Generic.Subheading */
.codehilite .gt { color: #04D } /* Generic.Traceback */
.codehilite .kc { color: #008000; font-weight: bold } /* Keyword.Constant */
.codehilite .kd { color: #008000; font-weight: bold } /* Keyword.Declaration */
.codehilite .kn { color: #008000; font-weight: bold } /* Keyword.Namespace */
.codehilite .kp { color: #008000 } /* Keyword.Pseudo */
.codehilite .kr { color: #008000; font-weight: bold } /* Keyword.Reserved */
.codehilite .kt { color: #B00040 } /* Keyword.Type */
.codehilite .m { color: #666 } /* Literal.Number */
.codehilite .s { color: #BA2121 } /* Literal.String */
.codehilite .na { color: #687822 } /* Name.Attribute */
.codehilite .nb { color: #008000 } /* Name.Builtin */
.codehilite .nc { color: #00F; font-weight: bold } /* Name.Class */
.codehilite .no { color: #800 } /* Name.Constant */
.codehilite .nd { color: #A2F } /* Name.Decorator */
.codehilite .ni { color: #717171; font-weight: bold } /* Name.Entity */
.codehilite .ne { color: #CB3F38; font-weight: bold } /* Name.Exception */
.codehilite .nf { color: #00F } /* Name.Function */
.codehilite .nl { color: #767600 } /* Name.Label */
.codehilite .nn { color: #00F; font-weight: bold } /* Name.Namespace */
.codehilite .nt { color: #008000; font-weight: bold } /* Name.Tag */
.codehilite .nv { color: #19177C } /* Name.Variable */
.codehilite .ow { color: #A2F; font-weight: bold } /* Operator.Word */
.codehilite .w { color: #BBB } /* Text.Whitespace */
.codehilite .mb { color: #666 } /* Literal.Number.Bin */
.codehilite .mf { color: #666 } /* Literal.Number.Float */
.codehilite .mh { color: #666 } /* Literal.Number.Hex */
.codehilite .mi { color: #666 } /* Literal.Number.Integer */
.codehilite .mo { color: #666 } /* Literal.Number.Oct */
.codehilite .sa { color: #BA2121 } /* Literal.String.Affix */
.codehilite .sb { color: #BA2121 } /* Literal.String.Backtick */
.codehilite .sc { color: #BA2121 } /* Literal.String.Char */
.codehilite .dl { color: #BA2121 } /* Literal.String.Delimiter */
.codehilite .sd { color: #BA2121; font-style: italic } /* Literal.String.Doc */
.codehilite .s2 { color: #BA2121 } /* Literal.String.Double */
.codehilite .se { color: #AA5D1F; font-weight: bold } /* Literal.String.Escape */
.codehilite .sh { color: #BA2121 } /* Literal.String.Heredoc */
.codehilite .si { color: #A45A77; font-weight: bold } /* Literal.String.Interpol */
.codehilite .sx { color: #008000 } /* Literal.String.Other */
.codehilite .sr { color: #A45A77 } /* Literal.String.Regex */
.codehilite .s1 { color: #BA2121 } /* Literal.String.Single */
.codehilite .ss { color: #19177C } /* Literal.String.Symbol */
.codehilite .bp { color: #008000 } /* Name.Builtin.Pseudo */
.codehilite .fm { color: #00F } /* Name.Function.Magic */
.codehilite .vc { color: #19177C } /* Name.Variable.Class */
.codehilite .vg { color: #19177C } /* Name.Variable.Global */
.codehilite .vi { color: #19177C } /* Name.Variable.Instance */
.codehilite .vm { color: #19177C } /* Name.Variable.Magic */
.codehilite .il { color: #666 } /* Literal.Number.Integer.Long */
'@

$PageCss = @'
body { font-family: "Segoe UI", Arial, sans-serif; max-width: 60em; margin: 0 auto; padding: 0 1em 2em 1em; line-height: 1.45; color: #222; }
nav { font-size: 90%; border-bottom: 1px solid #ccc; padding: 0.5em 0; }
footer { font-size: 90%; color: #555; border-top: 1px solid #ccc; margin-top: 2em; padding-top: 0.5em; }
pre { background: #f6f6f6; border: 1px solid #ddd; padding: 0.5em; overflow-x: auto; }
code { font-family: Consolas, "Courier New", monospace; }
table { border-collapse: collapse; }
th, td { border: 1px solid #ccc; padding: 0.2em 0.6em; text-align: left; }
blockquote { border-left: 4px solid #ccc; margin-left: 0; padding-left: 1em; color: #444; }
.toc { border: 1px solid #ddd; background: #fafafa; padding: 0.3em 1em; display: inline-block; }
a.notfound { color: #a00; }
img { max-width: 100%; }
'@

# Rewrites the links and pictures of a page's rendered Markdown for the offline copy.
function Convert-Content([string]$Content, [string]$Page) {
  # Links between wiki pages: /p/<project>/<wiki>/<page>/#anchor -> <page>.html#anchor
  $wikiLink = '(href=")' + [regex]::Escape($WikiPath) + '([^/"#?]+)/?(#[^"]*)?(")'
  $Content = [regex]::Replace($Content, $wikiLink, {
      param($m)
      $name = [Uri]::UnescapeDataString($m.Groups[2].Value)
      if ($script:PageFiles.ContainsKey($name)) {
        $target = $script:PageFiles[$name]
      } else {
        Write-Warning "page ${Page}: link to the missing wiki page $name"
        $target = $SiteRoot + $WikiPath + $m.Groups[2].Value + '/'
      }
      return $m.Groups[1].Value + $target + $m.Groups[3].Value + $m.Groups[4].Value
    })
  # Everything else on SourceForge (tickets, attachments, ...): make the link absolute
  $Content = $Content -replace '\b(href|src)="/(?!/)', ('$1="' + $SiteRoot + '/')
  # Pictures: download them into images\ and point to the copy
  $Content = [regex]::Replace($Content, '(<img\b[^>]*?\bsrc=")(https?://[^"]+)(")', {
      param($m)
      $url = [Net.WebUtility]::HtmlDecode($m.Groups[2].Value)
      if (-not $script:Images.ContainsKey($url)) {
        $name = [Uri]::UnescapeDataString(([Uri]$url).Segments[-1]) -replace '[^A-Za-z0-9_.-]', '_'
        $ext = [IO.Path]::GetExtension($name)
        $base = [IO.Path]::GetFileNameWithoutExtension($name)
        if ($base -eq '' -or $base -eq '_') { $base = 'image' }
        $name = Get-UniqueFileName $script:ImageNames (Get-SafeBaseName $base) $ext
        [IO.File]::WriteAllBytes((Join-Path $script:ImageDir $name), (Get-Bytes $url))
        $script:Images[$url] = $name
      }
      return $m.Groups[1].Value + 'images/' + $script:Images[$url] + $m.Groups[3].Value
    })
  return $Content
}

# Deletes a directory of this script with its marker file last, so that a directory that cannot be
# deleted completely (a file in it is open) keeps the marker and the next run can delete it.
# Returns whether the directory is gone.
function Remove-OwnDir([string]$Dir) {
  if (-not (Test-Path -LiteralPath $Dir)) {
    return $true
  }
  Get-ChildItem -LiteralPath $Dir -Force | Where-Object { $_.Name -ne $Marker } |
    Remove-Item -Recurse -Force -ErrorAction SilentlyContinue
  if (-not (Get-ChildItem -LiteralPath $Dir -Force | Where-Object { $_.Name -ne $Marker })) {
    Remove-Item -LiteralPath $Dir -Recurse -Force -ErrorAction SilentlyContinue
  }
  return -not (Test-Path -LiteralPath $Dir)
}

function Write-Utf8([string]$Path, [string]$Text) {
  [IO.File]::WriteAllText($Path, $Text, $Utf8)
}

$OutDir = $ExecutionContext.SessionState.Path.GetUnresolvedProviderPathFromPSPath($OutDir).TrimEnd('\')
$NewDir = "$OutDir.new"
$OldDir = "$OutDir.old"
$createdNew = $false
try {
  foreach ($dir in @($OutDir, $NewDir, $OldDir)) {
    if ((Test-Path -LiteralPath $dir) -and
        (Get-ChildItem -LiteralPath $dir -Force | Select-Object -First 1) -and
        -not (Test-Path -LiteralPath (Join-Path $dir $Marker))) {
      throw "$dir exists and was not created by this script; refusing to replace it"
    }
  }
  # left over from an earlier run that failed
  foreach ($dir in @($NewDir, $OldDir)) {
    if (-not (Remove-OwnDir $dir)) {
      throw "could not delete $dir, left over from an earlier run (is a file in it open?)"
    }
  }
  New-Item -ItemType Directory -Path $NewDir | Out-Null
  $createdNew = $true
  Write-Utf8 (Join-Path $NewDir $Marker) "Created by make-docs.ps1; the whole directory is replaced by its next run.`r`n"
  $script:ImageDir = Join-Path $NewDir 'images'
  New-Item -ItemType Directory -Path $script:ImageDir | Out-Null

  $pages = @((Get-Text "$SiteRoot/rest$WikiPath" | ConvertFrom-Json).pages)
  if ($pages.Count -eq 0) {
    throw "the wiki $SiteRoot$WikiPath has no pages"
  }
  # Page names and URLs are compared with case, file names (on Windows) without
  $script:PageFiles = New-CaseSensitiveTable
  $script:Images = New-CaseSensitiveTable
  $script:ImageNames = New-FileNameSet
  $pageFileNames = New-FileNameSet
  [void]$pageFileNames.Add('index.html')
  foreach ($page in $pages) {
    $script:PageFiles[$page] = Get-UniqueFileName $pageFileNames (Get-SafeBaseName $page) '.html'
  }

  $date = (Get-Date).ToString('yyyy-MM-dd')
  $start = if ($script:PageFiles.ContainsKey('Home')) { $script:PageFiles['Home'] } else { $script:PageFiles[$pages[0]] }
  foreach ($page in $pages) {
    $online = $SiteRoot + $WikiPath + [Uri]::EscapeDataString($page) + '/'
    Write-Host "$page ..."
    $content = Convert-Content (Get-MarkdownContent (Get-Text $online) $page) $page
    $h1 = [regex]::Match($content, '<h1\b[^>]*>(.*?)</h1>', 'Singleline')
    if ($h1.Success) {
      $title = [Net.WebUtility]::HtmlDecode(($h1.Groups[1].Value -replace '<[^>]+>', '')).Trim()
    } else {
      $title = $page
    }
    if ($page -eq 'Home') {
      $title = 'dxgettext documentation'
    } else {
      $title = "$title - dxgettext documentation"
    }
    $html = @"
<!DOCTYPE html>
<html lang="en">
<head>
<meta charset="utf-8">
<title>$(ConvertTo-HtmlText $title)</title>
<link rel="stylesheet" href="style.css">
</head>
<body>
<nav><a href="$start">dxgettext documentation</a> | <a href="$online">this page in the wiki</a></nav>
$content
<footer><a href="$start">Back to the start page</a><br>
Generated on $date from the <a href="$SiteRoot$WikiPath">dxgettext wiki</a>, where the current version is.</footer>
</body>
</html>
"@
    Write-Utf8 (Join-Path $NewDir $script:PageFiles[$page]) ($html -replace "`r?`n", "`r`n")
  }

  Write-Utf8 (Join-Path $NewDir 'index.html') (@"
<!DOCTYPE html>
<html lang="en">
<head>
<meta charset="utf-8">
<meta http-equiv="refresh" content="0; url=$start">
<title>dxgettext documentation</title>
</head>
<body><p><a href="$start">dxgettext documentation</a></p></body>
</html>
"@ -replace "`r?`n", "`r`n")
  Write-Utf8 (Join-Path $NewDir 'style.css') (($PageCss + "`n" + $PygmentsCss) -replace "`r?`n", "`r`n")

  # Swap: the old directory is only deleted once the new one is in place. If the move fails, the
  # old one gets its name back (and the catch block below deletes the new one).
  if (Test-Path -LiteralPath $OutDir) {
    Rename-Item -LiteralPath $OutDir -NewName (Split-Path -Leaf $OldDir)
  }
  try {
    if (Test-Path -LiteralPath $OutDir) {
      # Move-Item would move the new directory into it
      throw "$OutDir could not be renamed to $OldDir"
    }
    Move-Item -LiteralPath $NewDir -Destination $OutDir
  } catch {
    if ((Test-Path -LiteralPath $OldDir) -and -not (Test-Path -LiteralPath $OutDir)) {
      Rename-Item -LiteralPath $OldDir -NewName (Split-Path -Leaf $OutDir)
    }
    throw
  }
  if (-not (Remove-OwnDir $OldDir)) {
    # the new documentation is in place; the next run deletes the rest
    Write-Warning "could not delete $OldDir completely; the next run will"
  }
  Write-Host "$($pages.Count) pages and $($script:Images.Count) pictures written to $OutDir"
  exit 0
} catch {
  Write-Host "make-docs.ps1: $($_.Exception.Message)" -ForegroundColor Red
  # only the one this run created: one that was refused above is not this script's
  if ($createdNew -and -not (Remove-OwnDir $NewDir)) {
    Write-Warning "could not delete $NewDir completely; the next run will"
  }
  exit 1
}
