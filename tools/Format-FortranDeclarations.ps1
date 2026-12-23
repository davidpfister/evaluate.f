<#
.SYNOPSIS
    Formats the declarations of Fortran functions and subroutines.

.DESCRIPTION
    In each procedure, the declaration section (after USE, IMPORT and
    IMPLICIT) is rewritten as:

        function my_f(a, b, c) result(res)
            integer, intent(in)             :: a
            double precision, intent(inout) :: b
            integer, intent(out)            :: c
            !private
            integer :: i, j, k
            logical :: ok

            ...

    - The declarations of the dummy arguments and of the function result
      come first, in their original order, with '::' aligned.
    - The line '!private' separates them from the local variables (only when
      there are local variables).
    - Local declarations with the same type and attributes are merged into
      one line, 'type :: a, b', in the order their types first appear. A
      merged line longer than MaxLineLength is split into several lines of
      the same type. PARAMETER constants come first, as written and not
      merged, since other declarations may depend on them. A declaration with
      a comment or continuation lines is moved with its type but not merged.
    - A blank line separates the declarations from the body, with or
      without local variables.

    A procedure is left as it is when its declaration section holds anything
    the script cannot rewrite safely: preprocessor lines, several statements
    on a line, a declaration without '::', or a continued declaration that
    declares arguments and local variables together. Running the script twice
    changes nothing the second time.

.PARAMETER Path
    Files or folders to format; folders are searched recursively for .f90
    and .F90 files.

.PARAMETER Exclude
    Files whose path contains one of these folder names are skipped.

.PARAMETER Check
    Changes nothing: lists the files that would change and exits with 1 if
    there are any.

.PARAMETER MaxLineLength
    The longest line a merge or an alignment may produce (132: the free-form
    limit).

.EXAMPLE
    ./tools/Format-FortranDeclarations.ps1 ./src ./app

.EXAMPLE
    ./tools/Format-FortranDeclarations.ps1 ./src -Check
#>
[CmdletBinding()]
param(
    [Parameter(Position = 0, ValueFromRemainingArguments = $true)]
    [string[]]$Path = @('.'),

    [string[]]$Exclude = @('generated', 'build', 'fixtures', '.git'),

    [switch]$Check,

    [int]$MaxLineLength = 132
)

Set-StrictMode -Version 2
$ErrorActionPreference = 'Stop'

# ---- lexical helpers ---------------------------------------------------------

# The code and the comment ('!...', or '') of a line; '!' in strings is code.
function Split-Code([string]$Line) {
    $quote = [char]0
    for ($i = 0; $i -lt $Line.Length; $i++) {
        $c = $Line[$i]
        if ($quote -ne [char]0) {
            if ($c -eq $quote) { $quote = [char]0 }
            continue
        }
        if ($c -eq [char]"'" -or $c -eq [char]'"') { $quote = $c; continue }
        if ($c -eq [char]'!') { return , @($Line.Substring(0, $i), $Line.Substring($i)) }
    }
    return , @($Line, '')
}

# The index of Token in Code outside strings and brackets, -1 if none.
function Find-TopLevel([string]$Code, [string]$Token) {
    $depth = 0
    $quote = [char]0
    for ($i = 0; $i -lt $Code.Length; $i++) {
        $c = $Code[$i]
        if ($quote -ne [char]0) {
            if ($c -eq $quote) { $quote = [char]0 }
            continue
        }
        if ($c -eq [char]"'" -or $c -eq [char]'"') { $quote = $c; continue }
        if ($c -eq [char]'(' -or $c -eq [char]'[') { $depth++; continue }
        if ($c -eq [char]')' -or $c -eq [char]']') { $depth--; continue }
        if ($depth -eq 0 -and $i + $Token.Length -le $Code.Length -and
            $Code.Substring($i, $Token.Length) -eq $Token) { return $i }
    }
    return -1
}

# Code split at the commas outside strings and brackets, each part trimmed.
function Split-TopLevel([string]$Code) {
    $parts = New-Object System.Collections.Generic.List[string]
    $rest = $Code
    while ($true) {
        $k = Find-TopLevel $rest ','
        if ($k -lt 0) { $parts.Add($rest.Trim()); break }
        $parts.Add($rest.Substring(0, $k).Trim())
        $rest = $rest.Substring($k + 1)
    }
    return , $parts
}

function Get-Indent([string]$Line) {
    return $Line.Substring(0, $Line.Length - $Line.TrimStart().Length)
}

# The statement that starts at line Index: its last line and its code with
# the continuations joined (comment lines between them skipped).
function Get-Statement($Lines, [int]$Index) {
    $code = ''
    $hasComment = $false
    $j = $Index
    while ($j -lt $Lines.Count) {
        $parts = Split-Code $Lines[$j]
        $part = $parts[0].Trim()
        if ($parts[1] -ne '') { $hasComment = $true }
        if ($j -gt $Index -and $part -eq '') { $j++; continue }   # comment line inside a continuation
        if ($part.StartsWith('&')) { $part = $part.Substring(1) }
        if ($part.EndsWith('&')) {
            $code += $part.Substring(0, $part.Length - 1)
            $j++
            continue
        }
        $code += $part
        break
    }
    if ($j -ge $Lines.Count) { $j = $Lines.Count - 1 }
    return [pscustomobject]@{ Last = $j; Code = $code; HasComment = $hasComment }
}

# ---- procedures --------------------------------------------------------------

$kindParens = '(?:\s*\([^()]*(?:\([^()]*\)[^()]*)*\))?'
$prefix = '(?:(?:pure|impure|elemental|recursive|non_recursive|module|simple)\s+' +
          '|(?:integer|real|logical|complex|character)' + $kindParens + '\s+' +
          '|double\s+precision\s+' +
          '|(?:type|class)\s*\(\s*[\w*]+\s*\)\s+)*'
$headerRegex = [regex]('^\s*' + $prefix + '(function|subroutine)\s+(\w+)\s*(?:\(([^)]*)\))?(.*)$')
$moduleProcRegex = [regex]'^\s*module\s+procedure\s+(\w+)\s*$'
$declRegex = [regex]'^\s*(integer|real|double\s*precision|complex|logical|character|type\s*\(|class\s*\(|procedure\s*\()'
$preambleRegex = [regex]'^\s*(use|import|implicit)\b'

# The names a procedure header declares as dummies or result, or $null when
# the statement is not a header. A separate module procedure ('module
# procedure name') redeclares none.
function Get-Header([string]$Code) {
    $o = [System.Text.RegularExpressions.RegexOptions]::IgnoreCase
    $m = [regex]::Match($Code, $moduleProcRegex.ToString(), $o)
    if ($m.Success) { return , @() }
    $m = [regex]::Match($Code, $headerRegex.ToString(), $o)
    if (-not $m.Success) { return $null }
    $names = New-Object System.Collections.Generic.List[string]
    if ($m.Groups[3].Success) {
        foreach ($a in $m.Groups[3].Value.Split(',')) {
            $a = $a.Trim().ToLower()
            if ($a -ne '' -and $a -ne '*') { $names.Add($a) }
        }
    }
    if ($m.Groups[1].Value.ToLower() -eq 'function') {
        $r = [regex]::Match($m.Groups[4].Value, '\bresult\s*\(\s*(\w+)\s*\)', $o)
        if ($r.Success) { $names.Add($r.Groups[1].Value.ToLower()) }
        else { $names.Add($m.Groups[2].Value.ToLower()) }
    }
    return , $names.ToArray()
}

function Test-Declaration([string]$Code) {
    $o = [System.Text.RegularExpressions.RegexOptions]::IgnoreCase
    return ([regex]::IsMatch($Code, $declRegex.ToString(), $o) -and (Find-TopLevel $Code '::') -ge 0)
}

function Test-Parameter([string]$Left) {
    foreach ($a in (Split-TopLevel $Left)) { if ($a.ToLower() -eq 'parameter') { return $true } }
    return $false
}

# One declaration line: indent, left side padded to Width, ' :: ', rest; not
# padded when that would pass the line length.
function Format-Line([string]$Indent, [string]$Left, [string]$Rest, [int]$Width) {
    $line = $Indent + $Left.PadRight($Width) + ' :: ' + $Rest
    if ($line.TrimEnd().Length -gt $MaxLineLength) { $line = $Indent + $Left + ' :: ' + $Rest }
    return $line.TrimEnd()
}

# The lines of a declaration kept whole: its comments, its first line
# rewritten with the left side padded to Width, its continuation lines.
function Format-Whole($Item, [string]$Indent, [int]$Width) {
    $out = New-Object System.Collections.Generic.List[string]
    foreach ($c in $Item.Comments) { $out.Add($c) }
    $out.Add((Format-Line $Indent $Item.Left $Item.FirstRest $Width))
    for ($k = 1; $k -lt $Item.Lines.Count; $k++) { $out.Add($Item.Lines[$k]) }
    return , $out
}

# The new lines of the declaration section that starts after line Start of
# a procedure with the dummies and result Names, as
# @{ First; Last; Lines }; $null when nothing is to be done or it cannot be
# done safely.
function Format-Section($Lines, [int]$Start, [string[]]$Names) {
    $items = New-Object System.Collections.Generic.List[object]
    $pending = New-Object System.Collections.Generic.List[int]
    $first = -1
    $last = -1
    $i = $Start
    while ($i -lt $Lines.Count) {
        $t = $Lines[$i].Trim()
        if ($t -eq '') { $i++; continue }
        if ($t.StartsWith('#')) { return $null }
        if ($t.StartsWith('!')) { $pending.Add($i); $i++; continue }
        $stmt = Get-Statement $Lines $i
        if ($preambleRegex.IsMatch($stmt.Code)) {
            if ($items.Count -gt 0) { return $null }
            $pending.Clear()
            $i = $stmt.Last + 1
            continue
        }
        if (-not (Test-Declaration $stmt.Code)) { break }
        if ((Find-TopLevel $stmt.Code ';') -ge 0) { return $null }

        $code = $stmt.Code
        $k = Find-TopLevel $code '::'
        $left = $code.Substring(0, $k).Trim()
        $entities = Split-TopLevel $code.Substring($k + 2)
        # The text after '::' on the first line, comment and '&' included.
        $raw = $Lines[$i]
        $firstCode = (Split-Code $raw)[0]
        $k1 = Find-TopLevel $firstCode '::'
        if ($k1 -lt 0) { return $null }
        $firstRest = $raw.Substring($k1 + 2).Trim()

        $comments = New-Object System.Collections.Generic.List[string]
        foreach ($p in $pending) {
            if ($Lines[$p].Trim().ToLower() -ne '!private') { $comments.Add($Lines[$p]) }
        }
        if ($first -lt 0) {
            if ($pending.Count -gt 0) { $first = $pending[0] } else { $first = $i }
        }
        $own = New-Object System.Collections.Generic.List[string]
        for ($j = $i; $j -le $stmt.Last; $j++) { $own.Add($Lines[$j]) }
        $items.Add([pscustomobject]@{
            Left      = $left
            Key       = ($left -replace '\s', '').ToLower()
            Entities  = $entities
            Lines     = $own
            FirstRest = $firstRest
            Comments  = $comments
            Whole     = ($stmt.Last -gt $i) -or $stmt.HasComment -or ($comments.Count -gt 0)
        })
        $pending.Clear()
        $last = $stmt.Last
        $i = $stmt.Last + 1
    }
    if ($items.Count -eq 0) { return $null }

    $indent = Get-Indent $items[0].Lines[0]
    $argItems = New-Object System.Collections.Generic.List[object]       # declarations kept whole
    $params = New-Object System.Collections.Generic.List[object]
    $groups = [ordered]@{}                                            # key -> @{ Left; Entities; Whole }
    foreach ($it in $items) {
        $mine = New-Object System.Collections.Generic.List[string]
        $locals = New-Object System.Collections.Generic.List[string]
        foreach ($e in $it.Entities) {
            $name = ([regex]::Match($e, '^\s*(\w+)')).Groups[1].Value.ToLower()
            if ($Names -contains $name) { $mine.Add($e) } else { $locals.Add($e) }
        }
        if ($locals.Count -eq 0) { $argItems.Add($it); continue }
        if ($mine.Count -gt 0) {
            if ($it.Whole) { return $null }
            # Arguments and local variables in one line: split.
            $argItems.Add([pscustomobject]@{ Left = $it.Left; FirstRest = ($mine -join ', ');
                    Lines = @($null); Comments = @() })
        }
        if (Test-Parameter $it.Left) { $params.Add($it); continue }
        if (-not $groups.Contains($it.Key)) {
            $groups[$it.Key] = [pscustomobject]@{ Left = $it.Left;
                Entities = (New-Object System.Collections.Generic.List[string]);
                Whole = (New-Object System.Collections.Generic.List[object]) }
        }
        if ($it.Whole) { $groups[$it.Key].Whole.Add($it) }
        else { foreach ($e in $locals) { $groups[$it.Key].Entities.Add($e) } }
    }

    $out = New-Object System.Collections.Generic.List[string]
    $width = 0
    foreach ($a in $argItems) { $width = [Math]::Max($width, $a.Left.Length) }
    foreach ($a in $argItems) { foreach ($l in (Format-Whole $a $indent $width)) { $out.Add($l) } }
    if ($params.Count -gt 0 -or $groups.Count -gt 0) {
        $out.Add($indent + '!private')
        foreach ($p in $params) { foreach ($l in (Format-Whole $p $indent 0)) { $out.Add($l) } }
        foreach ($g in $groups.Values) {
            $line = ''
            foreach ($e in $g.Entities) {
                if ($line -eq '') { $line = $indent + $g.Left + ' :: ' + $e; continue }
                if (($line + ', ' + $e).Length -gt $MaxLineLength) {
                    $out.Add($line)
                    $line = $indent + $g.Left + ' :: ' + $e
                } else {
                    $line += ', ' + $e
                }
            }
            if ($line -ne '') { $out.Add($line) }
            foreach ($w in $g.Whole) { foreach ($l in (Format-Whole $w $indent 0)) { $out.Add($l) } }
        }
    }
    # A blank line between the declarations and the body (none when there is
    # one already, or no body: the next line ends the procedure).
    if ($last + 1 -lt $Lines.Count) {
        $next = $Lines[$last + 1].Trim()
        if ($next -ne '' -and $next -notmatch '^(?i)end(\s+(function|subroutine|procedure)\b.*)?$') {
            $out.Add('')
        }
    }
    return [pscustomobject]@{ First = $first; Last = $last; Lines = $out }
}

# ---- files -------------------------------------------------------------------

function Format-File([string]$File) {
    $text = [System.IO.File]::ReadAllText($File)
    $eol = "`n"
    if ($text.Contains("`r`n")) { $eol = "`r`n" }
    $lines = New-Object System.Collections.Generic.List[string]
    foreach ($l in ($text -split "`r?`n")) { $lines.Add($l) }

    $i = 0
    while ($i -lt $lines.Count) {
        $t = $lines[$i].Trim()
        if ($t -eq '' -or $t.StartsWith('!') -or $t.StartsWith('#')) { $i++; continue }
        $stmt = Get-Statement $lines $i
        $names = Get-Header $stmt.Code
        if ($null -ne $names) {
            $section = Format-Section $lines ($stmt.Last + 1) $names
            if ($null -ne $section) {
                $lines.RemoveRange($section.First, $section.Last - $section.First + 1)
                $lines.InsertRange($section.First, $section.Lines)
            }
        }
        $i = $stmt.Last + 1
    }
    $new = $lines -join $eol
    if ($new -ceq $text) { return $false }
    if (-not $Check) {
        [System.IO.File]::WriteAllText($File, $new, (New-Object System.Text.UTF8Encoding($false)))
    }
    return $true
}

$files = foreach ($p in $Path) {
    if (Test-Path $p -PathType Container) {
        Get-ChildItem -Path $p -Recurse -File | Where-Object { $_.Extension -ieq '.f90' }
    } else {
        Get-Item $p
    }
}
$changed = 0
foreach ($f in $files) {
    $skip = $false
    foreach ($x in $Exclude) {
        if ($f.FullName -match ('[\\/]' + [regex]::Escape($x) + '[\\/]')) { $skip = $true }
    }
    if ($skip) { continue }
    if (Format-File $f.FullName) {
        $changed++
        if ($Check) { Write-Host "would format $($f.FullName)" } else { Write-Host "formatted $($f.FullName)" }
    }
}
if ($Check -and $changed -gt 0) { exit 1 }
