$sectionsDir = Join-Path $PSScriptRoot "sections"
$outMonthly = Join-Path $PSScriptRoot "plan_monthly.csv"
$outQuarterly = Join-Path $PSScriptRoot "plan_quarterly.csv"

$skipPatterns = @(
  'Наименование показателей',
  'Количество дней',
  'Количество определений',
  'по месяцам',
  'за год',
  '№ п/п',
  'Номера ПНЗ',
  'Количество ПНЗ',
  'График работ',
  '^1\.\d\.'
)

function Clean-Text($text) {
  $text = $text -replace "`r`n", "`n"
  $text = $text -replace "`r", "`n"
  $text = ($text.ToCharArray() | ForEach-Object { if ([int]$_ -lt 9 -or ([int]$_ -gt 13 -and [int]$_ -lt 32)) { ' ' } else { $_ } }) -join ''
  $text = $text -replace "[ \t]+", " "
  $text = $text -replace "`n{3,}", "`n`n"
  $text.Trim()
}

function Extract-Numbers($text, $count) {
  $m = [regex]::Match($text, "(\d+\s+){$($count-1)}\d+$")
  if (-not $m.Success) { return $null }
  $nums = $m.Value -split "\s+" | ForEach-Object { [int]$_ }
  if ($nums.Count -ne $count) { return $null }
  return @{ numbers = $nums; index = $m.Index }
}

function Is-SkipParam($param) {
  foreach ($p in $skipPatterns) {
    if ($param -match $p) { return $true }
  }
  return $false
}

function Extract-Pnz($prefix) {
  $pnz_list = ""
  $pattern = '(?:^|\s)(\d{1,2}(?:\s*,\s*\d{1,2})*)(?:\s*,\s*)?$'
  if ($prefix -match $pattern) {
    $candidate = $matches[1].Trim()
    # avoid treating PM/RM indices as PNZ list
    if ($prefix -match "РМ-\s*$candidate$" -or $prefix -match "PM-?\s*$candidate$" ) {
      return @{ pnz = ""; prefix = $prefix }
    }
    $pnz_list = $candidate
    $prefix = $prefix.Substring(0, $prefix.Length - $matches[0].Length).Trim()
    $prefix = $prefix -replace '\s+\d+$', ''
  }
  return @{ pnz = $pnz_list; prefix = $prefix }
}

$monthlyRows = New-Object System.Collections.Generic.List[object]
$quarterRows = New-Object System.Collections.Generic.List[object]

Get-ChildItem -Path $sectionsDir -Filter "*.txt" | ForEach-Object {
  $file = $_
  $name = [System.IO.Path]::GetFileNameWithoutExtension($file.Name)
  if ($name -notmatch '^(\d{4})_(.+)__((?:1\.1|1\.2|1\.3))$') { return }
  $year = $matches[1]
  $region = $matches[2]
  $section = $matches[3]

  $raw = Get-Content -Path $file.FullName -Raw -Encoding UTF8
  $text = Clean-Text $raw
  $lines = $text -split "`n" | ForEach-Object { $_.Trim() } | Where-Object { $_ -ne '' }

  $currentCity = ""
  $buffer = ""

  foreach ($line in $lines) {
    if ($line -match '^(г\.|г\s|город\s|п\.|пос\.|с\.)' -and $line.Length -lt 80) {
      $currentCity = $line
      continue
    }
    if ($line -match '^(ВСЕГО|Итого)') {
      $buffer = ""
      continue
    }

    $buffer = ($buffer + " " + $line).Trim()

    if ($section -eq '1.2') {
      $parsed = Extract-Numbers $buffer 5
      if ($null -ne $parsed) {
        $nums = $parsed.numbers
        $prefix = $buffer.Substring(0, $parsed.index).Trim()
        $prefix = $prefix -replace '^\d+\s+', ''

        $pnzData = Extract-Pnz $prefix
        $pnz_list = $pnzData.pnz
        $prefix = $pnzData.prefix

        $param = $prefix -replace '^(\d+\s+)+', ''
        $param = $param.Trim()

        if ($param -ne '' -and -not (Is-SkipParam $param)) {
          $quarterRows.Add([PSCustomObject]@{
            year = $year
            region = $region
            section = $section
            city = $currentCity
            parameter = $param
            pnz_list = $pnz_list
            q1 = $nums[0]
            q2 = $nums[1]
            q3 = $nums[2]
            q4 = $nums[3]
            total = $nums[4]
            source = $file.Name
          }) | Out-Null
        }
        $buffer = ""
      }
      continue
    }

    $parsed = Extract-Numbers $buffer 13
    if ($null -ne $parsed) {
      $nums = $parsed.numbers
      $prefix = $buffer.Substring(0, $parsed.index).Trim()
      $prefix = $prefix -replace '^\d+\s+', ''

      $pnzData = Extract-Pnz $prefix
      $pnz_list = $pnzData.pnz
      $prefix = $pnzData.prefix

      $param = $prefix -replace '^(\d+\s+)+', ''
      $param = $param.Trim()

      if ($param -ne '' -and -not (Is-SkipParam $param)) {
        $monthlyRows.Add([PSCustomObject]@{
          year = $year
          region = $region
          section = $section
          city = $currentCity
          parameter = $param
          pnz_list = $pnz_list
          m01 = $nums[0]
          m02 = $nums[1]
          m03 = $nums[2]
          m04 = $nums[3]
          m05 = $nums[4]
          m06 = $nums[5]
          m07 = $nums[6]
          m08 = $nums[7]
          m09 = $nums[8]
          m10 = $nums[9]
          m11 = $nums[10]
          m12 = $nums[11]
          total = $nums[12]
          source = $file.Name
        }) | Out-Null
      }

      $buffer = ""
    }
  }
}

$monthlyRows | Export-Csv -Path $outMonthly -NoTypeInformation -Encoding UTF8
$quarterRows | Export-Csv -Path $outQuarterly -NoTypeInformation -Encoding UTF8

"OK: $outMonthly, $outQuarterly"
