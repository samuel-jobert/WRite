param(
  [Parameter(Mandatory = $true)][string]$Document,
  [Parameter(Mandatory = $true)][string]$Output,
  [Parameter(Mandatory = $true)][string]$Prefix
)

$ErrorActionPreference = 'Stop'
$word = $null
$doc = $null
try {
  $word = New-Object -ComObject Word.Application
  $word.Visible = $false
  $word.DisplayAlerts = 0
  $word.AutomationSecurity = 3
  $doc = $word.Documents.Open($Document, $false, $true, $false, '', '', $true)
  $doc.Repaginate()
  $lines = foreach ($shape in $doc.Shapes) {
    if ($shape.Name.StartsWith($Prefix)) {
      '{0}|{1}' -f $shape.Name, $shape.Anchor.Information(3)
    }
  }
  [System.IO.File]::WriteAllLines($Output, [string[]]$lines)
} finally {
  if ($doc) {
    $doc.Close(0)
    [void][Runtime.InteropServices.Marshal]::ReleaseComObject($doc)
  }
  if ($word) {
    $word.Quit()
    [void][Runtime.InteropServices.Marshal]::ReleaseComObject($word)
  }
}
