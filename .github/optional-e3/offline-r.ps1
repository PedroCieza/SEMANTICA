function Invoke-E3OfflineR {
  param(
    [string] $EntryPoint = 'dispatch.py',
    [Parameter(Mandatory)] [string[]] $Arguments
  )
  $python = (Get-Command python.exe).Source
  $bindingJson = & $python -I -B .github/optional-e3/dispatch.py r-executables
  if ($LASTEXITCODE -ne 0) { throw 'R executable binding verification failed' }
  $binding = $bindingJson | ConvertFrom-Json
  $programs = @(@($python) + @(Get-ChildItem -LiteralPath $binding.home -Recurse -File -Filter '*.exe' |
    Select-Object -ExpandProperty FullName) | Sort-Object -Unique)
  foreach ($entry in $binding.executables.PSObject.Properties) {
    if ($entry.Value.path -notin $programs) { throw "Verified executable outside firewall scope: $($entry.Value.path)" }
  }
  $group = 'SEMANTICA-optional-E3-' + $env:GITHUB_RUN_ID
  try {
    if (Get-NetFirewallProfile -PolicyStore ActiveStore | Where-Object { [string]$_.Enabled -ne 'True' }) {
      throw 'Windows Firewall is disabled'
    }
    foreach ($exe in $programs) {
      New-NetFirewallRule -PolicyStore PersistentStore -DisplayName $group -Group $group -Direction Outbound -Action Block -Profile Any -Program $exe | Out-Null
    }
    $active = @(Get-NetFirewallRule -PolicyStore ActiveStore -Group $group |
      Where-Object { $_.Enabled -eq 'True' -and $_.Action -eq 'Block' })
    if ($active.Count -ne $programs.Count) { throw 'Outbound program blocks are not active' }
    & $python -I -B (Join-Path '.github/optional-e3' $EntryPoint) @Arguments
    if ($LASTEXITCODE -ne 0) { throw "E3 worker boundary refused: $EntryPoint $($Arguments[0])" }
  } finally {
    Get-NetFirewallRule -PolicyStore PersistentStore -Group $group -ErrorAction SilentlyContinue |
      Remove-NetFirewallRule
  }
}
