param([Parameter(Mandatory)][int]$RProcessId)

$ErrorActionPreference = 'Stop'
if (-not [Environment]::Is64BitProcess) { throw 'Module inspection requires x64 PowerShell' }
$process = Get-Process -Id $RProcessId
$modules = @(Get-Process -Id $RProcessId -Module)
if ($modules.Count -eq 0) { throw 'No modules observed in the executing R process' }
$executable = $process.MainModule.FileName
if ([string]::IsNullOrWhiteSpace($executable)) { throw 'Executing R image path unavailable' }

function Read-ModuleIdentity($path) {
    if ([string]::IsNullOrWhiteSpace($path)) { throw 'Loaded module has no file path' }
    $file = Get-Item -LiteralPath $path
    [ordered]@{
        path = $file.FullName
        sha256 = (Get-FileHash -LiteralPath $file.FullName -Algorithm SHA256).Hash.ToLowerInvariant()
        file_version = [string]$file.VersionInfo.FileVersion
    }
}

$roles = [ordered]@{ executable = Read-ModuleIdentity $executable }
foreach ($name in @('R.dll', 'Rblas.dll', 'Rlapack.dll', 'lapack.dll')) {
    $found = @($modules | Where-Object { $_.ModuleName -ieq $name })
    if ($found.Count -ne 1) { throw "Expected exactly one loaded $name, observed $($found.Count)" }
    $roles[$name.ToLowerInvariant()] = Read-ModuleIdentity $found[0].FileName
}
$additional = @($modules | Where-Object {
    $_.ModuleName -notin @('Rblas.dll','Rlapack.dll','lapack.dll') -and
    $_.ModuleName -match '(?i)blas|lapack|mkl|blis|flexiblas|atlas|libgomp|libiomp|vcomp|libomp|winpthread|libgfortran'
} | Sort-Object FileName | ForEach-Object { Read-ModuleIdentity $_.FileName })

[ordered]@{
    pid = $process.Id
    roles = $roles
    additional_numerical_modules = $additional
    loaded_paths = @($modules | Select-Object -ExpandProperty FileName | Sort-Object -Unique)
} | ConvertTo-Json -Depth 6 -Compress
