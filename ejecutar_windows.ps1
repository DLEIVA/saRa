#Requires -Version 5.1
[CmdletBinding()]
param(
    [Parameter(Mandatory)][ValidatePattern('^[0-9a-f]{40}$')][string]$Commit,
    [Parameter(Mandatory)][string]$JamoviZip,
    [Parameter(Mandatory)][string]$JmoDependencias,
    [Parameter(Mandatory)][string]$Salida,
    [string]$Rscript = '',
    [string]$Rtools = '',
    [string]$Python = 'python',
    [switch]$Validar9D,
    [string]$Entradas = '',
    [string]$InventarioRetorno = '',
    [string]$CuentaValidacion = ''
)
$ErrorActionPreference = 'Stop'
if ([Environment]::OSVersion.Platform -ne [PlatformID]::Win32NT) {
    throw 'Este ejecutor requiere Windows.'
}
$arguments = @(
    (Join-Path $PSScriptRoot 'scripts/9/windows/ejecutar.py'),
    '--commit', $Commit, '--jamovi-zip', $JamoviZip,
    '--jmo-dependencias', $JmoDependencias, '--salida', $Salida
)
if ($Rscript) { $arguments += @('--rscript', $Rscript) }
if ($Rtools) { $arguments += @('--rtools', $Rtools) }
if ($Validar9D) {
    if (!$Entradas -or !$InventarioRetorno -or !$CuentaValidacion) {
        throw 'Validar9D requiere Entradas, InventarioRetorno y CuentaValidacion.'
    }
    $arguments += @('--entradas', $Entradas, '--inventario-retorno', $InventarioRetorno,
                    '--cuenta-validacion', $CuentaValidacion)
}
& $Python -B @arguments
exit $LASTEXITCODE
