# Cualificación local de saRa 1.0.1

Cada SHA tiene su expediente en Dropbox. Conservar los intentos fallidos y
usar temporales nuevos para reintentar. Reutilizar un build terminado tras
cotejar SHA fuente, runtime, caché y manifiesto. Los comandos no instalan saRa.

## Linux

Desde el checkout en el commit de preparación. Se extrae la caché del
JMO Linux de 9A salvo que se exporte la ruta absoluta de la caché como `dependency_cache`.

```bash
set -euo pipefail
export PYTHONDONTWRITEBYTECODE=1
sha=$(git rev-parse HEAD)
test "$(git log -1 --format=%s)" = 'Prepare saRa 1.0.1 for native JMO qualification'
b="$HOME/Dropbox/saRa_GUI_Validation"
out="$b/10-1.0.1-$sha"
mkdir -p "$out"
git archive --format=zip --output="$out/source.zip" "$sha"
printf '%s\n' "$sha" > "$out/COMMIT"
(cd "$out" && sha256sum source.zip COMMIT > SOURCE_SHA256SUMS)
export audit_dir
audit_dir=$(mktemp -d "$HOME/.cache/sara-10.XXXXXX")
if [[ -z "${dependency_cache:-}" ]]; then
    seed="$b/9-local-r4/Windows/01_Modulo_Linux/saRa.jmo"
    printf '%s  %s\n' af08210d5dadd80e9f83f42555447bc7bf4be23dbe3ca8230abb7d50c1053cd8 "$seed" | sha256sum -c -
    unzip -q "$seed" 'saRa/R/*' -x 'saRa/R/saRa/*' -d "$audit_dir/seed"
    dependency_cache="$audit_dir/cache"
    mkdir "$dependency_cache"
    mv "$audit_dir/seed/saRa/R" "$dependency_cache/R4.5.0-x64-linux"
fi
export dependency_cache
test -f "$dependency_cache/R4.5.0-x64-linux/lmom/DESCRIPTION"
linux=$(mktemp -d "$out/Linux.XXXXXX")
(cd "$dependency_cache" && find . -type f -print0 | sort -z | xargs -0 sha256sum) > "$linux/cache.sha256"
flatpak info org.jamovi.jamovi > "$linux/flatpak.txt"
Rscript --vanilla -e 'cat(R.version.string, as.character(packageVersion("jmvtools")), sep="\n")' > "$linux/compiler.txt"
unzip -p "$b/evidencia-5D.3.zip" build-candidate.sh |
  sed -e "s/git archive 02520b6 /git archive $sha /" \
      -e "s/02520b6de0b5f7c490092a00f492523ba244c396/$sha/" \
      -e 's/saRa_1\.0\.0\.jmo/saRa_1.0.1.jmo/' > "$linux/build.sh"
bash "$linux/build.sh" > "$linux/build.log" 2>&1
git archive "$sha" R | tar -xf - -C "$audit_dir"
diff -qr "$audit_dir/R" "$audit_dir/source/R" > "$linux/generated.diff"
cp "$audit_dir/source/saRa_1.0.1.jmo" "$linux/saRa_1.0.1_linux-x64.jmo"
unzip -p "$linux/saRa_1.0.1_linux-x64.jmo" saRa/jamovi.yaml > "$linux/jamovi.yaml"
rg -qx 'version: 1\.0\.1' "$linux/jamovi.yaml"
rg -qx "build-hash: $sha" "$linux/jamovi.yaml"
(cd "$linux" && sha256sum saRa_1.0.1_linux-x64.jmo > SHA256SUMS && sha256sum -c SHA256SUMS)
```

## Windows x64

Usar PowerShell con R 4.5 UCRT, jmvtools, Node y Rtools45 de 9D.
Ajustar rutas iniciales. El ZIP de fuentes lo deja el paso Linux.
Se invoca directamente el compilador nativo.

```powershell
$ErrorActionPreference = 'Stop'
$env:PYTHONDONTWRITEBYTECODE = '1'
$b = 'D:\Dropbox\saRa_GUI_Validation'
$zip = 'C:\SaRa\jamovi-2.7.41-win64.zip'
$release = Join-Path $b ('10-1.0.1-' + (Read-Host 'SHA completo del commit 1.0.1'))
foreach ($line in Get-Content (Join-Path $release 'SOURCE_SHA256SUMS')) {
    $expected, $name = $line -split '  ', 2
    if ((Get-FileHash (Join-Path $release $name)).Hash -ne $expected) { throw "Huella incorrecta $name" }
}
$sha = (Get-Content (Join-Path $release 'COMMIT') -Raw).Trim()
if ($sha -notmatch '^[a-f0-9]{40}$' -or (Split-Path $release -Leaf) -ne "10-1.0.1-$sha") { throw 'SHA inválido' }
$cache = Join-Path $b '9-local-r4\Windows\01_Modulo_Windows\saRa_1.0.0_win-x64.jmo'
if ((Get-FileHash $cache).Hash -ne '36a2db5028cedd1fdacb48a8751baa1e51bbdd047532d4a341dcef6f0b786248') { throw 'Caché incorrecta' }
$id = [guid]::NewGuid().ToString()
$w = (New-Item -ItemType Directory (Join-Path $env:LOCALAPPDATA "sara-10-$id")).FullName
$out = (New-Item -ItemType Directory (Join-Path $release "Windows.$id")).FullName
$source = Join-Path $w 'source'
$runtime = Join-Path $w 'runtime'
Expand-Archive (Join-Path $release 'source.zip') $source
Expand-Archive $zip $runtime
$bin = @(Get-ChildItem $runtime -Filter jamovi.exe -Recurse | Where-Object { $_.Directory.Name -eq 'bin' })
if ($bin.Count -ne 1) { throw 'Se requiere un único jamovi.exe' }
$jamovi = $bin[0].Directory.Parent.FullName
$embedded = @('bin\x64\Rscript.exe','bin\Rscript.exe','bin\x64\R.exe') |
    ForEach-Object { Join-Path "$jamovi\Frameworks\R" $_ } |
    Where-Object { Test-Path $_ } | Select-Object -First 1
if (!$embedded) { throw 'R integrado ausente' }
function Invoke-IntegratedR([string]$script, [string[]]$parameters) {
    if ((Split-Path $embedded -Leaf) -eq 'R.exe') {
        & $embedded --vanilla --slave -f $script --args @parameters
    } else {
        & $embedded --vanilla $script @parameters
    }
}
$probe = Join-Path $source 'scripts\9\windows\entorno.R'
$r = Invoke-IntegratedR $probe @('integrado')
if ($LASTEXITCODE -ne 0 -or $r -notmatch '^4\.5\.') { throw 'R integrado incompatible' }
$external, $jmvtools, $node, $compiler = & Rscript.exe --vanilla $probe compilador
if ($LASTEXITCODE -ne 0 -or $external -notmatch '^4\.5\.') { throw 'R externo incompatible' }
$env:RTOOLS45_HOME = 'C:\rtools45'
$gcc = @(Get-ChildItem "$env:RTOOLS45_HOME\*\bin\gcc.exe")
if ($gcc.Count -ne 1) { throw 'GCC de Rtools45 ausente o ambiguo' }
Copy-Item $cache (Join-Path $w 'cache.zip')
Expand-Archive (Join-Path $w 'cache.zip') (Join-Path $w 'cache')
$lib = Join-Path $source "build\R$r-x64-win64"
New-Item -ItemType Directory $lib -Force | Out-Null
Get-ChildItem "$w\cache\saRa\R" -Exclude saRa | Copy-Item -Destination $lib -Recurse
if (!(Test-Path "$lib\lmom\DESCRIPTION")) { throw 'Caché nativa incompleta' }
$versionFile = @("$jamovi\Resources\jamovi\version","$jamovi\Resources\version") |
    Where-Object { Test-Path $_ } | Select-Object -First 1
$version = (Get-Content $versionFile -Raw).Trim()
if ($version -notmatch '^\d+\.\d+\.\d+(\.\d+)?$') { throw 'Versión jamovi inválida' }
@("commit=$sha", "jamovi=$version", "R integrado=$r", "R externo=$external", "jmvtools=$jmvtools",
  "Node=$(& $node --version)", "GCC=$(& $gcc[0].FullName --version | Select-Object -First 1)") |
    Set-Content "$out\entorno.txt"
Get-FileHash $zip,$cache,$node,$compiler,$embedded | Format-List | Out-String |
    Set-Content "$out\entradas.txt"
$jmo = Join-Path $out 'saRa_1.0.1_win-x64.jmo'
$oldPath = $env:Path
$empty = (New-Item -ItemType Directory (Join-Path $w 'r-empty')).FullName
$env:R_LIBS = $env:R_LIBS_USER = $env:R_LIBS_SITE = $empty
Push-Location $source
try {
    $env:Path = "$($gcc[0].DirectoryName);$env:RTOOLS45_HOME\usr\bin;$oldPath"
    $arguments = @('--build','.','--home',$jamovi,'--jmo',$jmo,'--build-hash',$sha,
                   '--skip-deps','--skip-remotes','--assume-app-version',$version)
    & $node $compiler @arguments > "$out\compilacion.log"
    if ($LASTEXITCODE -ne 0 -or !(Test-Path $jmo)) { throw 'Build fallido' }
} finally {
    $env:Path = $oldPath
    Pop-Location
}
Copy-Item $jmo (Join-Path $w 'result.zip')
Expand-Archive (Join-Path $w 'result.zip') (Join-Path $w 'result')
$metadata = Get-Content "$w\result\saRa\jamovi.yaml"
if ($metadata -notcontains 'version: 1.0.1' -or $metadata -notcontains "build-hash: $sha") {
    throw 'Metadatos JMO incorrectos'
}
$metadata | Set-Content "$out\jamovi.yaml"
$module = "$w\result\saRa\R"
$env:Path = "$(Split-Path $embedded);$($bin[0].DirectoryName);$env:SystemRoot\System32;$env:SystemRoot"
Invoke-IntegratedR "$source\scripts\9\windows\auditar.R" @(
    $module, "$jamovi\Resources\modules\base\R", "$jamovi\Resources\modules\jmv\R",
    "$out\dependencias.csv") > "$out\dependencias.log"
$status = $LASTEXITCODE
$env:Path = $oldPath
if ($status -ne 0) { throw 'Falló la carga de dependencias' }
$rows = @(Import-Csv "$out\dependencias.csv")
if ($rows.Count -ne 33 -or @($rows | Where-Object status -ne PASS).Count) { throw 'Revisar el inventario de paquetes' }
"{0}  {1}" -f (Get-FileHash $jmo).Hash.ToLowerInvariant(), (Split-Path $jmo -Leaf) |
    Set-Content -Encoding ascii "$out\SHA256SUMS"
```

## Cotejo y aceptación manual

En una extracción temporal cotejar jamovi.yaml, jamovi-full.yaml,
R/saRa/DESCRIPTION y R/saRa/Meta/package.rds. Deben indicar 1.0.1 donde
corresponda y el manifiesto debe llevar el SHA del commit de preparación.
Comparar los catálogos ES/CA y los identificadores y valores de opciones
contra el JMO anterior nativo. Verificar DLL PE x64 y ausencia de .so o
.dylib en Windows, y bibliotecas ELF x86-64 y ausencia de DLL en Linux.
Registrar resultado y excepciones con el SHA de cada JMO.

En perfiles de prueba, instalar cada JMO nativo por Side-load y confirmar
que jamovi muestra 1.0.1. Abrir copias de un OMV integral con los doce
análisis y otro con filtros y pesos, guardados con 1.0.0. Verificar
selecciones, opciones, resultados y gráficos tras F9, guardar y reabrir.
Confirmar límites Wilcoxon y traducciones EN/ES/CA en análisis nuevos.
Registrar plataforma, versiones, huellas del JMO y OMV y PASS/FAIL.
