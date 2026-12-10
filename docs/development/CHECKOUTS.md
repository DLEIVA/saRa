# Checkouts independientes y evidencias

GitHub (`DLEIVA/saRa`) es la fuente del código y de los SHA publicados.
Linux usa `~/Software/saRa-dev-linux`; Windows usa una copia Git propia
fuera de cualquier carpeta sincronizada, por ejemplo
`%USERPROFILE%\Software\saRa-dev-windows` bajo la cuenta de validación.
Dropbox conserva artefactos, entradas verificadas y evidencias. El
checkout original en Dropbox se conserva como copia histórica con sus
cambios locales. Las tareas nuevas usan los checkouts independientes.

## Inicio o reanudación

El checkout Linux existente se creó desde `82992c9`. Para crear Windows
por primera vez, desde PowerShell con las credenciales ya configuradas:

```powershell
$destino = Join-Path $env:USERPROFILE 'Software\saRa-dev-windows'
git clone --branch task/9-final-audit git@github.com:DLEIVA/saRa.git $destino
Set-Location $destino
git status --porcelain=v1 -b
git rev-parse HEAD '@{upstream}'
git ls-remote --exit-code origin refs/heads/task/9-final-audit
```

En ambos sistemas, antes de editar o validar, comparar el SHA completo
de HEAD, el seguimiento y la referencia remota con el checkpoint
autorizado. Confirmar la rama y un árbol limpio. Si corresponde avanzar,
hacer fetch y avance rápido con autorización previa. Ante cambios locales
o divergencia, detenerse y conservar el trabajo. Mantener `feature/regression`
y las ramas de publicación con sus propios alcances.

## Trabajo y traspaso entre plataformas

1. **Código.** Las modificaciones autorizadas se publican en GitHub. El
   otro sistema recibe código mediante Git y coteja el mismo SHA. Las
   exportaciones de compilación parten de un commit explícito y usan
   temporales fuera de Dropbox. Registrar por separado candidato,
   automatizador, entorno y commit de release.
2. **Evidencias.** Cada corrida escribe en una carpeta nueva bajo
   `saRa_GUI_Validation`, con resumen por unidad, identidad de entrada,
   nombres relativos, logs, capturas, JMO, OMV y SHA-256. Mantener los
   originales y diagnósticos; guardar copias con sufijos de tramo. No
   sincronizar directorios de trabajo, dependencias, perfiles ni `.git`.
3. **Recepción.** Esperar disponibilidad local o copiar desde Dropbox a
   una carpeta nueva de evidencia. Cotejar el manifiesto antes de abrir o
   usar un artefacto. Para reanudar, verificar identidad, runtime, SHA y
   artefactos PASS. Usar otra carpeta si cambió una entrada.
4. **Aceptación.** El mantenedor comunica un resumen PASS/FAIL/PENDING
   con referencias a Dropbox. Codex registra el handoff en GitHub.
   Mantener separadas aceptación manual, revisión independiente y
   autorización de integración o publicación. Los perfiles de jamovi de
   uso habitual se preservan.

[Ejecución Linux](VALIDATION.md) · [Ejecución Windows](WINDOWS_AUTOMATIZADOR.md) ·
[Cierre y release](CIERRE_9D_9E_Y_RELEASE_1.0.1.md)
