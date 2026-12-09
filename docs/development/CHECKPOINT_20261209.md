# Checkpoint 2026-12-09 - Fase 9D

## Identidad

Candidato funcional: 8fd469fa75c75227f9406da2c5e6077bf6fdbcb8
Automatizador Linux: 91bc0837bbc312cc19f48c09b2e560662beda88f

## Resultados

- Linux: 66/66 unidades automatizadas PASS.
- Linux: 31/31 comprobaciones manuales PASS.
- Windows: 31/31 comprobaciones manuales JMO nativo PASS.
- Windows: 33/33 paquetes cargados correctamente.
- Windows: 16 DLL propias y 0 bibliotecas Linux.
- Windows: 22/22 OMV originales verificados.
- Windows: 7 OMV nativos generados y registrados mediante SHA-256.

## Incidencia F9-03

Detectada incompatibilidad de lmom al utilizar el JMO Linux
en Windows. Resuelta mediante compilacion nativa Windows,
sin modificaciones del codigo fuente funcional.

## Artefactos

JMO Linux SHA256:
af08210d5dadd80e9f83f42555447bc7bf4be23dbe3ca8230abb7d50c1053cd8

JMO Windows SHA256:
36a2db5028cedd1fdacb48a8751baa1e51bbdd047532d4a341dcef6f0b786248

## Entorno Windows

- jamovi ZIP 2.7.41.
- R integrado 4.5.0 UCRT.
- jmvcore integrado 2.7.35.
- R externo 4.5.2.
- Rtools45.
- jmvtools 28.17.

## Pendientes

1. Verificar los siete OMV nativos en Linux.
2. Contrastar resultados numericos entre plataformas.
3. Recalcular y guardar copias de retorno.
4. Verificar el retorno final a Windows.
5. Formalizar aceptacion de incidencias historicas.
6. Preparar automatizador permanente Windows.
7. Cerrar fase 9E.
8. Ejecutar fase 10 y preparar publicacion 1.0.1.

## Consumo Codex

Cuota consumida durante la sesion: 0.
Creditos adicionales consumidos: 0.

Estado: fase 9D avanzada, pendiente de intercambio bidireccional.
NO autoriza todavia la publicacion.
