# Cierre de F2-A1 · Cualificación tecnológica del constructor

**14 de diciembre de 2026 · PASS ratificado dentro del alcance experimental.**

## Identidad y aceptación

- Base productiva: `feature/regression`, `cad18253b6a90b21b27cfc1c8418786bf93cf94f`.
- Candidato aislado: saraF2A1 0.0.2, JMO SHA-256 `0fc88700210fc1c04f13f5642fdf97e122db645faa3395948e08f19448efa068`.
- Entorno acreditado: Linux, jamovi 2.7.30.0.
- F2-A1.4-AUD: aceptación focal PASS, 17/18 escenarios; P15 pendiente.
- F2-A1.5: P15 PASS técnico; ratificación del mantenedor el 14 de diciembre.
- P01–P18: **18/18 PASS**; B-05 resuelta. No implica aceptación T01–T56.

P15 conserva 36 filas y pasa de ocho a siete columnas físicas. X (ID 2)
desaparece; las siete columnas restantes mantienen descriptores y datos.
Las 22 filas de especificación y opciones protobuf permanecen idénticas.
El análisis pasa de COMPLETE a ERROR nativo por ausencia de X; sus
salidas estructurales quedan invalidadas. No se ensaya aquí la recreación
homónima de A-02.

## Alcance y transferencia

El piloto acredita el transporte String de selectores dinámicos, opciones
Array/Group tipadas, IDs estables, edición secuencial con vista y confirmación,
rechazos focales, cancelación, persistencia y recálculo. No es un motor de
ajuste estadístico ni una aprobación de la API productiva definitiva.
El agente auxiliar queda congelado; B-04 no bloquea el producto.

| Incidencia | Estado y destino |
|---|---|
| A-02 | Alta, abierta; criterio obligatorio F2-B para identidad física y homónimos. |
| D-01 | Abierta; API, persistencia y garantías de edición F2-B. |
| D-02 | Abierta; vigencia de vistas y confirmación F2-B. |
| D-04 | Abierta; protección de recursos F2-C/D/E. |
| E-01/E-02 | Abiertas; mensajes EN/ES/CA en F6 y verificación F8. |
| B-05 | Resuelta mediante P15. |
| B-04 | Infraestructura auxiliar abierta y congelada. |

Conservar las 115 decisiones D11–D125, T01–T56, A6, D18 y los controles
F1-B/F1-C. Hay 54/56 referencias preparatorias estructurales, matemáticas
o parciales; T38/T45 requieren completar referencias. No anticipar
aceptación productiva. F2-B.1 requiere autorización específica.

## Expedientes externos y trazabilidad

Bajo `saRa_GUI_Validation` en Dropbox: F2-A1.4-AUD-20261214,
F2-A1.5-20261214 y F2-A1.5-ratificacion-20261214. Los originales permanecen
fuera del checkout. Manifiesto de cierre: 20/20 verificados. Ratificación:
2/2 verificados, vinculada al manifiesto del cierre.

- SHA-256 del manifiesto de cierre: `2c1b7408b4a1d9ba643115a82f69c91ff0b52592f7e3e59fb903685bd8142111`.
- SHA-256 de RATIFICACION.md: `e4c7795e2942307e80ae7cac1972f318025c3682af51a784674bd15bb373b215`.
- SHA-256 del manifiesto de ratificación: `951385d9e110ec72513ae0f453179fdcfd5f7565697b5a3f7aa4a8a09a96c106`.

[Contrato F2](F2_BUILDER_CONTRACT_1.1.0.md) ·
[Decisiones](DECISIONS_1.1.0.md) · [Validación](VALIDATION_1.1.0.md).
