"""Generate the phase 5 manual acceptance kit from verified archived materials."""
import argparse
import csv
import hashlib
from io import BytesIO
import json
from pathlib import Path
import re
import shutil
import textwrap
from zipfile import ZipFile

from PIL import Image, ImageDraw, ImageFont

COMMIT = "b2cc623448ab14a7256addb43ddb59c27601a5e0"
JMO_HASH = "44243e01ff858aec7d43f7ef9d5eb764c255d36e4f77ba0dc4ea01b0daf4f145"
GUI2_HASH = "c300271134eee67f9914e8402fc40dd32053feecf1caf19935622bb788128759"
ZIPS = {
    "5B": ("5B/evidencia-5B.3.zip", "a7c426368e73d4ee1ad81b20ffd4b45e274d08dd9742b7f2ebbc5ec61378883c"),
    "5C": ("5C/evidencia-5C.3.zip", "768b1503cf7a4ac3f61fd080973430ffd97666933579d01a0a81b0657f8fe193"),
    "5D": ("evidencia-5D.3.zip", "442e4a7ec170709aae95dad4cb2bf68b2e94be1ea84646a39742f993814aa830"),
    "5E": ("evidencia-5E.3.zip", "c23f6654d6edc7fa32beb486b46f915b7a1bd822af72d85913b6ccd22839e671"),
}
LANGUAGES = ("en", "es", "ca")
CAPTURE_BUILDS = {"5A": "35f5be7", "5B": "497e15d", "5C": "8818d5a",
                  "5D": "02520b6", "5E": "b2cc623"}
CHECKS = (
    ("5A", "Tablas bivariantes", "Abrir las dos tablas, retirar y reponer la columna. Activar esperadas en la nominal.",
     "Orden y nivel no observado conservados, siete pares en GUI-2. Esperadas sólo en la nominal.",
     "Cinco capturas difirieron en el suavizado de iconos; las tablas coincidieron."),
    ("5B", "Asociación ordinal", "Activar barras, heatmap y alluvial. Cambiar orientación. Cotejar la nota del estado constante.",
     "Ejes coherentes, índices y recuentos estables. La nota acompaña al índice indefinido correspondiente.",
     "Ocho capturas difirieron en el icono de búsqueda; coincidieron 18 gráficos completos."),
    ("5C", "Wilcoxon", "Con Before/After y descriptivos, activar IC de medianas y gráfico. Retirar y reponer el último par.",
     "Tabla y nota de empates recuperadas, y gráfico del par con medianas e intervalo.",
     "Los 57 pares de imágenes archivados coincidieron."),
    ("5D", "Distribuciones continuas", "Abrir el OMV guardado. Elegir t, introducir grados de libertad inválidos y restaurarlos.",
     "Rechazo localizado, retirada de resultados obsoletos y recuperación al restaurar un valor válido.",
     "Coincidieron 165 pares de imágenes. La condición histórica de media Normal NaN sigue registrada."),
    ("5E", "Datos categóricos y OMV", "Alternar modos de barras y Lollipop. Retirar y reponer una variable válida. Guardar y reabrir.",
     "Cinco gráficos por variable válida y ninguno para la vacía. Cambia sólo el tipo elegido; se conservan selección y modos.",
     "51 PNG completos de Pie difirieron también dentro del mismo build; hubo una diferencia fuera de resultados en el viewport ES."),
)


def digest(data):
    return hashlib.sha256(data).hexdigest()


def checked(path, expected):
    data = path.read_bytes()
    if digest(data) != expected:
        raise ValueError(f"SHA-256 inesperado: {path}")
    return data


def sources(block, lang):
    if block == "5A":
        return f"fixture-{lang}.omv", [f"candidate/{lang}-bivcat-both.png", f"candidate/{lang}-bivord-both.png"]
    prefix = f"{lang}/candidate/{lang}"
    if block == "5B":
        return f"{lang}/fixture-{lang}.omv", [
            f"{prefix}-bivord-constant-table-02.png", f"{prefix}-bivord-heatmap-xcols-render.png"]
    if block == "5C":
        return f"{lang}/fixture-{lang}.csv", [
            f"{prefix}-wilcoxT-listwise-table-01.png", f"{prefix}-wilcoxT-one-render.png"]
    if block == "5D":
        return f"{lang}-candidate/saved.omv", [f"{lang}-candidate/invalid.png", f"{lang}-candidate/repaired-01-render.png"]
    prefix = f"matrix/{lang}-default-candidate"
    return f"{prefix}/saved.omv", [f"{prefix}/saved-state.png", f"{prefix}/primary-01-render.png"]


class Page:
    def __init__(self, title, font):
        self.image = Image.new("RGB", (1240, 1754), "white")
        self.draw = ImageDraw.Draw(self.image)
        self.font = font
        self.draw.rectangle((0, 0, 1240, 170), fill="#102738")
        self.text((65, 33), "saRa | Aceptación manual de fase 5", 24, "#dbeef6")
        self.text((65, 76), title, 40, "white")

    def text(self, xy, text, size, color="#102738"):
        self.draw.text(xy, text, font=ImageFont.truetype(self.font, size), fill=color)

    def wrap(self, text, y, width=93, size=23):
        for line in textwrap.wrap(text, width):
            self.text((65, y), line, size)
            y += size + 8
        return y

    def picture(self, data, x, y, width, height):
        with Image.open(BytesIO(data)) as original:
            image = original.convert("RGBA")
            image.thumbnail((width, height), Image.Resampling.LANCZOS)
            self.image.paste(image, (x + (width-image.width)//2, y + (height-image.height)//2), image)

    def footer(self, number):
        self.draw.line((65, 1688, 1175, 1688), fill="#a5becb", width=2)
        self.text((65, 1700), "Candidato acumulado b2cc623 · revisión del mantenedor pendiente", 19)
        self.text((1130, 1700), str(number), 19)
        return self.image


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--evidencias", type=Path, required=True)
    parser.add_argument("--jmo", type=Path, required=True)
    parser.add_argument("--salida", type=Path, required=True)
    parser.add_argument("--fuente", default="/usr/share/fonts/truetype/noto/NotoSans-Regular.ttf")
    args = parser.parse_args()
    evidence, output = args.evidencias.resolve(), args.salida.resolve()
    module = checked(args.jmo, JMO_HASH)
    with ZipFile(BytesIO(module)) as archive:
        metadata = archive.read("saRa/jamovi.yaml").decode()
        if not re.search(rf"(?m)^build-hash:\s*{COMMIT}\s*$", metadata):
            raise ValueError("El buildHash del JMO no corresponde a b2cc623")
    output.mkdir()
    (output / "fixtures").mkdir()
    (output / "capturas").mkdir()
    (output / "saRa-b2cc623.jmo").write_bytes(module)
    shutil.copyfile(Path(__file__).with_name("lanzar.sh"), output / "lanzar.sh")
    manifest = json.loads(checked(evidence / "GUI-2/manifest.json", GUI2_HASH))
    gui2 = {item["file"]: item["sha256"] for item in manifest["files"]}
    pages, rows, provenance = [], [], []
    for block, title, action, expected, difference in CHECKS:
        page = Page(f"{block} · {title}", args.fuente)
        y = page.wrap(f"Interacción. {action}", 200)
        y = page.wrap(f"Resultado esperado. {expected}", y + 9)
        page.wrap(f"Capturas de {CAPTURE_BUILDS[block]}. {difference}", y + 9)
        source = None
        if block in ZIPS:
            name, sha = ZIPS[block]
            source = ZipFile(BytesIO(checked(evidence / name, sha)))
        try:
            for index, lang in enumerate(LANGUAGES):
                fixture, pictures = sources(block, lang)
                def read(relative):
                    if source is not None:
                        return source.read(relative)
                    return checked(evidence / "GUI-2" / relative, gui2[relative])
                dest = f"fixtures/{block}-{lang}{Path(fixture).suffix}"
                (output / dest).write_bytes(read(fixture))
                origin = ZIPS[block][0] if source else "GUI-2"
                provenance.append(f"{dest}\t{origin}\t{fixture}")
                top = 470 + index * 392
                page.text((65, top), lang.upper(), 26, "#136078")
                for i, relative in enumerate(pictures):
                    data = read(relative)
                    dest = f"capturas/{block}-{lang}-{i+1}.png"
                    (output / dest).write_bytes(data)
                    provenance.append(f"{dest}\t{origin}\t{relative}")
                    page.picture(data, 65+i*560, top+42, 540, 318)
                rows.append((f"{block}-V-{lang.upper()}", "Visual", lang.upper(), title))
        finally:
            if source:
                source.close()
        rows.append((f"{block}-M", "Interactiva", "Idioma de sesión", title))
        pages.append(page.footer(len(pages)+1))

    page = Page("Variación documentada de Pie", args.fuente)
    page.wrap("Cotejar categoría, color y legibilidad. Las diferencias de posición o rasterización se observan también al repetir el mismo build.", 205)
    name, sha = ZIPS["5E"]
    with ZipFile(BytesIO(checked(evidence / name, sha))) as archive:
        for i, theme in enumerate(("default", "spss")):
            y = 380+i*575
            page.text((65, y), "Tema predeterminado" if theme == "default" else "Tema SPSS", 28)
            for x, label, relative in (
                (65, "Referencia", f"en-{theme}-reference/primary-01-render.png"),
                (440, "Candidato", f"en-{theme}-candidate/primary-01-render.png"),
                (815, "Mapa de diferencias", f"diffs/en-{theme}-primary-01-render.png")):
                page.text((x, y+55), label, 22)
                data = archive.read("matrix/" + relative)
                file = f"capturas/Pie-{theme}-{relative.split('/')[0]}.png"
                (output / file).write_bytes(data)
                provenance.append(f"{file}\t{name}\tmatrix/{relative}")
                page.picture(data, x, y+105, 350, 380)
    pages.append(page.footer(len(pages)+1))

    sheet = Page("Hoja de evaluación · 20 comprobaciones", args.fuente)
    sheet.wrap("Versión jamovi __________   Idioma interactivo ______  Tema ______   Fecha __________", 205)
    sheet.wrap("Marcar una opción por fila y anotar el motivo de FAIL o NA. Candidato b2cc623.", 260)
    sheet.text((65, 335), "Comprobación", 22)
    sheet.text((570, 335), "PASS      FAIL       NA        Nota/evidencia", 22)
    for i, (identifier, kind, lang, title) in enumerate(rows):
        y = 377+i*59
        sheet.draw.line((65, y+45, 1175, y+45), fill="#dbe5e8")
        sheet.text((65, y), f"{identifier}   {title}", 21)
        for x in (587, 663, 738):
            sheet.draw.rectangle((x, y+5, x+19, y+24), outline="#102738", width=2)
    pages.append(sheet.footer(len(pages)+1))
    pages[0].save(output / "Dossier-aceptacion-5.pdf", save_all=True, append_images=pages[1:], resolution=150)
    with (output / "Evaluacion-20.csv").open("w", encoding="utf-8-sig", newline="") as stream:
        writer = csv.writer(stream)
        writer.writerow(("ID", "Tipo", "Idioma", "Bloque", "Resultado PASS/FAIL/NA", "Motivo o evidencia"))
        writer.writerows((*row, "", "") for row in rows)
    (output / "procedencia.tsv").write_text("archivo\torigen\tentrada\n" + "\n".join(provenance)+"\n")
    (output / "LEEME.txt").write_text(
        f"Candidato acumulado {COMMIT}\nJMO SHA-256 {JMO_HASH}\n\n"
        "Consultar el dossier y registrar 15 comprobaciones visuales y 5 interactivas.\n"
        "La selección EN/ES/CA del lanzador elige un fixture, no cambia el idioma de la aplicación.\n"
        "Cuando la instalación del candidato se haya autorizado y realizado, ejecutar desde esta carpeta:\n"
        "  bash lanzar.sh ES 5A /ruta/al/modulo/instalado/saRa\n"
        "Repetir para 5B–5E, usando el idioma de sesión. El lanzador verifica el JMO instalado\n"
        "y abre una copia temporal que puede guardarse sin alterar el fixture del paquete.\n"
        "En 5C, seleccionar explícitamente Wilcoxon y crear el par Before/After a partir del CSV.\n")
    files = sorted(path for path in output.rglob("*") if path.is_file())
    (output / "SHA256SUMS").write_text("".join(
        f"{digest(path.read_bytes())}  {path.relative_to(output).as_posix()}\n" for path in files))
    print(f"{output}: {len(pages)} páginas, {len(rows)} comprobaciones, {len(files)} archivos verificados")


if __name__ == "__main__":
    main()
