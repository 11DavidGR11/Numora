# Construye «Guia rapida Numora.html» a partir de plantilla.html:
# cambia {{logo}}, {{fecha}} y {{<captura>}} por las imágenes en data URI (todo en un fichero).
# Uso: python build.py   (las capturas en img/*.webp, hechas con shot.mjs y conv.mjs; ver LEEME.md)
# Escribe «Numora/manuales/Guia rapida Numora.html», la que se comparte con la app.
import base64, pathlib, re

here = pathlib.Path(__file__).resolve().parent
app = here.parent.parent.parent / "Numora"
LOGO = app / "www" / "logo-64.png"   # si no existe, se usa www/logo.svg
FECHA = "octubre de 2026"         # la de las capturas
html = (here / "plantilla.html").read_text(encoding="utf-8")

def uri(path, mime):
    return f"data:{mime};base64," + base64.b64encode(path.read_bytes()).decode("ascii")

if LOGO.exists():
    logo = uri(LOGO, "image/png")
else:
    logo = uri(app / "www" / "logo.svg", "image/svg+xml")
    print(f"Aviso: no está {LOGO.name}; uso logo.svg")
html = html.replace("{{logo}}", logo)
html = html.replace("{{fecha}}", FECHA)
for key in sorted(set(re.findall(r"\{\{([0-9]{2}_[a-z_]+)\}\}", html))):
    img = here / "img" / f"{key}.webp"
    assert img.exists(), f"falta la captura {img.name}"
    html = html.replace("{{" + key + "}}", uri(img, "image/webp"))

left = re.findall(r"\{\{[^}]+\}\}", html)
assert not left, left
(app / "manuales" / "Guia rapida Numora.html").write_text(html, encoding="utf-8", newline="\n")
print(len(html.encode("utf-8")), "bytes")
