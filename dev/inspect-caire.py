"""Inspect the public CAIRE frontend request routes with TLS verification."""
import re
import ssl
import urllib.parse
import urllib.request

base = "https://caire.emov.gob.ec/"
context = ssl.create_default_context(cafile="inst/cacert/caire-globalsign.pem")


def read(url):
    with urllib.request.urlopen(url, context=context, timeout=25) as response:
        return response.read().decode("utf-8")


page = read(urllib.parse.urljoin(base, "datosMete"))
scripts = re.findall(r'<script[^>]+src=["\x27]([^"\x27]+)', page)
pending = [urllib.parse.urljoin(base, url) for url in scripts if "/assets/index-" in url]
seen = set()
while pending and len(seen) < 15:
    url = pending.pop(0)
    if url in seen:
        continue
    seen.add(url)
    source = read(url)
    print("SOURCE", url)
    for match in re.finditer("consulta|descargaDatos|RAD_GLOBAL", source):
        print(source[max(0, match.start() - 180):match.end() + 280])
    imports = re.findall(r'["\x27]([^"\x27]+[.]js)["\x27]', source)
    for name in imports:
        if any(word in name.lower() for word in ("mete", "automatica", "datos")):
            parent = base if name.startswith("assets/") else url
            pending.append(urllib.parse.urljoin(parent, name))
