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

# Compare the portal's two captured read-only routes with small, recent queries.
import concurrent.futures
import datetime
import json
from zoneinfo import ZoneInfo

start = int(datetime.datetime(2026, 12, 13, 12, tzinfo=ZoneInfo('America/Guayaquil')).timestamp() * 1000)
station = dict(id=1, direccion=None, altura=None, latitud=-2.897, longitud=-79.003,
               nombre='Centro Histórico', nombreVisual=None)
parameters = {
    'PM25': [dict(id=7, acronimo='PM25')],
    'meteo': [dict(id=i, acronimo=name) for i, name in [
        (13, 'RAD_GLOBAL'), (14, 'PRECIPITACION'),
        (15, 'VELOCIDAD_VIENTO'), (16, 'DIRECCION_VIENTO')]],
}


def probe(task):
    route, group = task
    body = dict(estaciones=[station], parametros=parameters[group], tipoPromedio=2,
                fechaInicio=start, fechaFin=start + 3600000 - 1)
    request = urllib.request.Request(
        urllib.parse.urljoin(base, 'datos/datos/' + route),
        data=json.dumps(body).encode('utf-8'),
        headers={'Content-Type': 'application/json', 'Accept': 'application/json'},
        method='POST',
    )
    try:
        with urllib.request.urlopen(request, context=context, timeout=25) as response:
            payload = json.load(response)
            rows = payload.get('datos', [])
            return dict(route=route, group=group, status=response.status, rows=len(rows),
                        units=sorted({row['unidad'] for row in rows}))
    except Exception as error:
        return dict(route=route, group=group, error=str(error))


tasks = [(route, group) for route in ('consulta', 'descargaDatos') for group in parameters]
with concurrent.futures.ThreadPoolExecutor(max_workers=2) as pool:
    for result in pool.map(probe, tasks):
        print('PROBE', json.dumps(result))
