import re
import subprocess
from pathlib import Path
from datetime import datetime
from zoneinfo import ZoneInfo

from croniter import croniter

BOG = ZoneInfo('America/Bogota')


def proximas(regla, zona, inicio=None):
    if regla == '@reboot':
        return ['Al reiniciar']
    if not re.fullmatch(r'@[a-z]+|[a-zA-Z0-9*/, -]+', regla):
        raise ValueError('Caracteres inválidos')
    if not regla.startswith('@') and len(regla.split()) != 5:
        raise ValueError('Se requieren cinco campos')
    it = croniter(regla, inicio or datetime.now(ZoneInfo(zona)))
    return [it.get_next(datetime).astimezone(BOG).strftime('%d/%m/%Y %H:%M:%S') for _ in range(5)]


def leer(texto, fuente, usuario, zona):
    filas = []
    for i, linea in enumerate(texto.splitlines(), 1):
        s = linea.strip()
        if not s or s.startswith('#'):
            continue
        if re.match(r'^\w+\s*=', s):
            if s.split('=')[0].strip() == 'CRON_TZ':
                zona = s.split('=', 1)[1].strip(' "\'')
            continue
        n = 1 if s.startswith('@') else 5
        partes = s.split()
        try:
            if len(partes) <= n + int(usuario is None):
                raise ValueError()
            regla = ' '.join(partes[:n])
            proxima = proximas(regla, zona)[0]
            cuenta = usuario or partes[n]
        except (ValueError, KeyError, OverflowError):
            regla, proxima, cuenta = 'Revisar sintaxis o zona', 'Sin datos', usuario or '?'
        filas.append(dict(Tarea=f'{fuente}:{i}', Cuenta=cuenta, Horario=regla, Zona=zona,
                          Estado='Externa', Proxima=proxima))
    return filas


def diagnostico(zona):
    fuentes, tareas = [], []
    for orden in ['systemctl is-active crond', 'systemctl is-enabled crond', 'rpm -q cronie',
                  'timedatectl show -p Timezone -p NTPSynchronized', 'uptime -s',
                  'systemctl list-timers --all --no-pager']:
        try:
            p = subprocess.run(orden.split(), capture_output=True, text=True, timeout=4)
            valor = p.stdout.strip() or 'Sin datos'
        except (OSError, subprocess.TimeoutExpired):
            valor = 'No disponible'
        fuentes.append(dict(Fuente=orden, Resultado=valor))
    for nombre in ['crontab', 'cron.d', 'anacrontab', 'cron.allow', 'cron.deny', 'cron.hourly',
                   'cron.daily', 'cron.weekly', 'cron.monthly', '/var/spool/cron']:
        ruta = Path('/etc') / nombre
        try:
            archivos = list(ruta.iterdir()) if ruta.is_dir() else [ruta]
            fuentes.append(dict(Fuente=str(ruta), Resultado=f'{len(archivos)} elementos detectados'))
            for archivo in archivos:
                if archivo.is_symlink() or not archivo.is_file():
                    continue
                if nombre in ('crontab', 'cron.d'):
                    tareas.extend(leer(archivo.read_text(), archivo.name, None, zona))
                else:
                    with archivo.open('rb'):
                        fuentes.append(dict(Fuente=str(archivo), Resultado='Legible, sin interpretar'))
        except (OSError, UnicodeError) as e:
            fuentes.append(dict(Fuente=str(ruta), Resultado=type(e).__name__))
    return fuentes, tareas
