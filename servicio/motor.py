import fcntl
import getpass
import json
import os
import re
import sqlite3
import subprocess
import sys
from contextlib import contextmanager
from datetime import datetime, timezone
from pathlib import Path

from inventario import BOG, diagnostico, leer, proximas

ROOT = Path(__file__).resolve().parent
HOME = Path(os.getenv('TP_HOME', ROOT.parent / 'estado')).resolve()
MODO = os.getenv('TP_MODO', 'pruebas')
ZONA = os.getenv('TP_ZONA', 'America/Bogota')
BASE = '# TareasProgramadas v1\n'
CAT = {'Comprobar': ['/usr/bin/true'], 'ProbarError': ['/usr/bin/false']}


def ahora():
    return datetime.now(timezone.utc).isoformat()


def local(t):
    return datetime.fromisoformat(t).astimezone(BOG).strftime('%d/%m/%Y %H:%M:%S')


def validar(ok, mensaje):
    if not ok:
        raise ValueError(mensaje)


def conectar():
    os.umask(0o077)
    HOME.mkdir(mode=0o700, parents=True, exist_ok=True)
    db = sqlite3.connect(HOME / 'datos.sqlite', timeout=10)
    db.row_factory = sqlite3.Row
    db.executescript("""
    CREATE TABLE IF NOT EXISTS versiones(v INTEGER PRIMARY KEY, datos TEXT, cron TEXT);
    CREATE TABLE IF NOT EXISTS eventos(fecha TEXT, actor TEXT, accion TEXT, motivo TEXT, resultado TEXT);
    CREATE TABLE IF NOT EXISTS corridas(id INTEGER PRIMARY KEY, tarea TEXT, inicio TEXT, origen TEXT,
      pid INTEGER, estado TEXT, segundos REAL, codigo INTEGER);
    """)
    db.execute('INSERT OR IGNORE INTO versiones VALUES(0,?,?)', ('{}', BASE))
    db.commit()
    return db


@contextmanager
def bloqueo():
    with (HOME / 'lock').open('a') as f:
        fcntl.flock(f, fcntl.LOCK_EX)
        yield


def actual(db):
    return db.execute('SELECT * FROM versiones ORDER BY v DESC LIMIT 1').fetchone()


def leer_cron():
    if MODO == 'pruebas':
        f = HOME / 'simulado'
        return f.read_text() if f.exists() else BASE
    return subprocess.check_output(['crontab', '-l'], timeout=10).decode()


def instalar(texto):
    f = HOME / 'candidato'
    f.write_text(texto)
    if MODO == 'pruebas':
        f.replace(HOME / 'simulado')
    else:
        validar(MODO == 'dedicado' and os.geteuid() != 0, 'Escritura bloqueada')
        puente('instalar', f)
    validar(leer_cron() == texto, 'No coincide la lectura posterior')


def puente(*args):
    subprocess.run(['R', '--vanilla', '-s', '-f', ROOT / 'cron.R', '--args', *args],
                   check=True, timeout=30, stdout=subprocess.DEVNULL)


def generar(datos):
    filas = []
    for k, d in sorted(datos.items()):
        cmd = f'TP_HOME={HOME} {sys.executable} {ROOT}/ejecutar.py {k} cron'
        validar(re.fullmatch('[a-zA-Z0-9_./= -]+', cmd), 'Ruta incompatible')
        filas.append(dict(d, id=k, comando=cmd))
    entrada, salida = HOME / 'entrada.json', HOME / 'salida'
    entrada.write_text(json.dumps(filas))
    salida.unlink(missing_ok=True)
    puente('generar', entrada, salida)
    return salida.read_text()


def evento(db, actor, op, motivo, resultado):
    db.execute('INSERT INTO eventos VALUES(?,?,?,?,?)', (ahora(), actor, op, motivo, resultado))
    db.commit()


def cambiar(db, actor, rol, q):
    op = q['accion']
    k = q.get('id', '')
    motivo = q.get('motivo', '').strip()
    with bloqueo():
        try:
            validar(rol == 'admin' or (rol == 'operador' and op == 'Ejecutar'), 'Sin permiso')
            validar(MODO in ('pruebas', 'dedicado'), 'Solo lectura')
            validar(4 <= len(motivo) <= 200, 'Indique el motivo (4 a 200 caracteres)')
            v = actual(db)
            validar(q['v'] == v['v'] and leer_cron() == v['cron'], 'Conflicto. Actualice y revise el cron')
            datos = json.loads(v['datos'])
            if op == 'Restaurar':
                fila = db.execute('SELECT datos FROM versiones WHERE v=?', (q['version'],)).fetchone()
                validar(fila, 'Versión inexistente')
                datos = json.loads(fila[0])
                k = str(q['version'])
            else:
                validar(re.fullmatch('[a-z][a-z0-9_]{2,39}', k), 'ID inválido')
                validar((k in datos) == (op != 'Crear'), 'ID duplicado o inexistente')
                if op in ('Crear', 'Editar'):
                    regla = ' '.join(q['regla'].lower().split())
                    validar(len(regla) <= 100 and re.fullmatch('[0-9*,/ -]+|@reboot', regla), 'Regla inválida')
                    proximas(regla, ZONA)
                    validar(q['programa'] in CAT, 'Fuera del catálogo')
                    for campo in ('equipo', 'nombre'):
                        validar(re.fullmatch(r'[\w .-]{1,55}', q[campo]) and q[campo].strip(), 'Texto inválido')
                    datos[k] = dict(nombre=q['nombre'], equipo=q['equipo'], programa=q['programa'],
                                    regla=regla, activa=datos.get(k, {}).get('activa', True))
                elif op in ('Pausar', 'Habilitar'):
                    datos[k]['activa'] = op == 'Habilitar'
                elif op == 'Ejecutar':
                    validar(datos[k]['activa'], 'Tarea pausada')
                    subprocess.Popen([sys.executable, ROOT / 'ejecutar.py', k, 'manual'], start_new_session=True)
                    evento(db, actor, op+' '+k, motivo, 'Solicitada')
                    return
                else:
                    raise ValueError('Acción desconocida')
            nuevo = generar(datos)
            validar(leer_cron() == v['cron'], 'Cambio externo durante la edición')
            evento(db, actor, op+' '+k, motivo, 'Inicio v'+str(v['v']))
            try:
                instalar(nuevo)
                db.execute('INSERT INTO versiones VALUES(?,?,?)', (v['v']+1, json.dumps(datos), nuevo))
                db.execute('INSERT INTO eventos VALUES(?,?,?,?,?)',
                           (ahora(), actor, op+' '+k, motivo, 'Verificada v'+str(v['v']+1)))
                db.commit()
            except Exception:
                db.rollback()
                if leer_cron() == nuevo:
                    instalar(v['cron'])
                raise
        except Exception as e:
            evento(db, actor, str(op)[:30], motivo[:200], 'Rechazada o fallida: '+type(e).__name__)
            raise
