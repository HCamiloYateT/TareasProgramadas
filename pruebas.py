"""Consulta local por defecto. Use --simular para el laboratorio."""
import argparse
import sys
import json
import os
import secrets
import socket
import subprocess
import time
from pathlib import Path

os.chdir(Path(__file__).resolve().parent)
parser = argparse.ArgumentParser(description=__doc__)
parser.add_argument('--simular', action='store_true', help='Ejecutar el laboratorio con cron simulado')
if not parser.parse_args().simular:
    os.execvp('R', ['R', '--vanilla', '-e', 'shiny::runApp("APP", host="127.0.0.1", port=3838)'])
key = secrets.token_urlsafe(32)
env = dict(os.environ, TP_MODO='pruebas', TP_HOME=str(Path('estado').resolve()), TP_ZONA='America/Bogota')
env.pop('TP_USUARIOS', None)
env.pop('TP_CLAVES', None)
# Reservar el puerto antes de pasar una clave al cliente.
with socket.socket() as sock:
    sock.bind(('127.0.0.1', 8765))
api = subprocess.Popen([sys.executable, 'servicio/api.py'],
                       env=dict(env, TP_USUARIOS=json.dumps({'LOCAL': ['admin', key]})))
try:
    time.sleep(1)
    if api.poll() is not None:
        raise RuntimeError('No arrancó la API')
    subprocess.run(['R', '--vanilla', '-e', 'shiny::runApp("APP", host="127.0.0.1", port=3838)'],
                   env=dict(env, TP_LOCAL='1', TP_CLAVES=json.dumps({'LOCAL': key})), check=True)
finally:
    api.terminate()
    api.wait()
