"""Inicia exclusivamente el laboratorio local con credenciales efímeras."""
import json
import os
import secrets
import socket
import subprocess
import time
from pathlib import Path

os.chdir(Path(__file__).resolve().parent)
key = secrets.token_urlsafe(32)
env = dict(os.environ, TP_MODO='pruebas', TP_HOME=str(Path('estado').resolve()), TP_ZONA='America/Bogota')
env.pop('TP_USUARIOS', None)
env.pop('TP_CLAVES', None)
# Reservar el puerto antes de pasar una clave al cliente.
with socket.socket() as sock:
    sock.bind(('127.0.0.1', 8765))
api = subprocess.Popen(['python', 'servicio/api.py'],
                       env=dict(env, TP_USUARIOS=json.dumps({'LOCAL': ['admin', key]})))
try:
    time.sleep(1)
    if api.poll() is not None:
        raise RuntimeError('No arrancó la API')
    subprocess.run(['R', '--vanilla', '-e', 'shiny::runApp(".", host="127.0.0.1", port=3838)'],
                   env=dict(env, TP_LOCAL='1', TP_CLAVES=json.dumps({'LOCAL': key})), check=True)
finally:
    api.terminate()
    api.wait()
