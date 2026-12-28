import os
import sys
import tempfile
import unittest
from unittest.mock import patch
from pathlib import Path
from datetime import datetime

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / 'servicio'))
import motor as m
from ejecutar import ejecutar
from api import consultar


class Pruebas(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        m.HOME = Path(tmp.name)
        m.MODO = 'pruebas'
        self.db = m.conectar()
        self.addCleanup(self.db.close)
        self.q = dict(accion='Crear', id='ventas', nombre='Ventas', equipo='BI', regla='0 2 * * 1-5',
                      motivo='Pruebas de equipo', programa='Comprobar', v=0)

    def cambio(self, rol='admin', **kw):
        m.cambiar(self.db, 'ana', rol, {**self.q, **kw})

    def test_versiones(self):
        self.cambio()
        primero = m.leer_cron()
        self.assertIn('## cronR job', primero)
        self.cambio(accion='Editar', regla='*/15 * * * *', v=1)
        self.cambio(accion='Pausar', v=2)
        self.assertEqual(m.leer_cron(), m.BASE)
        self.assertEqual(ejecutar('ventas', 'cron'), 1)
        self.cambio(accion='Habilitar', v=3)
        self.cambio(accion='Restaurar', v=4, version=1)
        self.assertEqual(m.leer_cron(), primero)
        self.assertEqual(len(consultar(self.db, 'admin')['Calendario']), 5)

    def test_conflictos(self):
        self.cambio()
        with self.assertRaises(ValueError):
            self.cambio(id='otro')
        m.instalar('externo')
        with self.assertRaises(ValueError):
            self.cambio(v=1, accion='Pausar')
        self.assertEqual(m.leer_cron(), 'externo')

    def test_rechazos(self):
        for q in [dict(rol='lector'), dict(rol='operador'), dict(programa='/bin/sh'),
                  dict(regla='99 5 * * *'), dict(id='a;ls'), dict(nombre='a\nb'), dict(motivo='')]:
            with self.assertRaises(ValueError):
                self.cambio(**q)
        self.assertEqual(m.actual(self.db)['v'], 0)

    def test_ejecuciones(self):
        self.cambio()
        self.assertEqual(ejecutar('ventas', 'cron'), 0)
        self.cambio(accion='Editar', v=1, programa='ProbarError')
        self.assertEqual(ejecutar('ventas', 'manual'), 1)
        with patch.dict(m.CAT, ProbarError=['/bin/sleep', '2']):
            ejecutar('ventas', 'manual', 0.01)
        d = consultar(self.db, 'lector')
        self.assertEqual([t['Estado'] for t in d['Ejecuciones']], ['Tiempo agotado', 'Error', 'Éxito'])

    def test_rollback(self):
        instalar = m.instalar
        def fallo(texto):
            instalar(texto)
            if texto != m.BASE:
                raise RuntimeError()
        with patch.object(m, 'instalar', fallo), self.assertRaises(RuntimeError):
            self.cambio()
        self.assertEqual(m.leer_cron(), m.BASE)
        self.assertEqual(m.actual(self.db)['v'], 0)

    def test_inventario(self):
        t = m.leer('# nota\nCRON_TZ=UTC\n@reboot ana secreto\n* * * * * ana cmd\n???', 'etc', None, m.ZONA)
        self.assertEqual(len(t), 3)
        self.assertNotIn('secreto', str(t))
        self.assertEqual(t[1]['Cuenta'], 'ana')
        self.assertEqual(t[2]['Proxima'], 'Sin datos')
        self.assertIn('29/02/2028', m.proximas('0 2 29 2 *', m.ZONA, datetime(2025,1,1,tzinfo=m.BOG))[0])

    def test_api(self):
        import api
        import threading
        import urllib.request
        api.usuarios = {'ana': ('admin', 'temporal')}
        with api.HTTPServer(('127.0.0.1', 0), api.API) as server:
            hilo = threading.Thread(target=server.serve_forever, daemon=True)
            hilo.start()
            def post(clave, **datos):
                req = urllib.request.Request('http://127.0.0.1:%d/' % server.server_port,
                    data=m.json.dumps(dict(usuario='ana', **datos)).encode(),
                    headers={'Authorization': 'Bearer '+clave})
                with urllib.request.urlopen(req, timeout=10) as res:
                    return m.json.load(res)
            try:
                self.assertIn('error', post('otra', **self.q))
                self.assertEqual(post('temporal', **self.q)['v'], 1)
                self.assertEqual(post('temporal', accion='Consultar')['Tareas'][0]['Nombre'], 'Ventas')
            finally:
                server.shutdown()
                hilo.join()
