import hmac
import traceback
from http.server import BaseHTTPRequestHandler, HTTPServer
from motor import *


def consultar(db, rol):
    v = actual(db)
    tareas, calendario, fuentes = [], [], []
    cuenta = getpass.getuser()
    if MODO != 'pruebas':
        fuentes, tareas = diagnostico(ZONA)
    try:
        cron = leer_cron()
        estado = 'Verificado' if cron == v['cron'] else 'Diferencia externa'
        if cron != v['cron']:
            tareas.extend(leer(cron, 'crontab', cuenta, ZONA))
    except (OSError, subprocess.SubprocessError):
        estado = 'Sin lectura'
    for fila in tareas:
        if fila['Proxima'] != 'Sin datos':
            calendario.extend(dict(Tarea=fila['Tarea'], Fecha=f, Equipo='Sin asignar')
                              for f in proximas(fila['Horario'], fila['Zona']))
    for k, d in json.loads(v['datos']).items():
        fechas = proximas(d['regla'], ZONA) if d['activa'] else []
        tareas.append(dict(Tarea=k, Cuenta=cuenta, Horario=d['regla'], Zona=ZONA,
                           Estado='Activa' if d['activa'] else 'Pausada', Proxima=next(iter(fechas), '—'),
                           Equipo=d['equipo'], Nombre=d['nombre'], Programa=d['programa']))
        calendario.extend(dict(Tarea=k, Fecha=f, Equipo=d['equipo']) for f in fechas)
    calendario.sort(key=lambda f: datetime.strptime(f['Fecha'], '%d/%m/%Y %H:%M:%S')
                    if f['Fecha'] != 'Al reiniciar' else datetime.max)
    historial = [dict(Registro=r['id'], Tarea=r['tarea'], Inicio=local(r['inicio']), Origen=r['origen'],
                      PID=r['pid'], Estado=r['estado'], Segundos=r['segundos'], Codigo=r['codigo'])
                 for r in db.execute('SELECT * FROM corridas ORDER BY id DESC LIMIT 500')]
    auditoria = [dict(Fecha=local(r[0]), Usuario=r[1], Accion=r[2], Motivo=r[3], Resultado=r[4])
                 for r in db.execute('SELECT * FROM eventos ORDER BY rowid DESC LIMIT 500')]
    versiones = [dict(Version=r[0], Configuracion=r[1]) for r in
                 db.execute('SELECT v,datos FROM versiones ORDER BY v DESC LIMIT 50')]
    rendimiento = [dict(Tarea=r[0], Finalizadas=r[1], Exitos=r[2], Promedio=r[3], Maximo=r[4]) for r in
                   db.execute("""SELECT tarea,count(*),sum(estado='Éxito'),round(avg(segundos),3),max(segundos)
                                 FROM corridas WHERE segundos IS NOT NULL GROUP BY tarea""")]
    activos = [r for r in historial if r['Estado']=='En curso']
    errores = [r for r in historial if r['Estado'] not in ('Éxito', 'En curso')]
    alertas = [dict(Tarea=r['Tarea'], Aviso=r['Estado'], Fecha=r['Inicio']) for r in errores]
    if estado != 'Verificado':
        alertas.insert(0, dict(Tarea='Crontab', Aviso=estado, Fecha=local(ahora())))
    return dict(v=v['v'], modo=MODO, rol=rol, estado=estado, fecha=local(ahora()), catalogo=list(CAT),
                Tareas=tareas, Calendario=calendario, Ejecuciones=historial, Procesos=activos, Errores=errores,
                Rendimiento=rendimiento, Auditoria=auditoria, Alertas=alertas, Respaldos=versiones,
                Configuracion=[dict(Fuente='Crontab de '+cuenta, Resultado=estado)] + fuentes)


class API(BaseHTTPRequestHandler):
    def do_POST(self):
        try:
            n = int(self.headers.get('Content-Length', 0))
            validar(self.path == '/' and 0 < n <= 4096, 'Solicitud inválida')
            q = json.loads(self.rfile.read(n))
            actor = q['usuario']
            rol, llave = usuarios.get(actor, ('', ''))
            validar(llave and hmac.compare_digest('Bearer '+llave, self.headers.get('Authorization', '')),
                    'Acceso denegado')
            db = conectar()
            try:
                if q['accion'] != 'Consultar':
                    cambiar(db, actor, rol, q)
                respuesta = consultar(db, rol)
            finally:
                db.close()
        except ValueError as e:
            respuesta = dict(error=str(e))
        except Exception:
            traceback.print_exc()
            respuesta = dict(error='Operación no confirmada. Revise auditoría y estado antes de reintentar.')
        self.send_response(200)
        self.send_header('Content-Type', 'application/json')
        self.end_headers()
        self.wfile.write(json.dumps(respuesta).encode())


if __name__ == '__main__':
    validar(os.geteuid() != 0, 'Inicie el servicio sin privilegios root')
    usuarios = json.loads(os.environ.pop('TP_USUARIOS'))
    validar(MODO in ('pruebas', 'lectura', 'dedicado'), 'Modo inválido')
    validar(MODO == 'pruebas' or 'LOCAL' not in usuarios, 'Desactive la identidad de prueba')
    HTTPServer(('127.0.0.1', 8765), API).serve_forever()
