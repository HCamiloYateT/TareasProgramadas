import time
from motor import CAT, actual, bloqueo, conectar, json, ahora, subprocess, sys


def ejecutar(k, origen, limite=300):
    db = conectar()
    with bloqueo():
        tarea = json.loads(actual(db)['datos']).get(k)
        activo = db.execute("SELECT 1 FROM corridas WHERE tarea=? AND estado='En curso'", (k,)).fetchone()
        estado = 'En curso' if tarea and tarea['activa'] and not activo else 'Omitida'
        i = db.execute('INSERT INTO corridas(tarea,inicio,origen,estado) VALUES(?,?,?,?)',
                       (k, ahora(), origen, estado)).lastrowid
        db.commit()
    if estado == 'Omitida':
        return 1
    t = time.monotonic()
    codigo = None
    try:
        p = subprocess.Popen(CAT[tarea['programa']], stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
        db.execute('UPDATE corridas SET pid=? WHERE id=?', (p.pid, i))
        db.commit()
        try:
            codigo = p.wait(timeout=limite)
            estado = 'Éxito' if codigo == 0 else 'Señal' if codigo < 0 else 'Error'
        except subprocess.TimeoutExpired:
            p.kill()
            codigo = p.wait()
            estado = 'Tiempo agotado'
    except OSError:
        estado = 'No iniciada'
    db.execute('UPDATE corridas SET estado=?, segundos=?, codigo=? WHERE id=?',
               (estado, round(time.monotonic()-t, 3), codigo, i))
    db.commit()
    return int(estado != 'Éxito')


if __name__ == '__main__':
    sys.exit(ejecutar(*sys.argv[1:]))
