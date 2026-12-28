# Tareas programadas · Racafé

## Consultar el cron del servidor

Abra el proyecto en el servidor Linux que ejecuta las tareas. Desde la raíz ejecute en R

```r
shiny::runApp("APP")
```

Sin TP_CLAVES ni TP_API=1, la aplicación lee directamente las fuentes locales. No necesita Python ni la API para este modo. También puede iniciar con `python pruebas.py`. El simulador requiere ahora la opción explícita `--simular`.

- Inicio muestra servidor, cuenta efectiva de Linux, resultado de crontab -l e inventario. Use Actualizar para releer las fuentes. Compare con `id -un` y `crontab -l` bajo esa misma cuenta. Si el servidor indicado no es OEAPP, está consultando otro equipo.
- El inventario conserva las líneas convencionales y contrasta los bloques administrados con cronR::cron_ls. Incluye /etc/crontab, archivos de /etc/cron.d y scripts periódicos. Los scripts detectados no acreditan que estén habilitados. Calendario local muestra las reglas y zonas originales. Las próximas fechas calculadas requieren el servicio.
- En el entorno del proceso Shiny se puede definir `TP_CUENTAS=analitica,reportes` antes de iniciar. Cada cuenta adicional se consulta con crontab -u si Linux lo permite. Revise Configuración para detectar accesos denegados. No ejecute Shiny como root ni le asigne sudo. Para cuentas restringidas coordine una fuente autorizada con TI.
- Proteja el acceso a la aplicación con la autenticación corporativa. En lectura directa todos los visitantes autorizados de la aplicación ven el mismo inventario. No se exponen comandos completos. Si se configura TP_API=1 o TP_CLAVES se exige el servicio y no se cambia a acceso local ante fallos de autenticación.

La aplicación sigue la distribución de CRM_Nacional. APP contiene global.R, server.R y ui.R. APP/misc se carga con racafeCore en orden config, compartido, datos, modules y ui. Los recursos gráficos corresponden a Compartido. El servicio opcional y las pruebas permanecen separados en la raíz.

## Laboratorio de gestión

Prototipo Linux para una cuenta compartida de cron. Basado en APP de PlantillaBs4Dash. El laboratorio nunca instala reglas en el cron del sistema. Allí la programación es una simulación y solo la acción Ejecutar lanza procesos. El catálogo incluye Comprobar y ProbarError, que devuelven 0 y 1 respectivamente.

## Instalación de laboratorio

Use un usuario sin privilegios, R 4.1 o posterior y Python 3.11 o posterior, en una ruta absoluta sin espacios. Se requieren acceso a los repositorios privados y salida a los recursos de Compartido. Desde la raíz instale en R los paquetes de la plantilla y del servicio.


```r
install.packages(c("remotes", "gitcreds", "shiny", "bs4Dash", "reactable", "stringr", "later", "cronR", "jsonlite", "httr2"))
gitcreds::gitcreds_set() # token de GitHub con permiso repo, para los paquetes privados

repo <- "HCamiloYateT/Libreria-Racafe"
remotes::install_github(repo, subdir = "racafeCore", dependencies = NA, upgrade = "never")
remotes::install_github(repo, subdir = "racafeGraph", dependencies = NA, upgrade = "never")
remotes::install_github(repo, subdir = "racafeShiny", dependencies = NA, upgrade = "never")
remotes::install_github(repo, subdir = "racafeForms", dependencies = NA, upgrade = "never")
remotes::install_github("HCamiloYateT/racafe", dependencies = NA, upgrade = "never")
remotes::install_github("HCamiloYateT/racafeModulos", dependencies = NA, upgrade = "never")
```

En la consola Linux, con R en PATH, ejecute

```sh
python3 -m venv ../venv-tareas
. ../venv-tareas/bin/activate
python -m pip install -r requirements.txt
R --vanilla -s -f tests/inventario.R
python -m unittest discover -s tests -v
python pruebas.py --simular
```

Abra http://127.0.0.1:3838 en el mismo equipo. El lanzador genera una clave efímera para LOCAL, inicia la API en 127.0.0.1:8765 y termina ambos procesos al salir. Use un entorno de desarrollo individual y no publique estos puertos. La carpeta estado conserva el laboratorio entre sesiones.

## Recorrido de verificación

1. En Administración elija Crear. Use ID ventas, nombre Ventas diarias, equipo Analítica, programa Comprobar y horario `0 7 * * 1-5`. Indique el motivo, revise y confirme.
2. Compruebe la versión en el encabezado y las cinco próximas fechas en Calendario. Los tiempos se muestran en Bogotá. El engranaje filtra por tarea. El botón de descarga exporta el inventario filtrado.
3. Seleccione Ejecutar y ventas. Confirme y actualice para ver el resultado en Ejecuciones. Cambie el programa a ProbarError y repita para comprobar Errores y Alertas.
4. Pause y habilite la tarea. En Respaldos revise la configuración completa de cada versión. Restaurar genera una nueva versión que reemplaza todo el conjunto administrado. La versión 0 deja el conjunto vacío.
5. Compare actor, motivo y resultado en Auditoría. Ante una diferencia externa detenga las ediciones y concilie la tabla con TI. No reintente una ejecución cuya respuesta se perdió sin revisar el historial.

## Arquitectura y acceso

Shiny usa la identidad de sesión y selecciona una clave del lado servidor. La API Python independiente valida la clave y el rol. SQLite conserva las versiones, la auditoría y los resultados en UTC. Estos componentes permiten ensayar sin MySQL. Cronie sigue siendo el único programador en el modo dedicado. El ejecutor funciona con Shiny cerrado.

La API recibe POST / con Authorization Bearer y JSON con usuario y accion. Consultar devuelve v, estado, modo, rol, catálogo y las colecciones de las vistas. Las modificaciones requieren v y motivo. Crear y Editar reciben id, nombre, equipo, regla y programa. Pausar, Habilitar y Ejecutar usan id. Restaurar usa version. La respuesta es una consulta actualizada o un objeto con error. Verifique siempre ese campo.

| Rol | Consulta global | Ejecutar | Cambiar y restaurar |
|---|---|---|---|
| lector | Sí | No | No |
| operador | Sí | Sí | No |
| admin | Sí | Sí | Sí |

La API lee TP_USUARIOS con formato JSON `{"ana":["lector","CLAVE_A_REEMPLAZAR"]}` y Shiny lee TP_CLAVES con formato `{"ana":"CLAVE_A_REEMPLAZAR"}`. Inyecte secretos diferentes por persona fuera del repositorio. No use LOCAL ni TP_LOCAL en sesiones corporativas. El grupo del encabezado es informativo. No hay aislamiento entre equipos dentro de una cuenta.

## Diagnóstico y operación

Para diagnóstico autorizado inicie `python servicio/api.py` con TP_MODO=lectura, TP_HOME en un directorio privado distinto al laboratorio y TP_ZONA con la zona IANA del cron. Inicie Shiny por separado bajo autenticación corporativa. El lector consulta crontab -l de su propia cuenta, /etc/crontab y cron.d. Configuración muestra la disponibilidad del resto de fuentes, timers y datos de crond. Las entradas externas se identifican por fuente y línea sin exponer comandos. No infiera ausencia de tareas a partir de permisos insuficientes.

El modo dedicado queda reservado a una cuenta de ensayo exclusiva, nunca root. Requiere TP_MODO=dedicado y una tabla previamente inicializada por TI con una única línea `# TareasProgramadas v1` y salto final. Nunca inicialice encima de tareas existentes. Use rutas protegidas, código y catálogo no modificables por el usuario web, TP_HOME absoluto y zona del daemon verificada. cronR::cron_add en dry_run genera la propuesta y cronR::cron_load instala la tabla completa. Se compara el original antes de instalar y se vuelve a leer después. La exclusión entre instancias no bloquea editores externos. No compartir escritura. El respaldo original usa lectura directa porque cron_save normaliza el contenido.

Las tablas se crean en servicio/motor.py. versiones guarda número, configuración JSON indexada por tarea y texto cron. eventos registra fecha, actor, acción, motivo y resultado. corridas guarda tarea, inicio, origen, PID, estado, duración y código. La relación lógica es el ID de tarea. Respalde TP_HOME con la API y los ejecutores detenidos, proteja la copia y verifique la restauración en aislamiento. Si falla la reversión o hay una interrupción entre cron y SQLite, compare el cron real con versiones antes de recuperar. No hay reconciliación automática tras caídas.

## Cobertura y pendientes para TI

Las pruebas sintéticas cubren inventario, año bisiesto, rechazo de credenciales y permisos, conflictos, ciclo de versiones, reversión, éxito, error y tiempo límite. Se validó sintaxis R y el puente cronR. Quedan por probar la interfaz completa, Cronie real y la conciliación en OEAPP. No se ha inspeccionado el servidor.

- Confirmar cuentas, horarios, scripts autorizados, propietarios, roles por área y aprobación por segunda persona. El catálogo real debe definirse en servidor. No aceptar comandos del navegador.
- Validar el servicio HTTP en infraestructura endurecida, proteger secretos, fijar dependencias y recursos remotos, aplicar retención y auditoría externa. La API local actual es de laboratorio.
- Incorporar recolector de logs y latidos, detección de ejecuciones perdidas, verificación de PID tras reinicios y deduplicación manual. Un registro en curso puede quedar obsoleto y bloquear futuras ejecuciones. Los indicadores se limitan al historial devuelto. No se capturan stdout ni stderr.
- Completar notificaciones externas, métricas históricas y gráficas, calendario de otras fuentes, pruebas de carga y recuperación ante fallos. Las alertas actuales provienen del historial y de diferencias de configuración.
