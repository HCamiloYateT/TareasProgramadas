# Cron de OEAPP

[Etapas 05 a 08](docs/operacion.md) · Auditoría, históricos, solicitudes y simulación de notificaciones.

[Calendario](docs/calendario.md) proyecta el inventario. [Procesos activos](docs/procesos-activos.md) consulta el lector autorizado y requiere el paquete R callr.

Aplicación Shiny de solo lectura para RHEL 8. Inicio consulta inventory. [Ejecuciones](docs/ejecuciones.md) consulta el journal de crond mediante logs y reutiliza el catálogo de Inicio. El módulo no usa API, MySQL, simulaciones ni el crontab local como alternativa. Los archivos de laboratorio de versiones anteriores en servicio y pruebas.py no forman parte del arranque. No los despliegue.

## Verificación desde RStudio en OEAPP

Abra la raíz del proyecto en la sesión Linux de cada operador. Con digest instalado, ejecute

```r
source("utils/verificar_inventory.R")
source("utils/verificar_logs.R")
```

La comprobación valida la cuenta efectiva, rutas y respuesta. Imprime solo servidor, cuenta y conteos. Se reportaron permisos para ambas cuentas y lectura de logs desde htamara. Falta confirmar la lectura desde hcyate y validar el proceso Shiny en OEAPP. Que hcyate no tenga crontab propio no implica falta de acceso al inventario.

En Inicio la llamada es exactamente `/usr/bin/sudo -n /usr/local/sbin/racafe-cron/inventory` sin argumentos adicionales. Tiempo máximo de 20 segundos. El proceso debe ejecutarse como htamara o hcyate. La identidad autenticada de Shiny también debe estar autorizada. Únicamente en una sesión interactiva de RStudio por loopback sin identidad Shiny se toma la cuenta Linux. No publique esa sesión detrás de un proxy. Proteja el acceso del servidor y no ejecute la app como root.

Se comprueban propietario y grupo root, permisos sin escritura para otros ni grupo y ausencia de enlaces en las rutas privilegiadas. Cualquier salida por stderr, error de sudo, encabezado duplicado o listado periódico incompleto bloquea la consulta y descarta la vista anterior. El formato de inventory no incluye suma de verificación ni marcador final. Un corte tras la última cabecera y sus entradas de directorio o una sección omitida silenciosamente pueden ser indetectables. TI debe verificar ACL, contenido del ejecutable y sudoers en el host. La aplicación no modifica permisos.

## Instalación y arranque

En R con acceso de lectura a los repositorios corporativos instale los paquetes vigentes. Se requieren TablaVancouverUI y TablaVancouverServer de racafeModulos y racafeTableVancouver de racafeShiny.

```r
install.packages(c("remotes", "shiny", "bs4Dash", "reactable", "stringr", "later", "digest", "writexl", "gt", "callr", "jsonlite", "plotly"))
repo <- "HCamiloYateT/Libreria-Racafe"
for (paquete in c("racafeCore", "racafeGraph", "racafeShiny", "racafeForms")) {
  remotes::install_github(repo, subdir = paquete, upgrade = "never")
}
remotes::install_github("HCamiloYateT/racafe", upgrade = "never")
remotes::install_github("HCamiloYateT/racafeModulos", upgrade = "never")
shiny::runApp("APP", host = "127.0.0.1")
```

## Uso

Inicio consulta el servidor al abrir y al pulsar Actualizar. Los selectores vacíos incluyen todos los registros. Los indicadores se calculan sobre los filtros y la búsqueda. Pulse uno para limitar la tabla o vuelva a pulsarlo para quitar la selección. Usuarios cuenta propietarios o ejecutores distintos conocidos. Sistema agrupa todas las fuentes ajenas a los crontabs personales. Detalle muestra la ficha. Excel descarga las filas filtradas de todas las páginas con los campos protegidos. Trate el libro como información interna.

El parser conserva el comando original solo durante el procesamiento en memoria. Se muestran las invocaciones simples reconocidas y se ocultan comandos complejos, argumentos y posibles secretos. No se guardan líneas crudas en disco. Las descripciones y etiquetas se consideran metadatos y se filtran por indicios de secretos. No introduzca secretos en estos campos.

El ID usa archivo e ID de cronR o, para tareas manuales, expresión y comando. Las entradas idénticas reciben sufijos por orden. Cambiar una regla manual puede cambiar su ID. La validez es sintáctica, no verifica cuentas, rutas, permisos de ejecución ni resultados. Las estimaciones tienen resolución de minuto, respetan CRON_TZ y se presentan en Bogotá. Las fechas de reinicio, tareas deshabilitadas, Anacron y listados periódicos quedan sin estimación. Los archivos de directorio tienen posiciones relativas al listado. Se excluyen enlaces y directorios. El ejecutable no informa la cuenta efectiva de run-parts.

## Pruebas

Desde la raíz ejecute `R --vanilla -s -f tests/inventario.R`. Las pruebas usan texto sintético y no invocan sudo ni ejecutan las tareas. Consulte [hallazgos reportados](docs/hallazgos.md) antes de diseñar la auditoría.
