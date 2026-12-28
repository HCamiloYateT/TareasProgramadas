# Ejecuciones · journal de crond

Abra la segunda opción del menú para leer los últimos 30 días solicitados por el lector instalado. Cada fila es un evento. Los conteos del diagnóstico del 28 de diciembre de 2026 pertenecen a otro corte y no se incorporan a la aplicación.

## Operación

El proceso Shiny y la sesión deben superar la autorización existente. Solo se invoca `/usr/bin/sudo -n /usr/local/sbin/racafe-cron/logs`, sin argumentos de usuario. El proceso R de callr comprueba rutas y permisos y limita la lectura a 60 segundos. stdout y stderr tienen archivos distintos en un directorio temporal privado que se elimina al terminar la función. No se consultan archivos de log individuales, syslog ni sesiones de loginctl.

Actualizar en la cabecera o en Ejecuciones solicita un nuevo corte. Cada sesión conserva su propio resultado protegido en memoria. Se omiten solicitudes simultáneas de la misma sesión. Al regresar a la vista se reutiliza el corte durante 60 segundos, configurables con `options(racafe.cron.ttl = 60)`. No hay sondeo continuo del journal. Un fallo conserva el corte anterior, su fecha y el aviso Desactualizado. Sin ningún corte válido, los indicadores quedan sin datos. Una lectura válida de cero líneas sí produce conteos cero.

Las fechas se muestran en Bogotá. Hoy y los rangos personalizados incluyen el día final y excluyen la medianoche siguiente. Las ventanas móviles de 24 horas, 7 y 30 días terminan en el instante de consulta. Las cajas se calculan antes de seleccionar el indicador. Vuelva a pulsar la caja para desactivarla. Las barras de distribución permiten seleccionar el tipo. Limpiar restablece todos los filtros. La gráfica agrupa por hora hasta 48 horas y por día para periodos mayores. Los intervalos vacíos dentro de la evidencia representan cero eventos observados. No acreditan continuidad del journal.

## Reglas de interpretación

- Se interpreta NDJSON como texto. Se rechazan líneas mal formadas, sin cursor o sin marca temporal válida. Se conserva la primera aparición de cada cursor y se cuentan duplicados. Si todas las líneas son inválidas se informa un error. Los mensajes ausentes o binarios conservan sus metadatos y cuentan como eventos sin texto.
- TIMESTAMP_RAW conserva los microsegundos. FECHA_HORA usa POSIXct. El orden inicial es descendente, con cursor para desempatar. PID proviene de SYSLOG_PID y después de _PID. El propietario se busca en el mensaje, nunca se infiere de _UID. UID de auditoría y sesión son identificadores técnicos.
- La categoría principal sigue esta prioridad descendente. CMDEND, CMD, bloqueo de autorización, límite de sesiones, contraseña vencida, error PAM, error de configuración, recarga y otro evento. Las palabras dentro del comando no alteran la categoría. Los indicadores cuentan eventos disjuntos. La severidad es la etiqueta de PRIORITY entre 0 y 7, independiente de la criticidad del negocio.
- Se compara el usuario y la huella SHA-256 del comando completo en UTF-8, retirando únicamente espacios exteriores. Se mantienen comillas, parámetros y redirecciones. Un candidato único aporta asociación exacta con la configuración actual. Varios producen asociación ambigua. Sin comando, identidad o catálogo se conserva el evento sin asociación. No se infiere una asociación probable por similitud. Para actualizar ambas fuentes, actualice primero Inicio y luego Ejecuciones.
- Se agrupan registros con el mismo host, arranque, PID, sesión de auditoría y usuario cuando la separación entre vecinos es como máximo de cinco segundos. Los registros aislados o sin esas claves no reciben grupo. El detalle puede incluir eventos relacionados del corte completo. Los grupos son orientativos. No se calculan éxitos, duraciones, códigos de salida ni procesos activos.
- El contenido del journal nunca se ejecuta. Los mensajes con indicios de secretos y las invocaciones complejas se sustituyen por texto protegido antes de pasar a Shiny. La redacción es conservadora y no garantiza detectar secretos sin identificar en texto libre. Trate los resultados como información interna. El modal escapa el texto. Excel incluye todas las filas seleccionadas y metadatos del corte. Se neutralizan prefijos de fórmula y se separan textos largos en columnas consecutivas.

## Archivos y verificación

En APP/misc/datos, 01_cron comparte las validaciones de rutas y entrega al catálogo de sesión identificadores, descripciones protegidas y huellas. 04_eventos y 05_journal implementan interpretación y lectura. APP/misc/modules/ejecuciones contiene cálculos, gráficas, lectura asíncrona, UI y servidor. APP/global.R declara dependencias. APP/server.R, sidebar.R y body.R conectan menú, actualización y descarga. Los archivos del módulo Inicio permanecen intactos.

Desde la raíz, con las dependencias del README instaladas, ejecute

```sh
R --vanilla -s -f tests/inventario.R
R --vanilla -s -f tests/ejecuciones.R
R --vanilla -s -f tests/interfaz_ejecuciones.R
```

Se probaron el parser, los filtros, la protección de texto, la asociación, los límites de fechas, la caché y la conservación del último corte. Se probó en Chromium con datos sintéticos, Shiny, componentes corporativos y el archivo TablaVancouver.R aislado de racafeModulos. El entorno de prueba no incluye todas las dependencias de ese paquete. No se validaron la marca gráfica remota ni las cuentas reales en Cloud.

En RStudio de OEAPP ejecute `source("utils/verificar_logs.R")` con cada cuenta autorizada. El diagnóstico solo muestra agregados. Confirme especialmente hcyate, los permisos del proceso real de Shiny y la disponibilidad de callr. Para conciliar, compare los indicadores y el Excel de una misma consulta. Lecturas distintas pueden cambiar por retención y nuevos eventos.
