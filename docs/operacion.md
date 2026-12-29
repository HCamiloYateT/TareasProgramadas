# Operación de tareas programadas

Las etapas 01 a 04 están integradas en main. Las siguientes se entregan juntas para revisión. Ninguna requiere permisos nuevos de sudo.

| Etapa | Código y evidencia de laboratorio | Pendiente en OEAPP |
|---|---|---|
| 05 | [Auditoría](capturas/Hallazgos.png), catálogo A01–A18 y seguimiento de detecciones | Severidades, fuentes, exclusiones y gestión humana |
| 06 | [Históricos](capturas/Historico.png), muestras y métricas condicionales | Capacidad, frecuencia, retención y contrato de finalización |
| 07 | [Solicitudes](capturas/Solicitudes.png), revisión y bitácora | Identidad, roles, evidencia manual y revisión de seguridad |
| 08 | [Avisos](capturas/Avisos.png), cola y consumidor simulado | Política, destinatarios, proveedor y programación |

Las imágenes usan datos sintéticos. Desde la raíz ejecute `Rscript tests/operacion.R` con las dependencias de la aplicación. El ensayo solo escribe en un directorio temporal. Se prueban las transiciones, el bloqueo, el reemplazo y lectura posterior, cortes repetidos, discontinuidad, permisos, filtros, libros Excel y proveedor simulado.

## Arquitectura

Los módulos en APP/misc/modules/operacion usan los cortes de Inicio, Ejecuciones y Procesos ya obtenidos por la sesión. Abra esas vistas para obtener evidencia reciente. Los filtros no invocan sudo. El botón global actualiza el inventario. El archivo se relee al entrar y cada minuto. Sin archivo, la auditoría y los históricos se calculan sobre datos disponibles en memoria y la gestión queda deshabilitada. Los cortes de sesión no se guardan automáticamente.

Los archivos 09 a 12 de APP/misc/datos separan reglas, persistencia, flujo y avisos. Se admiten fechas POSIXct absolutas y se presentan en America/Bogota. Un hallazgo histórico sigue visible al perder su fuente. Las ocurrencias representan cortes distintos de detección. El detalle muestra la fecha del último corte conocido. La desaparición no cierra hallazgos. No hay anotaciones manuales habilitadas.

Configure en el arranque R las opciones racafe.inicios (10 por minuto), racafe.horas (24 de extensión entre eventos), racafe.sesiones (20 por cuenta), racafe.ps.umbrales y racafe.reglas (función que recibe y devuelve el catálogo conservando orden e identificadores). Los umbrales son provisionales. La agrupación PAM usa host, arranque, PID, usuario y hasta cinco segundos entre mensajes. Solo se proyectan inicios exactos de hoy. A05 permanece sin evaluación. A06 usa patrones estáticos. A13 mide extensión, sin demostrar pérdida. A16 compara rutas y A17 conteos. A18 distingue zombis y medias CPU elevadas repetidas con al menos 120 segundos de muestras, separación máxima de 90 segundos y ventana de 180 segundos.

## Almacenamiento y ciclos independientes

Infraestructura debe provisionar un directorio local privado de modo 0700 fuera del proyecto, propiedad de la cuenta efectiva autorizada. Defina RACAFE_ESTADO en ese entorno. App y ciclos deben compartir identidad de almacenamiento y configuración. No usar directorios compartidos de escritura, NFS ni RDS externos. El archivo operacion.rds usa sustitución atómica y lectura posterior. Si un proceso cae, confirmar que no hay escritor activo antes de retirar manualmente el directorio operacion.rds.lock. Con escritores detenidos, respaldar el archivo privado, comprobar su lectura en un entorno aislado y comparar contenido con identical antes de restaurar.

Comandos de una iteración para revisión de infraestructura desde la raíz del proyecto

```sh
Rscript utils/ciclo_operacion.R capturar
Rscript utils/ciclo_operacion.R simular
```

No se instaló ningún temporizador. Evaluar un intervalo de 60 s separado de la pantalla de procesos. El lector actual entrega el journal disponible completo. Solo se incorporan cursores nuevos y se avisa si ningún cursor coincide. Una ventana sin eventos no demuestra ausencia de actividad. El origen de procesos aporta host, PID e inicio y carece de boot_id. CPU es media de vida. RSS es pico observado entre las muestras disponibles. Las duraciones censuradas son mínimos. CMDEND sin correlación o código no implica éxito. El denominador de cobertura son las instancias observadas distintas. No se inventan resultados.

RDS vuelve a escribir el conjunto completo. Limitar a piloto hasta medir latencia y crecimiento, validar recuperación y aprobar retención. Propuesta de 180 días para eventos, 30 para muestras y 365 para agregados diarios. No hay borrado ni compactación programada. Para instrumentación futura, ensayar una tarea sintética aislada con ID, inicio, fin, duración y código conservando señales, entorno, redirecciones y resultado. Aprobar el piloto por separado y revertir retirando el envoltorio.

## Autorización

La opción racafe.identidad debe ser una función de servidor que verifique la identidad con el proveedor autenticado y devuelva autenticada, id, usuarios permitidos y roles. El id debe coincidir con la sesión autorizada. Sin adaptador no se gestionan solicitudes. Roles solicitante, aprobador y operador. Un solicitante no puede aprobar su propio cambio. Solo se aceptan tareas de usuario en el ámbito autorizado, excluido root. Las nuevas propuestas son descripciones. Use referencias internas sin secretos en los textos.

Una versión distinta antes de la aplicación exige nueva solicitud. Tras pasar a pendiente manual, racafe.verificar.manual debe comprobar solicitud, inventario, destino y evidencia. Sin esta función no se registra aplicación ni verificación. El flujo únicamente almacena metadatos. Un futuro servicio privilegiado independiente necesitaría esquema cerrado, identidad verificada, catálogo permitido, bloqueo, copia previa, comparación de versión, lectura posterior y reversión. No existe tal servicio en esta entrega.

## Simulación

Sin suscripciones ni destinos por defecto. El operador configura racafe.destinos con referencias autorizadas y racafe.suscripciones con un data.frame como el de tests/operacion.R. Cada fila define ID, ACTIVA, DESTINO, CANAL (Simulación), DESDE, HASTA, ZONA, REGLA, CATEGORIA, USUARIO, MINIMA, INICIO y FIN en horas, FRECUENCIA y VENTANA en segundos. La regla Fuente cubre errores de adquisición. La severidad forma parte de la clave de escalamiento. Diaria y Semanal deduplican por periodo y hallazgo. Inmediata usa intervalos fijos. Los avisos se simulan individualmente. Se revalida la política antes de consumir. Los errores transitorios usan espera exponencial con máximo racafe.intentos (4). Ante respuesta incierta queda Reconciliar. Ningún estado demuestra entrega externa.

## Límites y reversión

Pendientes de ampliación la gestión manual de hallazgos, las comparaciones automáticas entre periodos, la programación de resúmenes agrupados, los reenvíos autorizados y las preferencias individuales. No hay transporte de correo, instalación, despliegue ni validación sobre OEAPP. Para revertir detener los ciclos externos si se autorizaron, conservar el archivo privado y volver a la versión anterior de la aplicación.
