# Procesos activos

El módulo requiere callr y el lector existente `sudo -n /usr/local/sbin/racafe-cron/active-processes`. No cambia permisos ni interviene en los procesos. Una captura asíncrona alimenta tablas, gráficos y Excel. Se comparte en memoria dentro de cada proceso R. Varios workers pueden realizar lecturas independientes. El intervalo inicial es 10 segundos, ajustable entre 5 y 600. La consulta tiene un límite de 8 segundos. El sondeo se suspende al salir de la vista y espacia los reintentos tras errores. Compruebe la antigüedad del último corte válido.

El parser de APP/misc/datos/07_procesos.R separa las ocho secciones. APP/misc/datos/08_instancias.R reconstruye la ascendencia desde el daemon validado y distingue cada rama por PID e inicio. Una shell y sus hijos pueden pertenecer a la misma instancia. La desaparición de un PID no demuestra éxito.

Para identificar tareas, consulte antes Ejecuciones en la misma sesión. Se reutilizan los eventos ya cargados sin consultar el journal en cada ciclo. Se exige una coincidencia única con CMD, host, PID de la rama, usuario, tiempo de inicio con tolerancia de cinco segundos e identificación exacta en el inventario. Sin evidencia suficiente la asociación queda sin confirmar. El solapamiento requiere ramas distintas de la misma tarea identificada.

CPU es el promedio durante la vida del proceso y puede superar 100 %. RSS mide memoria residente y puede contar páginas compartidas varias veces. Carga, memoria disponible, swap y sesiones describen el servidor completo. La duración superior a una hora y la CPU media desde 80 % son avisos informativos pendientes de aprobación operativa. Z indica zombi. Las alertas pueden coexistir.

Ejemplo de configuración en el arranque de R con excepción por ID de tarea. NA desactiva el umbral correspondiente.

```r
options(racafe.ps.umbrales = list(duracion = 3600, cpu = 80,
  tareas = setNames(list(list(duracion = NA_real_)), "ID_DE_TAREA")))
```

Desde la raíz ejecute `Rscript tests/procesos.R` y `Rscript tests/interfaz_calendario_procesos.R`. En Cloud se usaron datos sintéticos. En OEAPP quedan por comprobar con ambos operadores la captura completa, latencia real, CPU y afinidad, asociación individual y comportamiento bajo carga. No publique salidas reales del lector.

![Procesos de prueba](capturas/Procesos.png)
