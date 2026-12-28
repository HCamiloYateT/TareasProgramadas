# Calendario de programaciones

El módulo usa el último inventario de la sesión antes de aplicar filtros de Inicio. Actualizar inventario solicita otra lectura. Ante un fallo se identifica el último corte disponible. Ninguna regla se ejecuta. Las coincidencias indican inicios previstos, sin acreditar ejecución, concurrencia ni éxito.

El motor de APP/misc/datos/06_proyeccion.R recorre minutos desde el inicio incluido hasta el final excluido. Interpreta los cinco campos con listas, rangos, pasos, nombres y macros periódicas. Si ambos campos de día son restringidos aplica la unión de los días. Si alguno empieza con asterisco exige ambas condiciones. Presenta los resultados en America/Bogota, teniendo en cuenta la zona configurada por regla.

Se separan del conteo exacto las reglas deshabilitadas, inválidas, de reinicio o con disparador incierto, las zonas desconocidas y las reglas afectadas por cambios de desfase durante el intervalo. Revisar estos casos y la zona efectiva de Cronie en OEAPP. Los límites predeterminados son 62 días y 200 000 ocurrencias. Ajustarlos con las opciones R racafe.cal.dias y racafe.cal.max. Al excederlos reduzca el intervalo para evitar resultados parciales.

Seleccione una hora semanal o diaria o abra un día del mes. Revise la tabla y su detalle antes de descargar la selección, los diagnósticos y los metadatos en Excel.

Desde la raíz ejecute `Rscript tests/calendario.R` y `Rscript tests/interfaz_calendario_procesos.R` con las dependencias de la aplicación instaladas.

![Semana con datos sintéticos](capturas/Calendario.png)
