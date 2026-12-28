# Referencias para la auditoría posterior

Datos reportados antes de esta entrega. Requieren confirmación independiente. El inventario describe programaciones y no permite atribuir resultados de ejecución.

| Prioridad reportada | Evidencia pendiente de comprobar |
|---|---|
| Crítica | Cambios recursivos de permisos excesivamente amplios en /home programados por root |
| Alta | Contraseña vencida de eroberto y errores de autorización PAM |
| Alta | Posible ausencia de usuario en /etc/cron.d/kill_high_cpu |
| Media | Varios procesos escribiendo en el mismo log |
| Media | Distintas versiones y ubicaciones de Rscript |
| Baja | Descripciones genéricas |
| Por determinar | Consumo de memoria de crond reportado en 2,4 GB |

Los futuros lectores logs, service-status, active-processes, user-status, job-logs y validate requieren contratos y permisos propios. La aplicación de esta etapa solo invoca inventory.
