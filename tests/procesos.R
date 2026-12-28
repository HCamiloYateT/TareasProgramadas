source("APP/misc/config/parametros.R")
for (f in list.files("APP/misc/datos", full.names = TRUE)) source(f)
.ps_prueba <- c("=== TIMESTAMP ===", "2026-12-28T10:00:00-05:00", "=== CROND ===", "MainPID=10",
  "ActiveState=active", "SubState=running", "=== PROCESSES ===",
  "PID PPID USER STARTED ELAPSED %CPU %MEM RSS NLWP STAT COMMAND",
  "1 0 root Mon Dec 28 06:00:00 2026 14400 0.0 0.1 1024 1 S systemd",
  "10 1 root Mon Dec 28 06:00:00 2026 14400 0.0 0.1 1024 1 S crond",
  "20 10 root Mon Dec 28 07:00:00 2026 10800 0.0 0.1 1024 1 S CROND",
  "21 20 ana Mon Dec 28 07:00:01 2026 10799 0.0 0.1 1024 1 S bash",
  "22 21 ana Mon Dec 28 07:00:02 2026 10798 180.2 0.1 2048 4 R+ R trabajador",
  "30 10 ana Mon Dec 28 08:00:00 2026 7200 0.0 0.1 1024 1 S sh",
  "31 30 ana Mon Dec 28 08:00:02 2026 7198 81.0 0.1 1024 1 Z+ R",
  "32 1 ana Mon Dec 28 08:00:03 2026 7197 5.0 0.1 1024 1 S R",
  "33 40 ana Mon Dec 28 08:00:03 2026 7197 5.0 0.1 1024 1 S R",
  "=== MEMORY ===", "total used free shared buff/cache available", "Mem: 2147483648 10 100 0 50 1073741824",
  "Swap: 1024 256 768", "=== LOAD ===", "0.50 1.50 2.00 1/52 623", "=== CPU ===", "4", "8",
  "=== UPTIME ===", "14400.45 20000.3", "=== SESSIONS ===", "12 1000 ana", "13 1000 ana seat0 tty2")
snap <- procesar_procesos(.ps_prueba)
inv_ps <- data.frame(ID = "abc", USUARIO = "ana", DESCRIPCION = "Cierre", COMANDO = "[comando protegido]")
cmd_ps <- data.frame(PID = c("20", "30"), TIPO_EVENTO = "Invocación", HOST = snap$servidor, USUARIO = "ana",
                     FECHA_HORA = snap$fecha - c(10800, 7200), ID_TAREA = "abc", ESTADO_ASOCIACION = "Exacta",
                     TAREA = "Cierre")
p <- .asociar_ps(snap, inv_ps, cmd_ps)
stopifnot(identical(as.numeric(.kpis_ps(p)), c(2, 5, 2, 2, 1, 1)), nrow(snap$sesiones) == 2L,
          p$COMM[5] == "R trabajador", p$RSS_MIB[5] == 2, p$CPU_PCT_PS[5] > 100, p$ESTADO[7] == "Z",
          p$EXCEDIDA[7], p$SOLAPADA[7], p$CPU_ALTA[7], p$ZOMBI[7], p$ORIGEN[8] == .origen_otro,
          p$ORIGEN[9] == .indeterminado, snap$recursos$DISPONIBLE_GIB == 1, snap$recursos$CPU_REPORTADAS == 8,
          snap$recursos$CPU_DISPONIBLES == 4, .umbral_ps("abc", list(tareas = list(abc = list(cpu = NA))))["duracion"] == 3600)
for (mal in list(character(), .ps_prueba[-1], c(.ps_prueba, "=== CPU ==="), .ps_prueba[-5])) {
  stopifnot(inherits(try(procesar_procesos(mal), silent = TRUE), "try-error"))
}
detenido <- procesar_procesos(sub("MainPID=10", "MainPID=0", sub("active$", "inactive", .ps_prueba)))
stopifnot(!detenido$validado, !any(detenido$procesos$ORIGEN == .origen_cron))
otro <- procesar_procesos(sub("08:00:00", "09:00:00", .ps_prueba))
stopifnot(otro$procesos$CLAVE[6] != p$CLAVE[6], !any(.asociar_ps(otro, inv_ps, cmd_ps)$SOLAPADA))
ambiguo <- .asociar_ps(snap, inv_ps, rbind(cmd_ps, cmd_ps))
stopifnot(all(is.na(ambiguo$ID_TAREA)), !any(ambiguo$SOLAPADA))
ciclo <- procesar_procesos(sub("^33 40", "33 33", .ps_prueba))
stopifnot(ciclo$procesos$ORIGEN[9] == .indeterminado)
local({
  env <- new.env(parent = globalenv())
  sys.source("APP/misc/datos/07_procesos.R", envir = env)
  env$.autorizar <- function(usuario) stopifnot(usuario %in% .autorizados)
  env$.verificar_rutas <- function(lector) stopifnot(lector == "/usr/local/sbin/racafe-cron/active-processes")
  env$system2 <- function(command, args, stdout, stderr, timeout) {
    stopifnot(command == "/usr/bin/sudo", identical(args, c("-n", "/usr/local/sbin/racafe-cron/active-processes")),
              timeout == 8L, stdout != stderr)
    writeLines(.ps_prueba, stdout)
    codigo
  }
  for (codigo in c(124L, 1L)) stopifnot(inherits(try(env$leer_procesos("hcyate"), silent = TRUE), "try-error"))
  codigo <- 0L
  stopifnot(env$leer_procesos("htamara")$validado)
})
