tit_app <- "Tareas programadas"
badge_estado <- "lectura"
url_portal <- "https://analitica.racafe.com/PortalAnalitica/"
.autorizados <- c("htamara", "hcyate")
.inventory <- "/usr/local/sbin/racafe-cron/inventory"
.periodicos <- paste0("/etc/cron.", c("hourly", "daily", "weekly", "monthly"))
.bogota <- "America/Bogota"
.macros <- c("@hourly" = "0 * * * *", "@daily" = "0 0 * * *", "@midnight" = "0 0 * * *",
             "@weekly" = "0 0 * * 0", "@monthly" = "0 0 1 * *", "@yearly" = "0 0 1 1 *",
             "@annually" = "0 0 1 1 *")
