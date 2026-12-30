# Identidad y entorno ----
tit_app <- "PyG Trilladoras"
badge_estado <- "prototipo"
url_portal <- "https://analitica.racafe.com/PortalAnalitica/"

# Orden de navegación y grupos de Posit Connect ----
.secciones <- c(consolidado = "Consolidado", arenales = "Arenales", bachue = "Bachué", medellin = "Medellín",
                popayan = "Popayán", armenia = "Armenia", pereira = "Pereira", bucaramanga = "Bucaramanga",
                huila = "Huila")
.grupos_globales <- c("Analítica", "Control Interno", "Mesa de Negocios", "Talento Humano", "Calidad")

# Subsecciones de Admin e iconos del menú ----
.secciones_admin <- c(admin_superiores = "Preparaciones superiores", admin_ajustes = "Ajustes manuales",
                      admin_cuentas = "Cuentas sin clasificar")
.iconos <- c(consolidado = "chart-column", admin_superiores = "award", admin_ajustes = "sliders",
             admin_cuentas = "file-circle-question")

# Administradores: por grupo o por usuario ----
.grupos_admin <- "Analítica"
.usuarios_admin <- "cmfranco"

# Ubicación de las trilladoras en el mapa de procedencia ----
# Son las cabeceras municipales: reemplácelas por las coordenadas de cada planta
.ubicacion_trilladoras <- data.frame(
  Sucursal = c("BACHUÉ", "MEDELLÍN", "POPAYÁN", "ARMENIA", "PEREIRA", "BUCARAMANGA", "HUILA"),
  Lat = c(4.711, 6.2442, 2.4448, 4.5339, 4.8133, 7.1193, 2.9273),
  Lng = c(-74.0721, -75.5812, -76.6147, -75.6811, -75.6961, -73.1227, -75.2819))
