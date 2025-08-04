library(readxl)
library(tidyverse)
library(dplyr)
library(lifecontingencies)

# Nota: El seguro temporal solo tiene creciento aritmetico, el entero, renta vitalicia solo geometrico

#Eliminamos notacion cientifico
options(scipen=99999)

#Probabilidades de muerte
ruta <- "Probabilidades_Ecuador_2023_2060.xlsx"
probs<- unname(unlist(read_excel(ruta,sheet=1)[,c(4)]))
probsM<- unname(unlist(read_excel(ruta,sheet=2)[,c(4)]))

#Tabla de mortalidad
TH<- probs2lifetable(probs ,radix=100000, type="qx",name="Ecuador")
TM<- probs2lifetable(probsM ,radix=100000, type="qx",name="Ecuador")

# Datos para el calculodel SCR
Datos_SCR <- read_excel("Datos_SCR.xlsx")

# Crea la columna edad actual
Datos_SCR <- Datos_SCR|>mutate(edad_actual = as.integer(floor(as.numeric(
  difftime(Sys.Date(), as.Date(FECHA_NACIMIENTO)) / 365.25))))

# Eliminación de las personas mayores 18 años
Datos_SCR <- Datos_SCR|>filter(edad_actual>=18)

# Eliminación de la columna ALEATORIO
Datos_SCR$ALEATORIO <- NULL

# Cambio RENTA VITALICIA MENSUAL por RENTA VITALICIA
Datos_SCR <- Datos_SCR |> mutate(
  PRODUCTO = ifelse(PRODUCTO == "RENTA VITALICIA MENSUAL", "RENTA VITALICIA",PRODUCTO))

# Tasa de interes
i_var <- 0.09

# Calculo de la prima

Datos_SCR <- Datos_SCR %>%
  rowwise() %>%
  mutate(
    Prima_pura = {
      # Selección de tabla de mortalidad común para todos los productos
      tabla_mortalidad <- if (SEXO == "M") TM else if (SEXO == "H") TH else NULL
      
      if (is.null(tabla_mortalidad)) {
        NA
      } else if (PRODUCTO == "SEGURO DE VIDA TEMPORAL") {
        if (CRECIMIENTO == "ARITMETICO") {
          suma <- sum(sapply(0:(DURACION - 1), function(j) {
            beneficio <- INDEMNIZACION_INICIAL + TASA_DIFERENCIA_ANUAL * j
            if (PRIMA == "FRACCIONADA") {
              beneficio * Axn(tabla_mortalidad, x = edad_actual, n = 1, i = i_var, k = FLUJOS_ANUALES, m = j)
            } else {
              beneficio * Axn(tabla_mortalidad, x = edad_actual, n = 1, i = i_var, m = j)
            }
          }))
          suma
          
        } else if (CRECIMIENTO == "GEOMETRICO") {
          tasa_ajustada <- (1 + i_var) / (1 + TASA_DIFERENCIA_ANUAL) - 1
          factor_ajuste <- (1 + TASA_DIFERENCIA_ANUAL)^(-1)
          
          if (PRIMA == "FRACCIONADA") {
            INDEMNIZACION_INICIAL * Axn(tabla_mortalidad, x = edad_actual, n = DURACION, i = tasa_ajustada, k = FLUJOS_ANUALES) * factor_ajuste
          } else {
            INDEMNIZACION_INICIAL * Axn(tabla_mortalidad, x = edad_actual, n = DURACION, i = tasa_ajustada) * factor_ajuste
          }
        } else {
          NA
        }
        
      } else if (PRODUCTO == "SEGURO VIDA ENTERA") {
        if (CRECIMIENTO == "ARITMETICO") {
          suma <- sum(sapply(0:100, function(j) {
            beneficio <- INDEMNIZACION_INICIAL + TASA_DIFERENCIA_ANUAL * j
            if (PRIMA == "FRACCIONADA") {
              beneficio * Axn(tabla_mortalidad, x = edad_actual, n = 1, i = i_var, k = FLUJOS_ANUALES, m = j)
            } else {
              beneficio * Axn(tabla_mortalidad, x = edad_actual, n = 1, i = i_var, m = j)
            }
          }))
          suma
          
        } else if (CRECIMIENTO == "GEOMETRICO") {
          suma <- sum(sapply(0:100, function(j) {
            beneficio <- INDEMNIZACION_INICIAL * (1 + TASA_DIFERENCIA_ANUAL)^j
            if (PRIMA == "FRACCIONADA") {
              beneficio * Axn(tabla_mortalidad, x = edad_actual, n = 1, i = i_var, k = FLUJOS_ANUALES, m = j)
            } else {
              beneficio * Axn(tabla_mortalidad, x = edad_actual, n = 1, i = i_var, m = j)
            }
          }))
          suma
        } else {
          NA
        }
        
      } else if (PRODUCTO == "RENTA VITALICIA") {
        if (CRECIMIENTO == "ARITMETICO") {
          suma <- sum(sapply(0:100, function(j) {
            renta <- INDEMNIZACION_INICIAL + TASA_DIFERENCIA_ANUAL * j
            if (PRIMA == "FRACCIONADA") {
              renta * axn(tabla_mortalidad, x = edad_actual, n = 1, i = i_var, k = FLUJOS_ANUALES, m = j, payment = "immediate")
            } else {
              renta * axn(tabla_mortalidad, x = edad_actual, n = 1, i = i_var, m = j, payment = "immediate")
            }
          }))
          suma
          
        } else if (CRECIMIENTO == "GEOMETRICO") {
          suma <- sum(sapply(0:100, function(j) {
            renta <- INDEMNIZACION_INICIAL * (1 + TASA_DIFERENCIA_ANUAL)^j
            if (PRIMA == "FRACCIONADA") {
              renta * axn(tabla_mortalidad, x = edad_actual, n = 1, i = i_var, k = FLUJOS_ANUALES, m = j, payment = "immediate")
            } else {
              renta * axn(tabla_mortalidad, x = edad_actual, n = 1, i = i_var, m = j, payment = "immediate")
            }
          }))
          suma
        } else {
          NA
        }
        
      } else {
        
        NA  # Para otros productos no considerados
      }
    }
  ) %>%
  ungroup()

################################################################################

#------ AJUSTE DE LA TABLAS ------
ajustar_qx <- function(qx_shock) {
  qx_shock <- pmin(qx_shock, 1)        # Límite superior
  qx_shock[length(qx_shock)] <- 1      # Forzar última probabilidad a 1
  return(qx_shock)
}

#------ CREAR TABLAS DE MORTALIDAD ----------
# Mortalidad
qx_H_mort <- ajustar_qx(probsM * 1.15)
qx_M_mort <- ajustar_qx(probs * 1.15)

TH_mort <- probs2lifetable(qx_H_mort, radix = 100000, type = "qx", name = "TH_mort")
TM_mort <- probs2lifetable(qx_M_mort, radix = 100000, type = "qx", name = "TM_mort")

# Longevidad
qx_H_long <- ajustar_qx(probsM * 0.80)
qx_M_long <- ajustar_qx(probs * 0.80)

TH_long <- probs2lifetable(qx_H_long, radix = 100000, type = "qx", name = "TH_long")
TM_long <- probs2lifetable(qx_M_long, radix = 100000, type = "qx", name = "TM_long")

#--------- FUNCION CALCULAR PRIMAS ------------#
calcular_prima_shock <- function(PRODUCTO, PRIMA, CRECIMIENTO, INDEMNIZACION_INICIAL,
                                 TASA_DIFERENCIA_ANUAL, edad_actual, DURACION,
                                 FLUJOS_ANUALES, tabla, i) {
  if (PRODUCTO == "SEGURO DE VIDA TEMPORAL") {
    if (CRECIMIENTO == "ARITMETICO") {
      sum(sapply(0:(DURACION - 1), function(j) {
        beneficio <- INDEMNIZACION_INICIAL + TASA_DIFERENCIA_ANUAL * j
        if (PRIMA == "FRACCIONADA") {
          beneficio * Axn(tabla, x = edad_actual, n = 1, i = i, k = FLUJOS_ANUALES, m = j)
        } else {
          beneficio * Axn(tabla, x = edad_actual, n = 1, i = i, m = j)
        }
      }))
    } else if (CRECIMIENTO == "GEOMETRICO") {
      tasa_ajustada <- (1 + i) / (1 + TASA_DIFERENCIA_ANUAL) - 1
      factor_ajuste <- (1 + TASA_DIFERENCIA_ANUAL)^(-1)
      if (PRIMA == "FRACCIONADA") {
        INDEMNIZACION_INICIAL * Axn(tabla, x = edad_actual, n = DURACION, i = tasa_ajustada, k = FLUJOS_ANUALES) * factor_ajuste
      } else {
        INDEMNIZACION_INICIAL * Axn(tabla, x = edad_actual, n = DURACION, i = tasa_ajustada) * factor_ajuste
      }
    } else {
      NA
    }
    
  } else if (PRODUCTO == "SEGURO VIDA ENTERA") {
    sum(sapply(0:100, function(j) {
      beneficio <- if (CRECIMIENTO == "ARITMETICO") {
        INDEMNIZACION_INICIAL + TASA_DIFERENCIA_ANUAL * j
      } else {
        INDEMNIZACION_INICIAL * (1 + TASA_DIFERENCIA_ANUAL)^j
      }
      if (PRIMA == "FRACCIONADA") {
        beneficio * Axn(tabla, x = edad_actual, n = 1, i = i, k = FLUJOS_ANUALES, m = j)
      } else {
        beneficio * Axn(tabla, x = edad_actual, n = 1, i = i, m = j)
      }
    }))
    
  } else if (PRODUCTO == "RENTA VITALICIA") {
    sum(sapply(0:100, function(j) {
      renta <- if (CRECIMIENTO == "ARITMETICO") {
        INDEMNIZACION_INICIAL + TASA_DIFERENCIA_ANUAL * j
      } else {
        INDEMNIZACION_INICIAL * (1 + TASA_DIFERENCIA_ANUAL)^j
      }
      if (PRIMA == "FRACCIONADA") {
        renta * axn(tabla, x = edad_actual, n = 1, i = i, k = FLUJOS_ANUALES, m = j, payment = "immediate")
      } else {
        renta * axn(tabla, x = edad_actual, n = 1, i = i, m = j, payment = "immediate")
      }
    }))
    
  } else {
    NA
  }
}

#---------- CALCULAR  SHOCKS MORTALIDAD Y LONGEVIDAD -----------#
Datos_SCR <- Datos_SCR %>%
  rowwise() %>%
  mutate(
    PRIMAS_PURAS_SHOCK_mort = calcular_prima_shock(
      PRODUCTO, PRIMA, CRECIMIENTO, INDEMNIZACION_INICIAL,
      TASA_DIFERENCIA_ANUAL, edad_actual, DURACION, FLUJOS_ANUALES,
      if (SEXO == "M") TM_mort else TH_mort, i_var
    ),
    
    PRIMAS_PURAS_SHOCK_long = calcular_prima_shock(
      PRODUCTO, PRIMA, CRECIMIENTO, INDEMNIZACION_INICIAL,
      TASA_DIFERENCIA_ANUAL, edad_actual, DURACION, FLUJOS_ANUALES,
      if (SEXO == "M") TM_long else TH_long, i_var
    ),
    
    SCR_mort =  Prima_pura - PRIMAS_PURAS_SHOCK_mort ,
    SCR_long = Prima_pura  - PRIMAS_PURAS_SHOCK_long,
  ) %>%
  ungroup()

# Suma de primas y SCR por tipo de seguro
resumen_scr <- Datos_SCR %>%
  group_by(PRODUCTO) %>%
  summarise(
    Total_Prima = sum(Prima_pura, na.rm = TRUE),
    Total_SCR_mort = sum(SCR_mort, na.rm = TRUE),
    Total_SCR_long = sum(SCR_long, na.rm = TRUE)
  )

print(resumen_scr)

#### CALCULO DEL scr TOTAL ###
# Definir correlación entre los riesgos
rho <- -0.25

# Calcular SCR total
Datos_SCR <- Datos_SCR %>%
  mutate(
    SCR_TOTAL = sqrt(
      SCR_mort^2 + SCR_long^2 + 2 * rho * SCR_mort * SCR_long
    )
  )

# Paso 3: Calcular el SCR TOTAL agregado de toda la cartera
SCR_TOTAL_CARTERA <- sum(Datos_SCR$SCR_TOTAL, na.rm = TRUE)
SCR_TOTAL_CARTERA

#### GRÁFICOS #####

library(ggplot2)

ggplot(resumen_scr, aes(x = PRODUCTO)) +
  geom_bar(aes(y = Total_SCR_mort, fill = "Mortalidad"), stat = "identity", position = "dodge") +
  geom_bar(aes(y = Total_SCR_long, fill = "Longevidad"), stat = "identity", position = "dodge") +
  labs(title = "SCR por tipo de seguro",
       y = "SCR", x = "Producto",
       fill = "Shock") +
  theme_minimal()
# Convertir resumen_scr a formato largo
resumen_scr_long <- resumen_scr %>%
  pivot_longer(cols = c(Total_SCR_mort, Total_SCR_long),
               names_to = "Shock",
               values_to = "SCR")

# Renombrar los shocks para mejor presentación
resumen_scr_long$Shock <- recode(resumen_scr_long$Shock,
                                 "Total_SCR_mort" = "Mortalidad",
                                 "Total_SCR_long" = "Longevidad")

# Crear gráfico de líneas
ggplot(resumen_scr_long, aes(x = PRODUCTO, y = SCR, group = Shock, color = Shock)) +
  geom_line(size = 1.2) +
  geom_point(size = 3) +
  labs(title = "SCR por tipo de seguro",
       y = "SCR total",
       x = "Producto",
       color = "Shock") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggplot(Datos_SCR, aes(x = edad_actual, y = SCR_mort, fill = "SCR Mortalidad")) +
  geom_bar(stat = "identity") +
  geom_bar(aes(y = SCR_long, fill = "SCR Longevidad"), stat = "identity", position = "stack") +
  labs(title = "SCR total por edad asegurado",
       y = "SCR", x = "Edad Asegurado", fill = "Tipo de SCR") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


# Formato largo para SCR
Datos_SCR_long <- Datos_SCR %>%
  select(NOMBRES, edad_actual, PRODUCTO, SCR_mort, SCR_long) %>%
  pivot_longer(cols = c(SCR_mort, SCR_long),
               names_to = "Shock",
               values_to = "SCR")

# Renombrar shocks para mostrar bonito
Datos_SCR_long$Shock <- recode(Datos_SCR_long$Shock,
                               "SCR_mort" = "SCR Mortalidad",
                               "SCR_long" = "SCR Longevidad")

# Gráfico por tipo de producto
ggplot(Datos_SCR_long, aes(x = edad_actual, y = SCR, fill = Shock)) +
  geom_bar(stat = "identity", position = "stack") +
  facet_wrap(~ PRODUCTO, scales = "free_y") +
  labs(title = "SCR por edad del asegurado y tipo de producto",
       x = "Edad Asegurado",
       y = "SCR",
       fill = "Tipo de SCR") +
  theme_minimal()


## DISTRIBUCIO DEL SCR
ggplot(Datos_SCR_long, aes(x = SCR, fill = Shock)) +
  geom_density(alpha = 0.5) +
  facet_wrap(~ PRODUCTO, scales = "free") +
  labs(title = "Distribución del SCR por tipo de producto",
       x = "SCR",
       y = "Densidad") +
  theme_minimal()

## GRAFICO DE DISPERSION

ggplot(Datos_SCR_long, aes(x = edad_actual, y = SCR, color = Shock)) +
  geom_point(alpha = 0.7) +
  facet_wrap(~ PRODUCTO, scales = "free_y") +
  labs(title = "Dispersión del SCR por edad del asegurado",
       x = "Edad Asegurado",
       y = "SCR") +
  theme_minimal()


################################################################################

library(shiny)
library(shinydashboard)
library(ggplot2)
library(tidyverse)
library(lifecontingencies)
library(scales)

# ... [Aquí va todo tu código previo para calcular el SCR] ...

# ------ INTERFAZ DE USUARIO CON PESTAÑAS ------
ui <- navbarPage("Sistema Actuarial",
                 
                 # Pestaña 1: Consulta de pólizas
                 tabPanel("Consulta de Pólizas",
                          sidebarLayout(
                            sidebarPanel(
                              numericInput("poliza_input", "Número de Póliza:", 
                                           value = 1, min = 1, step = 1),
                              numericInput("tasa_input", "Tasa de Interés (% anual):", 
                                           value = 8, min = 0, max = 100, step = 0.1),
                              actionButton("buscar_btn", "Calcular Prima", 
                                           icon = icon("calculator"),
                                           class = "btn-primary"),
                              hr(),
                              helpText("Ingrese el número de póliza y ajuste la tasa de interés")
                            ),
                            mainPanel(
                              uiOutput("poliza_info")
                            )
                          )
                 ),
                 
                 # Pestaña 2: Cálculo SCR
                 tabPanel("Cálculo SCR",
                          fluidPage(
                            h2("Solvency Capital Requirement (SCR)"),
                            
                            # Valor del SCR Total
                            fluidRow(
                              valueBox(
                                value = format(round(SCR_TOTAL_CARTERA, 2), big.mark = ","),
                                subtitle = "SCR Total de la Cartera",
                                icon = icon("sack-dollar"),
                                color = "blue",
                                width = 12
                              )
                            ),
                            
                            # Resumen por tipo de seguro
                            fluidRow(
                              box(
                                title = "Resumen por Tipo de Seguro",
                                width = 12,
                                tableOutput("resumen_scr_tabla")
                              )
                            ),
                            
                            # Gráficos
                            tabsetPanel(
                              tabPanel("Por Tipo de Seguro",
                                       plotOutput("scr_por_producto_plot"),
                                       plotOutput("scr_lineas_plot")
                              ),
                              tabPanel("Por Edad",
                                       plotOutput("scr_por_edad_plot"),
                                       plotOutput("scr_facetas_plot")
                              ),
                              tabPanel("Distribución",
                                       plotOutput("scr_distribucion_plot")
                              ),
                              tabPanel("Dispersión",
                                       plotOutput("scr_dispersion_plot")
                              )
                            )
                          )
                 )
)

# ------ SERVIDOR ------
server <- function(input, output) {
  
  # Código para la pestaña de Consulta de Pólizas
  poliza_data <- eventReactive(input$buscar_btn, {
    req(input$poliza_input, input$tasa_input)
    
    datos <- Datos_SCR %>% filter(POLIZA == input$poliza_input)
    if(nrow(datos) == 0) return(NULL)
    
    tasa_decimal <- input$tasa_input / 100
    
    prima <- calcular_prima(
      producto = datos$PRODUCTO,
      sexo = datos$SEXO,
      edad_actual = datos$edad_actual,
      duracion = datos$DURACION,
      crecimiento = datos$CRECIMIENTO,
      prima_tipo = datos$PRIMA,
      flujos_anuales = datos$FLUJOS_ANUALES,
      indemnizacion_inicial = datos$INDEMNIZACION_INICIAL,
      tasa_crecimiento = datos$TASA_DIFERENCIA_ANUAL,
      i = tasa_decimal
    )
    
    datos$Prima_pura <- prima
    datos$Tasa_usada <- input$tasa_input
    return(datos)
  })
  
  output$poliza_info <- renderUI({
    datos <- poliza_data()
    
    if(is.null(datos)) {
      return(HTML("<div class='alert alert-danger'>
                  <b>Póliza no encontrada</b>
                  <p>No existe una póliza con el número ingresado</p>
                  </div>"))
    }
    
    prima_formateada <- dollar(datos$Prima_pura)
    indemnizacion_formateada <- dollar(datos$INDEMNIZACION_INICIAL)
    tasa_crec_formateada <- percent(datos$TASA_DIFERENCIA_ANUAL/100)
    tasa_interes_formateada <- percent(datos$Tasa_usada/100)
    
    tagList(
      h3(paste("Póliza No:", datos$POLIZA)),
      fluidRow(
        column(6,
               wellPanel(
                 div(class = "panel-header", h4(icon("user"), "Datos Personales")),
                 p(strong("Nombre: "), datos$NOMBRES),
                 p(strong("Sexo: "), ifelse(datos$SEXO == "H", "Hombre", "Mujer")),
                 p(strong("Fecha Nacimiento: "), format(datos$FECHA_NACIMIENTO, "%d/%m/%Y")),
                 p(strong("Edad Actual: "), tags$span(datos$edad_actual, style = "color: #2980b9; font-weight: bold"), "años")
               )),
        column(6,
               wellPanel(
                 div(class = "panel-header", h4(icon("file-contract"), "Detalles del Producto")),
                 p(strong("Producto: "), datos$PRODUCTO),
                 p(strong("Tipo Prima: "), datos$PRIMA),
                 p(strong("Indemnización Inicial: "), indemnizacion_formateada),
                 p(strong("Crecimiento: "), datos$CRECIMIENTO),
                 p(strong("Tasa Crecimiento: "), tasa_crec_formateada)
               ))
      ),
      fluidRow(
        column(12,
               wellPanel(
                 div(class = "panel-header", h4(icon("calculator"), "Cálculo Actuarial")),
                 fluidRow(
                   column(6,
                          p(strong("Duración: "), datos$DURACION, "años"),
                          p(strong("Flujos Anuales: "), datos$FLUJOS_ANUALES)
                   ),
                   column(6,
                          p(strong("Tasa de interés usada: "), tasa_interes_formateada),
                          p(strong("Último cálculo: "), format(Sys.time(), "%d/%m/%Y %H:%M"))
                   )
                 ),
                 hr(),
                 h4("Prima Pura Calculada:"),
                 div(class = "valor-destacado", prima_formateada)
               )
        )
      )
    )
  })
  
  # Código para la pestaña de Cálculo SCR
  output$resumen_scr_tabla <- renderTable({
    resumen_scr
  }, striped = TRUE, bordered = TRUE)
  
  output$scr_por_producto_plot <- renderPlot({
    ggplot(resumen_scr, aes(x = PRODUCTO)) +
      geom_bar(aes(y = Total_SCR_mort, fill = "Mortalidad"), stat = "identity", position = "dodge") +
      geom_bar(aes(y = Total_SCR_long, fill = "Longevidad"), stat = "identity", position = "dodge") +
      labs(title = "SCR por tipo de seguro",
           y = "SCR", x = "Producto",
           fill = "Shock") +
      scale_fill_manual(values = c("Mortalidad" = "#E74C3C", "Longevidad" = "#3498DB")) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
  })
  
  output$scr_lineas_plot <- renderPlot({
    resumen_scr_long <- resumen_scr %>%
      pivot_longer(cols = c(Total_SCR_mort, Total_SCR_long),
                   names_to = "Shock",
                   values_to = "SCR")
    
    resumen_scr_long$Shock <- recode(resumen_scr_long$Shock,
                                     "Total_SCR_mort" = "Mortalidad",
                                     "Total_SCR_long" = "Longevidad")
    
    ggplot(resumen_scr_long, aes(x = PRODUCTO, y = SCR, group = Shock, color = Shock)) +
      geom_line(size = 1.2) +
      geom_point(size = 3) +
      labs(title = "Evolución del SCR por tipo de seguro",
           y = "SCR total",
           x = "Producto",
           color = "Shock") +
      scale_color_manual(values = c("Mortalidad" = "#E74C3C", "Longevidad" = "#3498DB")) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
  })
  
  output$scr_por_edad_plot <- renderPlot({
    Datos_SCR_long <- Datos_SCR %>%
      select(edad_actual, SCR_mort, SCR_long) %>%
      pivot_longer(cols = c(SCR_mort, SCR_long),
                   names_to = "Shock",
                   values_to = "SCR") %>%
      mutate(Shock = recode(Shock,
                            "SCR_mort" = "SCR Mortalidad",
                            "SCR_long" = "SCR Longevidad"))
    
    ggplot(Datos_SCR_long, aes(x = edad_actual, y = SCR, fill = Shock)) +
      geom_col(position = "stack") +
      labs(title = "SCR total por edad del asegurado",
           y = "SCR", x = "Edad Asegurado", fill = "Tipo de SCR") +
      scale_fill_manual(values = c("SCR Mortalidad" = "#E74C3C", "SCR Longevidad" = "#3498DB")) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
  })
  
  output$scr_facetas_plot <- renderPlot({
    Datos_SCR_long <- Datos_SCR %>%
      select(edad_actual, PRODUCTO, SCR_mort, SCR_long) %>%
      pivot_longer(cols = c(SCR_mort, SCR_long),
                   names_to = "Shock",
                   values_to = "SCR") %>%
      mutate(Shock = recode(Shock,
                            "SCR_mort" = "SCR Mortalidad",
                            "SCR_long" = "SCR Longevidad"))
    
    ggplot(Datos_SCR_long, aes(x = edad_actual, y = SCR, fill = Shock)) +
      geom_col(position = "stack") +
      facet_wrap(~ PRODUCTO, scales = "free_y") +
      labs(title = "SCR por edad del asegurado y tipo de producto",
           x = "Edad Asegurado",
           y = "SCR",
           fill = "Tipo de SCR") +
      scale_fill_manual(values = c("SCR Mortalidad" = "#E74C3C", "SCR Longevidad" = "#3498DB")) +
      theme_minimal()
  })
  
  output$scr_distribucion_plot <- renderPlot({
    Datos_SCR_long <- Datos_SCR %>%
      select(PRODUCTO, SCR_mort, SCR_long) %>%
      pivot_longer(cols = c(SCR_mort, SCR_long),
                   names_to = "Shock",
                   values_to = "SCR") %>%
      mutate(Shock = recode(Shock,
                            "SCR_mort" = "SCR Mortalidad",
                            "SCR_long" = "SCR Longevidad"))
    
    ggplot(Datos_SCR_long, aes(x = SCR, fill = Shock)) +
      geom_density(alpha = 0.7) +
      facet_wrap(~ PRODUCTO, scales = "free") +
      labs(title = "Distribución del SCR por tipo de producto",
           x = "SCR",
           y = "Densidad") +
      scale_fill_manual(values = c("SCR Mortalidad" = "#E74C3C", "SCR Longevidad" = "#3498DB")) +
      theme_minimal()
  })
  
  output$scr_dispersion_plot <- renderPlot({
    Datos_SCR_long <- Datos_SCR %>%
      select(edad_actual, PRODUCTO, SCR_mort, SCR_long) %>%
      pivot_longer(cols = c(SCR_mort, SCR_long),
                   names_to = "Shock",
                   values_to = "SCR") %>%
      mutate(Shock = recode(Shock,
                            "SCR_mort" = "SCR Mortalidad",
                            "SCR_long" = "SCR Longevidad"))
    
    ggplot(Datos_SCR_long, aes(x = edad_actual, y = SCR, color = Shock)) +
      geom_point(alpha = 0.7, size = 2) +
      facet_wrap(~ PRODUCTO, scales = "free_y") +
      labs(title = "Dispersión del SCR por edad del asegurado",
           x = "Edad Asegurado",
           y = "SCR") +
      scale_color_manual(values = c("SCR Mortalidad" = "#E74C3C", "SCR Longevidad" = "#3498DB")) +
      theme_minimal()
  })
}

# Ejecutar la aplicación
shinyApp(ui = ui, server = server)