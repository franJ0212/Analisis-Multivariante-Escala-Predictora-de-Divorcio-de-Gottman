library(smacof)
library(plotly)
library(smacof)
library(ProjectionBasedClustering)
library(isotone)

#nolint start

mds_analysis_mc <- function(distancias, k = 2, type = "ratio", init = "torgerson", width = 700, height = 700) {
  # quitar simetria o adaptar   distancias_mds <- as.matrix(dist(coordenadas_principales))
  mds <- smacofSym(distancias, ndim = k, type = type, init = init)
  
  coordenadas_principales <- mds$conf
  colnames(coordenadas_principales) <- paste0("Dim", 1:k)
  
  cat("Coordenadas principales:\n")
  print(round(coordenadas_principales, 2))
  
  stress <- mds$stress
  cat("\nStress1:", round(stress, 4), "\n")
  cat("\n")
  
  if (k %in% c(2, 3)) {
    if (k == 2) {
      fig <- plot_ly(x = coordenadas_principales[, 1],
                     y = coordenadas_principales[, 2],
                     text = rownames(coordenadas_principales),
                     type = "scatter", mode = "text+markers",
                     textposition = "top center",
                     textfont = list(size = 12),
                     marker = list(size = 5),
                     width = width, height = height)
      fig <- fig %>% layout(title = paste("Representación MDS -", type),
                            xaxis = list(title = "Dim 1"),
                            yaxis = list(title = "Dim 2"))
    } else {
      fig <- plot_ly(x = coordenadas_principales[, 1],
                     y = coordenadas_principales[, 2],
                     z = coordenadas_principales[, 3],
                     text = rownames(coordenadas_principales),
                     type = "scatter3d", mode = "text+markers",
                     textposition = "top center",
                     textfont = list(size = 12),
                     marker = list(size = 5),
                     width = width, height = height)
      fig <- fig %>% layout(title = paste("Representación MDS -", type),
                            scene = list(xaxis = list(title = "Dim 1"),
                                         yaxis = list(title = "Dim 2"),
                                         zaxis = list(title = "Dim 3")))
    }
    
    Grafica <- ggplotly(fig, width = width, height = height)
  }
  
  # Calcular las distancias euclidianas entre las coordenadas
  distancias_mds <- as.matrix(dist(coordenadas_principales)) #Cambiar si usar simetrica
  
  df <- data.frame(
    Disimilaridades = as.vector(distancias),
    Distancias_configuracion = as.vector(distancias_mds),
    Nombres = rep(rownames(distancias), each = nrow(distancias))
  )

  # Calculando la regresión isotónica
  iso_fit <- isoreg(df$Disimilaridades, df$Distancias_configuracion)
  df$iso_fitted <- fitted(iso_fit)

  # Creando el Diagrama de Shepard con ggplot2
  p <- ggplot(df, aes(x = Disimilaridades, y = Distancias_configuracion)) +
      geom_point(color = "#085858", size = 2, aes(text = Nombres)) + 
      geom_line(aes(y = iso_fitted), color = "#55d6cb", linetype = "dotted", group = 1) +
      labs(x = "Disimilaridades", y = "Distancias de configuración", title = "Diagrama de Shepard") +
      theme_minimal()

  shepard_plot <- ggplotly(p, tooltip = "text", width = width, height = height) 

  # Calcular el STRESS para diferentes dimensiones
  max_dim <- min(10, nrow(distancias) - 1)
  stress_values <- numeric(max_dim)
  
  for (dim in 1:max_dim) {
    mds <- smacofSym(distancias, ndim = dim, type = type, init = init)
    stress_values[dim] <- mds$stress
  }
  
  # STRESS vs Dimensión
  p <- ggplot(data = data.frame(Dimensión = 1:max_dim, STRESS = stress_values), aes(x = Dimensión, y = STRESS)) +
    geom_line(color = "#1da59e") +
    geom_point(color = "#085858", size = 3) +
    labs(x = "Dimensión", y = "STRESS", title = "STRESS vs Dimensión") +
    theme_minimal()
  
  stress_plot <- ggplotly(p, width = width, height = height)

  # Crear un data frame con las disimilaridades normalizadas y las distancias ajustadas
  resplot_data <- data.frame(Disimilaridades_normalizadas = as.vector(distancias / max(distancias)),
                            Distancias_configuracion = as.vector(distancias_mds / max(distancias_mds)),
                            Nombres = rep(rownames(distancias), each = nrow(distancias)))

  # Crear la gráfica usando ggplot2
  p_resplot <- ggplot(resplot_data, aes(x = Disimilaridades_normalizadas, y = Distancias_configuracion, text = Nombres)) +
    geom_point(color = "#177070", size = 2) +
    geom_abline(intercept = 0, slope = 1, color = "#55d6cb", linetype = "dashed") +  # Añadir línea de referencia x=y
    labs(x = "Disimilaridades normalizadas", y = "Distancias de configuración", title = "Gráfica de las disimilaridades normalizadas vs las distancias de configuración") +
    theme_minimal()

  # Convertir la gráfica a plotly
  resplot_plotly <- ggplotly(p_resplot, tooltip = "text", width = width, height = height)

  stresspoint_data <- data.frame(
    Observaciones = rownames(distancias),
    Stress = mds$spp
  )

  stresspoint_data <- stresspoint_data[order(stresspoint_data$Stress, decreasing = TRUE), ]
  stresspoint_data$Observaciones <- factor(stresspoint_data$Observaciones, levels = stresspoint_data$Observaciones)

  p_stresspoint <- ggplot(stresspoint_data, aes(x = Observaciones, y = Stress)) +
    geom_segment(aes(x = Observaciones, xend = Observaciones, y = 0, yend = Stress), 
                linetype = "dotted", color = "gray50") +
    geom_point(color = "#032935", size = 5, shape = 8) +
    labs(x = "Observaciones", y = "Contribución al Stress (%)", 
        title = "Gráfica del stress por punto (medido en %)") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))

  stresspoint_plot <- ggplotly(p_stresspoint, tooltip = c("Observaciones", "Stress"), width = width, height = height)

  cat("\n Stress por punto:\n")
  print(round(mds$spp, 2))

  return(list(coordenadas = coordenadas_principales,
              stress1 = stress,
              Grafica = Grafica,
              shepard_plot = shepard_plot,
              stress_plot = stress_plot,
              resplot_plotly = resplot_plotly,
              stresspoint = mds$spp,
              stresspoint_plot = stresspoint_plot))
}

mds_analysis <- function(distancias, k = 2, width = 700, height = 700) {
  
  mds <- MDS(distancias, method = 'euclidean', OutputDimension = k, PlotIt = FALSE)
  coordenadas_principales <- mds$ProjectedPoints
  colnames(coordenadas_principales) <- paste0("Dim", 1:k)
  cat("Coordenadas principales:\n")
  print(round(coordenadas_principales, 2))
  
  eigenvalores <- mds$Eigenvalues
  cat("\nValores propios:\n")
  print(round(eigenvalores, 2))
  
  variabilidad_explicada <- eigenvalores[1:k] / sum(eigenvalores[eigenvalores > 0]) * 100
  variabilidad_acumulada <- cumsum(variabilidad_explicada)

  cat("\nVariabilidad explicada por cada dimensión:\n")
  for (i in 1:k) {
    cat(paste0("Dim", i, ": ", round(variabilidad_explicada[i], 2), "%\n"))
  }
  cat("Total acumulado: ", round(variabilidad_acumulada[k], 2), "%\n")
  
  if (k %in% c(2, 3)) {
    if (k == 2) {
      fig <- plot_ly(x = coordenadas_principales[, 1], y = coordenadas_principales[, 2],
                     text = rownames(coordenadas_principales), type = "scatter",
                     mode = "text+markers", textposition = "top center",
                     textfont = list(size = 12), marker = list(size = 5),
                     width = width, height = height)
      fig <- fig %>% layout(title = "Representación MDS",
                            xaxis = list(title = "Dim 1"),
                            yaxis = list(title = "Dim 2"))
    } else {
      fig <- plot_ly(x = coordenadas_principales[, 1], y = coordenadas_principales[, 2],
                     z = coordenadas_principales[, 3], text = rownames(coordenadas_principales),
                     type = "scatter3d", mode = "text+markers", textposition = "top center",
                     textfont = list(size = 12), marker = list(size = 5),
                     width = width, height = height)
      fig <- fig %>% layout(title = "Representación MDS",
                            scene = list(xaxis = list(title = "Dim 1"),
                                         yaxis = list(title = "Dim 2"),
                                         zaxis = list(title = "Dim 3")))
    }
    Grafica <- ggplotly(fig, width = width, height = height)
  }
  
  # Calcular las distancias euclidianas entre las coordenadas
  distancias_mds <- as.matrix(dist(coordenadas_principales))
  
  upper_mask <- upper.tri(distancias)

  # Calculando el Stress-1
  stress1_numerator <- sum((distancias[upper_mask] - distancias_mds[upper_mask])^2)
  stress1_denominator <- sum(distancias[upper_mask]^2)
  stress1 <- sqrt(stress1_numerator / stress1_denominator)

  # Imprimiendo el resultado
  cat("\nCalculated Stress-1:\n")
  print(round(stress1, 4))
  cat("\n")

  # Calcular el STRESS
  stress <- mds$Stress
  cat("\nShephard-Kruskal Stress:\n")
  print(round(stress, 4))
  cat("\n")

  df <- data.frame(
    Disimilaridades = as.vector(distancias),
    Distancias_configuracion = as.vector(distancias_mds),
    Nombres = rep(rownames(distancias), each = nrow(distancias))
  )

  # Calculando la regresión isotónica
  iso_fit <- isoreg(df$Disimilaridades, df$Distancias_configuracion)
  df$iso_fitted <- fitted(iso_fit)

  # Creando el Diagrama de Shepard con ggplot2
  p <- ggplot(df, aes(x = Disimilaridades, y = Distancias_configuracion)) +
      geom_point(color = "#085858", size = 2, aes(text = Nombres)) + 
      geom_line(aes(y = iso_fitted), color = "#55d6cb", linetype = "dotted", group = 1) +
      labs(x = "Disimilaridades", y = "Distancias de configuración", title = "Diagrama de Shepard") +
      theme_minimal()

  shepard_plot <- ggplotly(p, tooltip = "text", width = width, height = height) 

  
  # Calcular el STRESS para diferentes dimensiones
  max_dim <- min(10, nrow(distancias) - 1)
  stress_values <- numeric(max_dim)
  
  for (dim in 1:max_dim) {
    
    mds <- MDS(distancias, method = 'euclidean', OutputDimension = dim, PlotIt = FALSE)
    stress_values[dim] <- mds$Stress
  }
  
  # STRESS vs Dimensión
  p <- ggplot(data = data.frame(Dimensión = 1:max_dim, STRESS = stress_values), aes(x = Dimensión, y = STRESS)) +
    geom_line(color = "#1da59e") +
    geom_point(color = "#085858", size = 3) +
    labs(x = "Dimensión", y = "STRESS", title = "STRESS vs Dimensión") +
    theme_minimal()
  
  stress_plot <- ggplotly(p, width = width, height = height)

  # Crear un data frame con las disimilaridades normalizadas y las distancias ajustadas
  resplot_data <- data.frame(Disimilaridades_normalizadas = as.vector(distancias / max(distancias)),
                            Distancias_configuracion = as.vector(distancias_mds / max(distancias_mds)),
                            Nombres = rep(rownames(distancias), each = nrow(distancias)))

  # Crear la gráfica usando ggplot2
  p_resplot <- ggplot(resplot_data, aes(x = Disimilaridades_normalizadas, y = Distancias_configuracion, text = Nombres)) +
    geom_point(color = "#177070", size = 2) +
    geom_abline(intercept = 0, slope = 1, color = "#55d6cb", linetype = "dashed") +  # Añadir línea de referencia x=y
    labs(x = "Disimilaridades normalizadas", y = "Distancias de configuración", title = "Gráfica de las disimilaridades normalizadas vs las distancias de configuración") +
    theme_minimal()

  # Convertir la gráfica a plotly
  resplot_plotly <- ggplotly(p_resplot, tooltip = "text", width = width, height = height)

  return(list(coordenadas = coordenadas_principales,
              eigenvalores = eigenvalores,
              variabilidad_explicada = variabilidad_explicada,
              variabilidad_acumulada = variabilidad_acumulada,
              stress = stress,
              calculated_stress1 = stress1,
              Grafica = Grafica,
              shepard_plot = shepard_plot,
              stress_plot = stress_plot,
              resplot_plotly = resplot_plotly))
}

# nolint end