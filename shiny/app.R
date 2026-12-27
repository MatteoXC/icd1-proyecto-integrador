library(shiny)

source("motor.R", local = TRUE)


# 1. Etiquetas y límites del formulario -------------------------------------

# Cada identificador del modelo tiene su propia etiqueta en español.
nombres <- c(
  # Antecedentes
  RF_Hypertension = "Hipertensión",
  RF_Smoking_History = "Tabaquismo",
  RF_Obesity_BMI30 = "Obesidad",
  RF_Diabetes_Mellitus = "Diabetes",
  RF_Atrial_Fibrillation = "Fibrilación auricular",
  RF_Immunosuppression = "Inmunosupresión",
  RF_Chronic_Venous_Stasis = "Estasis venosa crónica",
  RF_History_Asthma_COPD = "Asma o EPOC",
  RF_Chronic_NSAID_Use = "Uso crónico de AINE",
  RF_Prior_Peptic_Ulcer_GI_Bleed = "Úlcera o sangrado digestivo previo",
  
  # Síntomas
  SYM_Chest_Pain_Oppressive = "Dolor torácico opresivo",
  SYM_Left_Arm_Jaw_Radiation = "Irradiación al brazo o mandíbula",
  SYM_Diaphoresis = "Sudoración",
  SYM_Dyspnea = "Disnea",
  SYM_Orthopnea_Paroxysmal = "Ortopnea paroxística",
  SYM_Bilateral_Leg_Edema = "Edema bilateral de piernas",
  SYM_Pleuritic_Chest_Pain = "Dolor torácico pleurítico",
  SYM_Hemoptysis = "Hemoptisis",
  SYM_Sudden_Tachycardia = "Taquicardia súbita",
  SYM_Productive_Cough = "Tos productiva",
  SYM_Chills_Rigors = "Escalofríos",
  SYM_Expiratory_Wheezing = "Sibilancias",
  SYM_Altered_Mental_Status = "Alteración mental",
  SYM_Polyuria_Polydipsia = "Poliuria y polidipsia",
  SYM_Kussmaul_Breathing = "Respiración de Kussmaul",
  SYM_Nausea_Vomiting = "Náuseas o vómitos",
  SYM_Oliguria_Anuria = "Oliguria o anuria",
  SYM_Flank_Lumbar_Pain = "Dolor lumbar",
  SYM_Sudden_Hemiparesis = "Hemiparesia súbita",
  SYM_Aphasia_Dysarthria = "Afasia o disartria",
  SYM_Malar_Rash_Arthralgia = "Erupción malar y artralgia",
  SYM_Active_GI_Bleeding_Melena = "Sangrado digestivo activo",
  SYM_Pulmonary_Crackles_Edema = "Crepitantes o edema pulmonar",
  
  # Pruebas
  LAB_ECG_ST_Elevation = "Elevación de ST",
  LAB_NTproBNP_Elevated = "NT-proBNP elevado",
  LAB_D_Dimer_Positive = "Dímero D positivo",
  LAB_CRP_Elevated = "PCR elevada",
  LAB_Procalcitonin_High = "Procalcitonina alta",
  LAB_Ketones_Metabolic_Acidosis = "Cetonas y acidosis",
  LAB_Hyperkalemia_K_High = "Hiperpotasemia",
  LAB_Brain_CT_Ischemic_Sign = "Signo isquémico en TC",
  LAB_ANA_Anti_dsDNA_Pos = "ANA y anti-ADN positivos",
  LAB_Severe_Thrombocytopenia = "Trombocitopenia grave",
  
  # Diagnósticos
  DX_Acute_Coronary_Syndrome = "Síndrome coronario agudo",
  DX_Decompensated_Heart_Failure = "Insuficiencia cardíaca descompensada",
  DX_Pulmonary_Embolism = "Embolia pulmonar",
  DX_Bacterial_Pneumonia = "Neumonía bacteriana",
  DX_Septic_Shock = "Shock séptico",
  DX_Severe_Bronchospasm_COPD = "Broncoespasmo grave / EPOC",
  DX_Diabetic_Ketoacidosis = "Cetoacidosis diabética",
  DX_Acute_Kidney_Injury = "Lesión renal aguda",
  DX_Cardiorenal_Syndrome = "Síndrome cardiorrenal",
  DX_Acute_Ischemic_Stroke = "Ictus isquémico agudo",
  DX_Systemic_Autoimmune_Lupus = "Lupus sistémico",
  
  # Tratamientos
  REC_Primary_PCI_Catheterization = "Cateterismo e ICP primaria",
  REC_Dual_Antiplatelet_Heparin = "Doble antiagregación y heparina",
  REC_IV_Furosemide_Oxygen = "Furosemida IV y oxígeno",
  REC_CT_Angiogram_Anticoagulation = "Angio-TC y anticoagulación",
  REC_IV_Broad_Spectrum_Antibiotics = "Antibióticos IV de amplio espectro",
  REC_ICU_Norepinephrine_Fluids = "UCI, noradrenalina y fluidos",
  REC_Nebulized_Bronchodilators_Steroids = "Broncodilatadores y corticoides",
  REC_IV_Insulin_Potassium_Protocol = "Insulina IV y potasio",
  REC_Nephrology_Dialysis_Assessment = "Valoración por nefrología y de diálisis",
  REC_Stroke_Unit_IV_Thrombolysis = "Unidad de ictus y trombólisis IV",
  REC_Rheumatology_HighDose_Corticosteroids = "Reumatología y corticoides",
  REC_Avoid_Anticoagulation_IVC_Filter_Endoscopy = "Evitar anticoagulación, filtro de cava y endoscopia",
  REC_Restrict_Fluids_Early_Vasopressors = "Restricción de fluidos y vasopresores precoces"
)

# El orden coincide con el vector 'variables' de escalado.R.
medidas <- c(
  "Edad · años",        "Sistólica · mmHg",
  "Pulso · lpm",        "SpO₂ · %",
  "Temperatura · °C",   "Leucocitos · 10³/µL",
  "Troponina I · ng/L", "Lactato · mmol/L",
  "Creatinina · mg/dL", "Glucosa · mg/dL"
)

minimos <- c(  0,   0,   0,   0, 30,   0,   0,   0,   0,    0)
maximos <- c(130, 300, 300, 100, 45, 100, Inf, Inf, Inf, 1000)


# 2. Componentes reutilizables ---------------------------------------------

panel <- function(...) {
  div(class = "panelx", ...)
}

ficha <- function(titulo, etiquetas, origen) {
  panel(
    div(
      class = "fila",
      h3(titulo),
      span(class = "badge2", origen)
    ),
    
    if (length(etiquetas)) {
      lapply(etiquetas, function(id) {
        div(
          class = "hallazgo",
          strong(nombres[[id]]),
          tags$small(id)
        )
      })
    } else {
      p("Sin propuesta para este perfil.")
    }
  )
}

grupo <- function(prefijo, titulo, paciente) {
  opciones <- flags[startsWith(flags, prefijo)]
  seleccion <- opciones[which(unlist(paciente[opciones]) == 1)]
  
  selectizeInput(
    inputId = prefijo,
    label = titulo,
    choices = setNames(opciones, nombres[opciones]),
    selected = seleccion,
    multiple = TRUE,
    options = list(
      placeholder = "Añadir…",
      plugins = list("remove_button")
    )
  )
}

chips <- function(atributos) {
  if (!length(atributos)) return(p("Sin atributos."))
  
  lapply(atributos, function(id) {
    span(class = "chip", id)
  })
}

indicador <- function(titulo, valor) {
  div(tags$small(titulo), strong(valor))
}


# 3. Interfaz de usuario ---------------------------------------------------

panel_paciente <- tags$aside(
  panel(
    div(
      class = "fila",
      h3("Perfil del paciente"),
      actionLink("reset", "Restablecer")
    ),
    
    selectInput(
      inputId = "caso",
      label = NULL,
      choices = c(casos$Case_ID, "Entrada manual"),
      selected = "TRIAGE_07",
      selectize = FALSE
    ),
    
    p("Puedes editar cualquier caso. Deja en blanco las mediciones desconocidas."),
    uiOutput("formulario")
  )
)

vista_inferencia <- tabPanel(
  "Inferencia",
  uiOutput("salida"),
  
  panel(
    tags$details(
      tags$summary("Cómo se obtiene el resultado"),
      p(paste(
        "FCA busca episodios con todos los atributos activos y obtiene sus etiquetas comunes.",
        "Si faltan diagnósticos o tratamientos, se consultan reglas con confianza mínima del 85 %."
      )),
      p(paste(
        "Los candidatos diagnósticos deben compartir al menos la mitad del perfil y todos sus síntomas comunes.",
        "Se comprueba la compatibilidad de los tratamientos y se aplican los filtros de conflictos."
      )),
      p(paste(
        "Con cinco o más mediciones ausentes se omiten los tratamientos.",
        "Las combinaciones anómalas suspenden ambas propuestas.",
        "Una alerta ausente no garantiza seguridad."
      ))
    )
  ),
  
  uiOutput("atributos")
)

destinos <- c(dxs, recs)

# Componentes del explorador de conocimiento ----

unidades <- c(
  Cardiopulmonary_Unit = "Cardiopulmonar",
  Critical_Care_ICU = "UCI",
  Infectious_Respiratory_Unit = "Infecciosas y respiratorio",
  Metabolic_Renal_Unit = "Metabolismo y riñón",
  Neuro_Autoimmune_Unit = "Neurología y autoinmunidad"
)

paleta <- setNames(c("#086f76", "#bb4e24", "#6851a4", "#2970b8", "#9d3e75"),
                   names(unidades))

etiqueta <- function(ids) {
  texto <- unname(nombres[ids])
  texto[is.na(texto)] <- ids[is.na(texto)]
  texto
}

leyenda <- function(colores) {
  div(class = "claves", lapply(names(colores), function(id) {
    span(tags$i(style = paste0("background:", colores[[id]])), id)
  }))
}

colores_red <- c(
  "Observable" = "#2876bd", "Regla" = "#617485",
  "Diagnóstico" = "#7253a7", "Tratamiento" = "#08776c",
  "Conflicto" = "#bd3b42"
)

vista_reglas <- tabPanel(
  "Reglas y grafo",
  panel(
    h3("Reglas activadas"),
    p("Los filtros cambian esta vista. El motor mantiene su umbral del 85 %."),
    div(
      class = "dos",
      selectInput(
        "destino", "Diagnóstico o tratamiento",
        c("Todos" = "*", setNames(destinos, nombres[destinos])),
        selectize = FALSE
      ),
      selectInput(
        "umbral", "Confianza mínima",
        c("50 %" = ".5", "85 %" = ".85", "100 %" = "1"),
        selected = ".85", selectize = FALSE
      ),
      selectInput(
        "alcance", "Mostrar",
        c("Todas las reglas", "Propuestas finales", "Descartadas por la V2", "Conflictos detectados"),
        selectize = FALSE
      ),
      selectInput(
        "limite", "Máximo de reglas en el grafo",
        c(3, 5, 8, 12), selected = 5, selectize = FALSE
      )
    ),
    uiOutput("cuenta_red"),
    leyenda(colores_red),
    p("Cada color identifica el tipo de nodo. El rojo indica que la V2 retiró el tratamiento por un conflicto. El borde grueso señala una propuesta final."),
    p("Lee de izquierda a derecha. Una regla necesita todos los rasgos conectados a ella. Pulsa un nodo para ver su detalle."),
    div(
      class = "lienzo",
      visNetwork::visNetworkOutput("grafo", height = "495px")
    ),
    div(class = "fila",
        tags$small("Arrastra los nodos o usa la rueda para acercar la vista."),
        actionLink("centrar", "Centrar grafo")),
    uiOutput("detalle_red")
  ),
  panel(uiOutput("lista"))
)

vista_historico <- tabPanel(
  "Histórico",
  panel(
    h3("Episodios similares"),
    p("Jaccard divide los rasgos observables compartidos entre el total de rasgos distintos de ambos perfiles. Los diagnósticos y tratamientos quedan fuera del cálculo."),
    div(
      class = "dos",
      selectInput("unidad", "Unidad hospitalaria",
                  c("Todas" = "*", setNames(names(unidades), unidades)),
                  selectize = FALSE),
      selectInput("tipo", "Selección", c("Más similares", "Solo extensión FCA"),
                  selectize = FALSE)
    ),
    uiOutput("cuenta_vecinos"),
    plotly::plotlyOutput("similitud", height = "510px"),
    leyenda(setNames(paleta, unidades)),
    p("◆ Coincidencia FCA completa · ● Coincidencia parcial. Pulsa un punto o elige un episodio para comparar los perfiles."),
    uiOutput("selector_vecino"),
    uiOutput("comparacion")
  ),
  uiOutput("concepto")
)

ui <- fluidPage(
  lang = "es",
  title = "Simulador de triaje",
  tags$head(
    tags$link(rel = "stylesheet", href = "estilo.css"),
    tags$style(HTML("
      .barra-triaje {background:#112e46;color:white;margin-bottom:18px}
      .barra-triaje h1 {margin:0;padding:16px 0;font-size:clamp(22px,3vw,26px);color:inherit}
      .decision {background:#fff5e0;border-left:4px solid #d39721;padding:12px 15px;margin-top:12px;border-radius:6px}
      .decision.final {background:#e2f5ee;border-color:#08776c}
      .decision.alerta {background:#fce8e7;border-color:#bd3b42}
      .decision.fca {background:#e3efff;border-color:#2876bd}
      .decision small,.scroll small {color:#355266}
      .scroll td:nth-child(4) {min-width:215px;overflow-wrap:anywhere}
      .lienzo {border:1px solid #dce8ee;border-radius:12px;background:#f8fbfd;margin:12px 0}
      .lectura {margin-top:16px;padding:16px;background:#f3f8fa;border-radius:12px;overflow-wrap:anywhere}
      .lectura p {margin:6px 0}
      .lectura details {margin-top:18px}
      .claves {display:flex;gap:8px 14px;flex-wrap:wrap;margin:15px 0;color:#3a5368;font-size:13px}
      .claves i {display:inline-block;width:10px;height:10px;border-radius:50%;margin-right:5px}
      .bloque_perfil .chip {background:#d6f1e9}
      .diferencias .chip {background:#dfeafa;color:#244f79}
      .diferencias .bloque_perfil:last-child .chip {background:#ece6fa;color:#563c82}
      .scroll td:first-child {min-width:60px}
      .scroll td:nth-child(3) {min-width:165px}
      .lienzo .shiny-output-error, #similitud.shiny-output-error {height:auto!important;padding:20px}
      @media(max-width:600px){.diferencias{grid-template-columns:1fr}}
    "))
  ),
  
  tags$header(
    class = "barra-triaje",
    div(class = "marco", h1("Simulador de triaje"))
  ),
  
  div(
    class = "marco",
    p(class = "intro", "Selecciona un caso o crea un perfil para consultar las recomendaciones y explorar episodios similares."),
    
    div(
      class = "layout",
      panel_paciente,
      tags$main(
        uiOutput("resumen"),
        tabsetPanel(
          id = "vista",
          vista_inferencia,
          vista_reglas,
          vista_historico
        )
      )
    )
  )
)


# 4. Servidor y lógica reactiva --------------------------------------------

server <- function(input, output, session) {
  
  # Selección y edición del paciente ----
  
  base <- reactive({
    # El botón Restablecer vuelve a cargar los valores del caso seleccionado.
    input$reset
    
    if (input$caso == "Entrada manual") {
      paciente <- casos[1, ]
      paciente[variables] <- NA_real_
      paciente[flags] <- 0
    } else {
      fila <- match(input$caso, casos$Case_ID)
      paciente <- casos[fila, ]
    }
    
    paciente
  })
  
  output$formulario <- renderUI({
    paciente <- base()
    
    campos <- lapply(seq_along(variables), function(i) {
      numericInput(
        inputId = variables[i],
        label = medidas[i],
        value = paciente[[variables[i]]],
        min = minimos[i],
        max = if (is.finite(maximos[i])) maximos[i] else NA,
        step = if (i %in% 5:10) 0.01 else 1
      )
    })
    
    tagList(
      div(class = "dos medidas", campos),
      grupo("RF_",  "Antecedentes", paciente),
      grupo("SYM_", "Síntomas", paciente),
      grupo("LAB_", "Pruebas positivas", paciente)
    )
  })
  
  # Inferencia compartida por las tres pestañas ----
  
  actual <- reactive({
    valores <- vapply(variables, function(id) {
      valor <- input[[id]]
      if (length(valor)) as.numeric(valor) else NA_real_
    }, numeric(1))
    
    en_rango <- is.na(valores) | (valores >= minimos & valores <= maximos)
    validate(need(
      all(en_rango),
      "Medición fuera del rango del simulador. Revisa los valores."
    ))
    
    escalado <- escalar(as.data.frame(as.list(valores)))
    activos <- c(
      input$RF_,
      input$SYM_,
      input$LAB_,
      colnames(escalado)[which(escalado[1, ])]
    )
    
    resultado <- inferir(intersect(obs, activos), sum(is.na(valores)))
    
    originales <- as.numeric(base()[1, variables])
    resultado$editado <- !isTRUE(all.equal(unname(valores), originales)) ||
      !setequal(activos, perfil(base()))
    
    resultado
  }) |> debounce(170)
  
  # Indicadores y propuestas del motor ----
  
  output$resumen <- renderUI({
    s <- actual()
    
    div(
      class = "indicadores",
      indicador("Rasgos activos", length(s$b)),
      indicador("Coincidencias FCA", length(s$ext)),
      indicador("Reglas activadas", length(s$activas))
    )
  })
  
  output$salida <- renderUI({
    s <- actual()
    
    tagList(
      div(
        class = "estado",
        input$caso,
        if (s$editado) " · editado" else "",
        "  /  Motor híbrido V2"
      ),
      
      if (length(s$alertas)) {
        div(
          class = if (s$anomalia) "riesgo rojo" else "riesgo",
          strong("Avisos del modelo"),
          lapply(s$alertas, div)
        )
      },
      
      ficha("Diagnósticos", s$dx, s$od),
      ficha("Tratamientos propuestos", s$rec, s$ot)
    )
  })
  
  output$atributos <- renderUI({
    panel(
      tags$details(
        tags$summary("Atributos de entrada"),
        chips(actual()$b)
      )
    )
  })
  
  # Explorador de reglas ----
  
  # El grafo y la tabla leen los motivos registrados por el motor.
  conflictos <- reactive({
    decisiones <- actual()$decisiones
    names(Filter(function(d) d$titulo == "Descartada por conflicto", decisiones))
  })
  
  reglas_filtradas <- reactive({
    s <- actual()
    ids <- s$activas
    ids <- ids[r$conf[ids] >= as.numeric(input$umbral)]
    
    if (input$destino != "*") {
      ids <- ids[r$rhs[ids] == input$destino]
    }
    
    if (input$alcance == "Propuestas finales") {
      ids <- ids[r$rhs[ids] %in% c(s$dx, s$rec) & r$conf[ids] >= umbral_v2]
    }
    
    if (input$alcance == "Descartadas por la V2") {
      ids <- ids[!r$rhs[ids] %in% c(s$dx, s$rec)]
    }
    
    if (input$alcance == "Conflictos detectados") {
      ids <- ids[r$rhs[ids] %in% conflictos()]
    }
    
    ids[order(-r$conf[ids], -r$n[ids], ids)]
  })
  
  # Alternamos destinos para que el más frecuente no ocupe todo el grafo.
  reglas_visibles <- reactive({
    ids <- reglas_filtradas()
    if (!length(ids)) return(integer())
    
    ronda <- ave(seq_along(ids), r$rhs[ids], FUN = seq_along)
    head(ids[order(ronda, seq_along(ids))], as.integer(input$limite))
  })
  
  output$cuenta_red <- renderUI({
    h4(paste(length(reglas_visibles()), "reglas visibles de",
             length(reglas_filtradas()), "filtradas"))
  })
  
  estado_destino <- function(id, s) {
    d <- s$decisiones[[id]]
    paste(d$titulo, d$texto, sep = " · ")
  }
  
  explicar <- function(id, s, i = NULL) {
    d <- s$decisiones[[id]]
    div(
      class = paste("decision", d$tipo),
      strong(d$titulo),
      p(d$texto),
      if (!is.null(i)) tags$small(explicar_regla(i, s))
    )
  }
  
  metricas <- function(i) {
    sprintf("Confianza %.1f %% · Soporte %.2f %% · Lift %.2f · %d casos",
            100 * r$conf[i], 100 * r$n[i] / nrow(m), r$lift[i], r$n[i])
  }
  
  output$grafo <- visNetwork::renderVisNetwork({
    ids <- reglas_visibles()
    validate(need(length(ids) > 0, "Sin reglas para esta selección. Prueba otro filtro."))
    s <- actual()
    rasgos <- unique(unlist(ante[ids], use.names = FALSE))
    metas <- unique(r$rhs[ids])
    claves <- paste0("R", ids)
    
    # Posiciones iniciales estables para las tres columnas de nodos.
    altura <- max(350, 78 * (length(rasgos) - 1), 92 * (length(ids) - 1))
    posiciones <- function(n) {
      if (n == 1) return(0)
      seq(-altura / 2, altura / 2, length.out = n)
    }
    envolver <- function(x) {
      vapply(x, function(t) paste(strwrap(t, 24), collapse = "\n"), character(1))
    }
    categorias <- c(
      rep("Observable", length(rasgos)),
      rep("Regla", length(ids)),
      ifelse(metas %in% conflictos(), "Conflicto",
             ifelse(metas %in% dxs, "Diagnóstico", "Tratamiento"))
    )
    
    nodos <- data.frame(
      id = c(rasgos, claves, metas),
      label = c(envolver(etiqueta(rasgos)), claves, envolver(etiqueta(metas))),
      title = c(
        rasgos,
        paste0(claves, " · ", metricas(ids)),
        vapply(metas, function(y) estado_destino(y, s), character(1))
      ),
      x = rep(c(-285, 0, 285), c(length(rasgos), length(ids), length(metas))),
      y = c(posiciones(length(rasgos)), posiciones(length(ids)), posiciones(length(metas))),
      shape = ifelse(categorias == "Regla", "ellipse", "box"),
      color = unname(colores_red[categorias]),
      borderWidth = ifelse(c(rasgos, claves, metas) %in% c(s$dx, s$rec), 4, 1)
    )
    
    enlaces <- rbind(
      data.frame(from = unlist(ante[ids], use.names = FALSE),
                 to = rep(claves, lengths(ante[ids]))),
      data.frame(from = claves, to = r$rhs[ids])
    )
    
    visNetwork::visNetwork(nodos, enlaces, width = "100%") |>
      visNetwork::visNodes(
        font = list(color = "#ffffff", size = 16, face = "Arial"),
        margin = 10
      ) |>
      visNetwork::visEdges(
        arrows = "to", smooth = FALSE, width = 1.5,
        color = list(color = "#93aaba", highlight = "#00665b")
      ) |>
      visNetwork::visPhysics(enabled = FALSE) |>
      visNetwork::visInteraction(hover = TRUE, tooltipDelay = 100, dragNodes = TRUE) |>
      visNetwork::visEvents(click = "function(p) {
        Shiny.setInputValue('nodo', p.nodes.length ? p.nodes[0] : '', {priority:'event'});
      }")
  })
  
  observeEvent(input$centrar, {
    req(length(reglas_visibles()))
    visNetwork::visNetworkProxy("grafo") |> visNetwork::visFit()
  })
  
  output$detalle_red <- renderUI({
    ids <- reglas_visibles()
    if (!length(ids)) return(NULL)
    nodo <- input$nodo
    
    if (length(nodo) && nodo %in% r$rhs[ids]) {
      return(div(class = "lectura", strong(etiqueta(nodo)), p(nodo),
                 explicar(nodo, actual())))
    }
    
    if (length(nodo) && nodo %in% unlist(ante[ids])) {
      relacionadas <- ids[vapply(ante[ids], function(x) nodo %in% x, logical(1))]
      return(div(class = "lectura", strong(etiqueta(nodo)), p(nodo),
                 chips(paste0("R", relacionadas))))
    }
    
    i <- if (length(nodo) && nodo %in% paste0("R", ids)) {
      as.integer(sub("^R", "", nodo))
    } else ids[1]
    
    div(
      class = "lectura",
      strong(paste0("R", i, " · ", etiqueta(r$rhs[i]))),
      p(metricas(i)),
      chips(ante[[i]]),
      p("→ ", r$rhs[i]),
      explicar(r$rhs[i], actual(), i)
    )
  })
  
  output$lista <- renderUI({
    ids <- reglas_filtradas()
    if (!length(ids)) return(NULL)
    
    s <- actual()
    columnas <- c("ID", "Antecedente", "Consecuente", "Decisión sobre la etiqueta",
                  "Conf.", "Soporte", "Lift", "Casos")
    
    filas <- lapply(ids, function(i) {
      celdas <- c(
        paste0("R", i),
        r$texto[i],
        r$rhs[i],
        sprintf("%.1f%%", 100 * r$conf[i]),
        sprintf("%.2f%%", 100 * r$n[i] / nrow(m)),
        round(r$lift[i], 2),
        r$n[i]
      )
      
      id <- r$rhs[i]
      tags$tr(
        lapply(celdas[1:3], tags$td),
        tags$td(
          tags$details(
            tags$summary(s$decisiones[[id]]$titulo),
            p(s$decisiones[[id]]$texto),
            tags$small(explicar_regla(i, s))
          )
        ),
        lapply(celdas[4:7], tags$td)
      )
    })
    
    tagList(
      h4(paste(length(ids), "reglas en la selección")),
      p("Despliega la decisión para consultar el motivo y el papel de cada regla."),
      div(
        class = "scroll",
        tags$table(
          tags$thead(tags$tr(lapply(columnas, tags$th))),
          tags$tbody(filas)
        )
      )
    )
  })
  
  # Histórico y comparación de episodios ----
  
  vecinos <- reactive({
    s <- actual()
    unidad <- input$unidad == "*" | datos$unidad == input$unidad
    ids <- which(s$jaccard > 0 & unidad)
    
    if (input$tipo == "Solo extensión FCA") {
      ids <- intersect(ids, s$ext)
    }
    
    ids[order(-s$jaccard[ids], ids)]
  })
  
  visibles <- reactive(head(vecinos(), 20))
  
  output$cuenta_vecinos <- renderUI({
    h4(paste("Mostrando", length(visibles()), "de", length(vecinos()), "episodios"))
  })
  
  output$similitud <- plotly::renderPlotly({
    s <- actual()
    ids <- visibles()
    validate(need(length(ids) > 0, "Sin coincidencias para esta selección."))
    
    pacientes <- rownames(m)[ids]
    unidades_ids <- datos$unidad[ids]
    comunes_n <- rowSums(m[ids, s$b, drop = FALSE])
    union_n <- totales[ids] + length(s$b) - comunes_n
    en_fca <- ids %in% s$ext
    
    resumen_etiquetas <- function(i, columnas) {
      ids_activos <- columnas[m[i, columnas]]
      if (!length(ids_activos)) return("Sin registro")
      paste(etiqueta(ids_activos), collapse = "<br>")
    }
    
    texto <- paste0(
      "<b>", pacientes, "</b> · ", unidades[unidades_ids],
      "<br>Jaccard ", sprintf("%.1f %%", 100 * s$jaccard[ids]),
      "<br>", comunes_n, " rasgos compartidos de ", union_n,
      "<br>", ifelse(en_fca, "Pertenece a la extensión FCA", "Coincidencia parcial"),
      "<br><b>Diagnósticos históricos</b><br>",
      vapply(ids, resumen_etiquetas, character(1), columnas = dxs),
      "<br><b>Tratamientos registrados</b><br>",
      vapply(ids, resumen_etiquetas, character(1), columnas = recs)
    )
    
    plotly::plot_ly(
      x = unname(100 * s$jaccard[ids]), y = pacientes,
      type = "scatter", mode = "markers", source = "historico",
      customdata = pacientes, text = texto, hoverinfo = "text",
      marker = list(
        size = 13, color = unname(paleta[unidades_ids]),
        symbol = ifelse(en_fca, "diamond", "circle"),
        line = list(color = "#ffffff", width = 1)
      )
    ) |>
      plotly::layout(
        margin = list(l = 92, r = 18, t = 10, b = 50),
        font = list(family = "Arial", color = "#29465b"),
        xaxis = list(title = "Similitud de Jaccard", range = c(-2, 103),
                     ticksuffix = "%", dtick = 20, gridcolor = "#e0eaf0"),
        yaxis = list(title = "", type = "category", categoryorder = "array",
                     categoryarray = rev(pacientes), gridcolor = "#eef3f6",
                     showgrid = TRUE, tickfont = list(size = 11)),
        hovermode = "closest", hoverlabel = list(align = "left"), showlegend = FALSE
      ) |>
      plotly::config(displaylogo = FALSE, displayModeBar = FALSE, responsive = TRUE) |>
      htmlwidgets::onRender("function(el) {
        el.on('plotly_click', function(e) {
          Shiny.setInputValue('punto', e.points[0].customdata, {priority:'event'});
        });
      }")
  })
  
  output$selector_vecino <- renderUI({
    ids <- visibles()
    if (!length(ids)) return(NULL)
    opciones <- rownames(m)[ids]
    selectInput("vecino", "Comparar con", opciones, selectize = FALSE)
  })
  
  observeEvent(input$punto, {
    if (input$punto %in% rownames(m)[visibles()]) {
      updateSelectInput(session, "vecino", selected = input$punto)
    }
  })
  
  output$comparacion <- renderUI({
    s <- actual()
    ids <- visibles()
    if (!length(ids)) return(NULL)
    
    i <- ids[1]
    if (length(input$vecino) && input$vecino %in% rownames(m)[ids]) {
      i <- match(input$vecino, rownames(m))
    }
    
    historico <- obs[m[i, obs]]
    ambos <- intersect(s$b, historico)
    solo_actual <- setdiff(s$b, historico)
    solo_historico <- setdiff(historico, s$b)
    etiquetas <- destinos[m[i, destinos]]
    
    bloque <- function(titulo, atributos) {
      div(
        class = "bloque_perfil",
        h4(paste0(titulo, " (", length(atributos), ")")),
        if (length(atributos)) {
          lapply(atributos, function(id) {
            span(class = "chip", title = id, etiqueta(id))
          })
        } else p("Ninguno")
      )
    }
    
    div(
      class = "lectura",
      h3(paste(input$caso, "y", rownames(m)[i])),
      p(unidades[[datos$unidad[i]]], " · ",
        if (i %in% s$ext) "Extensión FCA" else "Coincidencia parcial"),
      strong(sprintf("Jaccard = %d / %d = %.1f %%",
                     length(ambos), length(union(s$b, historico)), 100 * s$jaccard[i])),
      bloque("Compartidos", ambos),
      div(class = "dos diferencias",
          bloque("Solo en triaje", solo_actual),
          bloque("Solo en el histórico", solo_historico)),
      tags$details(
        tags$summary("Diagnósticos y tratamientos del episodio histórico"),
        p("Etiquetas registradas en este episodio. No intervienen en la similitud."),
        chips(etiquetas)
      )
    )
  })
  
  output$concepto <- renderUI({
    s <- actual()
    
    panel(
      h3("Concepto formal del perfil"),
      p("Cierre en el histórico completo, independiente del filtro de unidad."),
      
      if (!length(s$ext)) {
        p("Sin extensión no se infieren etiquetas exactas.")
      } else {
        chips(s$cierre)
      }
    )
  })
}


# 5. Arranque de la aplicación ---------------------------------------------

shinyApp(ui, server)
