resolver_conflictos <- function(
    paciente, diagnosticos, tratamientos) {
  
  activos <- names(paciente)[paciente == 1]
  
  alertas <- character(0)
  motivos <- list()
  bloquear <- function(ids, motivo) {
    for (id in ids) motivos[[id]] <<- c(motivos[[id]], motivo)
    tratamientos <<- setdiff(tratamientos, ids)
    alertas <<- c(alertas, motivo)
  }
  
  # Conflicto 1: riesgo de sangrado
  if (any(c(
    "SYM_Active_GI_Bleeding_Melena",
    "LAB_Severe_Thrombocytopenia"
  ) %in% activos)) {
    
    bloquear(
      c(
        "REC_Dual_Antiplatelet_Heparin",
        "REC_CT_Angiogram_Anticoagulation",
        "REC_Stroke_Unit_IV_Thrombolysis"
      ),
      "Riesgo de sangrado. Revisión necesaria."
    )
  }
  
  # Conflicto 2: hemoptisis
  if ("SYM_Hemoptysis" %in% activos) {
    
    bloquear(
      "REC_CT_Angiogram_Anticoagulation",
      "Hemoptisis. Revisar anticoagulación."
    )
  }
  
  # Conflicto 3: administración de fluidos
  if (all(c(
    "DX_Septic_Shock",
    "DX_Decompensated_Heart_Failure"
  ) %in% diagnosticos)) {
    
    bloquear(
      c(
        "REC_ICU_Norepinephrine_Fluids",
        "REC_IV_Furosemide_Oxygen"
      ),
      "Conflicto en la administración de fluidos."
    )
  }
  
  list(
    tratamientos = tratamientos,
    alertas = alertas,
    motivos = motivos
  )
}

# Datos de solo lectura, compartidos por las sesiones.
source("escalado.R", local=TRUE)
datos <- readRDS("modelo.rds")
m <- datos$m
casos <- datos$casos
r <- datos$r
ante <- datos$lhs
dxs <- grep("^DX_",colnames(m),value=TRUE)
recs <- grep("^REC_",colnames(m),value=TRUE)
flags <- grep("^(SYM|LAB|RF)_",colnames(m),value=TRUE)
obs <- setdiff(colnames(m),c(dxs,recs))
totales <- rowSums(m[,obs])
comunes <- function(i) {
  if (!length(i)) return(character())
  colnames(m)[colSums(m[i,,drop=FALSE])==length(i)]
}
perfiles <- setNames(lapply(dxs,function(x)
  grep("^(SYM|LAB)_",comunes(which(m[,x])),value=TRUE)),dxs)
requisitos <- setNames(lapply(recs,function(x)
  intersect(dxs,comunes(which(m[,x])))),recs)
r$lift <- r$conf / colMeans(m)[r$rhs]
r$texto <- vapply(ante,paste,character(1),collapse=" + ")
# Una regla se activa si no le falta ningún antecedente.
incidencia <- t(vapply(ante,function(a) obs %in% a,logical(length(obs))))
colnames(incidencia) <- obs
stopifnot(all(rowSums(incidencia)==lengths(ante)))
perfil <- function(d) {
  z <- escalar(d)
  c(flags[which(unlist(d[flags])==1)],colnames(z)[which(z[1,])])
}

# La explicación se guarda en la misma rama que toma la decisión.
umbral_v2 <- 0.85
alternativas <- list(
  REC_IV_Broad_Spectrum_Antibiotics = c("DX_Bacterial_Pneumonia", "DX_Septic_Shock"),
  REC_Avoid_Anticoagulation_IVC_Filter_Endoscopy = c(
    "DX_Pulmonary_Embolism", "DX_Acute_Coronary_Syndrome", "DX_Acute_Ischemic_Stroke"
  )
)

inferir <- function(b, ausentes) {
  inter <- rowSums(m[, b, drop = FALSE])
  ext <- if (length(b)) which(inter == length(b)) else integer()
  n <- length(ext)
  cierre <- comunes(ext)
  activas <- which(rowSums(incidencia[, setdiff(obs, b), drop = FALSE]) == 0)
  a <- r[activas, ]
  simples <- intersect(dxs, a$rhs[a$conf == 1 & lengths(ante[activas]) == 1])
  anomalia <- length(simples) >= 2 &&
    !any(rowSums(m[, simples, drop = FALSE]) == length(simples))
  
  avisos <- character()
  if (ausentes > 0) avisos <- paste("Variables numéricas ausentes:", ausentes)
  dx <- rec <- character()
  od <- ot <- "FCA exacto"
  decisiones <- list()
  registrar <- function(id, titulo, texto, tipo = "omitida") {
    decisiones[[id]] <<- list(titulo = titulo, texto = texto, tipo = tipo)
  }
  salida <- function() list(
    dx = dx, rec = rec, od = if (length(dx)) od else "Abstención",
    ot = if (length(rec)) ot else "Abstención", alertas = avisos,
    anomalia = anomalia, ext = ext, cierre = cierre, activas = activas, b = b,
    jaccard = inter / pmax(1, totales + length(b) - inter),
    decisiones = decisiones
  )
  
  if (anomalia || !length(b)) {
    avisos <- c(avisos, if (anomalia) {
      "Posible anomalía. Combinación sin precedentes en el histórico. Revisar registro."
    } else "Sin atributos activos para inferir.")
    for (id in unique(a$rhs)) {
      registrar(id, "Abstención por posible anomalía",
                paste("Ningún episodio reúne estos diagnósticos inferidos individualmente:",
                      paste(simples, collapse = ", ")), "alerta")
    }
    return(salida())
  }
  
  # El cierre se consulta por separado para diagnósticos y tratamientos.
  rama <- function(grupo, exactas, nombre) {
    for (id in intersect(grupo, union(a$rhs, exactas))) {
      if (id %in% exactas) {
        registrar(id, "Incluida por FCA", sprintf(
          "La etiqueta aparece en todos los episodios compatibles (%d). La V2 la obtuvo del cierre.", n
        ), "final")
      } else if (length(exactas)) {
        casos_fca <- if (n == 1) "el único paciente compatible" else
          paste("los", n, "pacientes compatibles")
        propuesta <- if (nombre == "diagnósticos") "diagnóstico" else "tratamiento"
        registrar(id, "Descartada por prioridad de FCA", paste0(
          "Como FCA ya encontró ", paste(exactas, collapse = ", "),
          " en ", casos_fca, ", la V2 no añadió el ", propuesta,
          " que propone esta regla."
        ), "fca")
      } else if (max(a$conf[a$rhs == id]) < umbral_v2) {
        registrar(id, "Confianza insuficiente", sprintf(
          "La mayor confianza para esta etiqueta es del %.2f %%. La V2 exige al menos el 85 %%.",
          100 * max(a$conf[a$rhs == id])
        ))
      }
    }
  }
  
  candidatos <- unique(a$rhs[a$conf >= umbral_v2])
  dx <- intersect(dxs, cierre)
  rama(dxs, dx, "diagnósticos")
  if (!length(dx)) {
    od <- "Reglas + FCA"
    for (id in intersect(dxs, candidatos)) {
      perfil_dx <- perfiles[[id]]
      faltan <- setdiff(grep("^SYM_", perfil_dx, value = TRUE), b)
      k <- sum(perfil_dx %in% b)
      total <- length(perfil_dx)
      resumen <- sprintf("Coinciden %d de %d rasgos del perfil.", k, total)
      if (!total || k / total < .5) {
        registrar(id, "Compatibilidad insuficiente",
                  paste(resumen, "Se exige al menos el 50 % de un perfil con evidencia."))
      } else if (length(faltan)) {
        registrar(id, "Faltan síntomas comunes", paste(
          resumen, "Síntomas sin registrar en el perfil actual:", paste(faltan, collapse = ", ")))
      } else {
        dx <- c(dx, id)
        registrar(id, "Incluida por reglas y FCA",
                  paste(resumen, "Se cumplen todos los síntomas comunes."), "final")
      }
    }
  }
  
  if (!length(dx)) {
    avisos <- c(avisos, "Evidencia insuficiente.")
    for (id in intersect(recs, a$rhs)) {
      registrar(id, "Sin diagnóstico seleccionado",
                "La V2 requiere al menos un diagnóstico antes de evaluar tratamientos.")
    }
  } else {
    rec <- intersect(recs, cierre)
    rama(recs, rec, "tratamientos")
    if (!length(rec)) {
      ot <- "Reglas + FCA"
      for (id in intersect(recs, candidatos)) {
        opciones <- alternativas[[id]]
        necesarios <- if (length(opciones)) opciones else requisitos[[id]]
        coincide <- intersect(necesarios, dx)
        valido <- if (length(opciones)) length(coincide) > 0 else
          length(necesarios) > 0 && all(necesarios %in% dx)
        
        if (valido) {
          rec <- c(rec, id)
          registrar(id, "Incluida por reglas y FCA", paste(
            "Diagnósticos que respaldan la propuesta:", paste(coincide, collapse = ", ")), "final")
        } else {
          registrar(id, "Falta el diagnóstico requerido", paste(
            if (length(opciones)) "Se requiere al menos uno de estos diagnósticos:" else
              "Faltan los siguientes diagnósticos:",
            paste(setdiff(necesarios, dx), collapse = ", ")))
        }
      }
    }
    if (n > 0 && n < 5 && "FCA exacto" %in% c(od, ot)) {
      avisos <- c(avisos, paste("Escaso respaldo histórico. Episodios compatibles:", n))
    }
  }
  
  # Solo se atribuye un conflicto si este paso retiró realmente la propuesta.
  paciente <- setNames(as.integer(obs %in% b), obs)
  conflicto <- resolver_conflictos(paciente, dx, rec)
  for (id in setdiff(rec, conflicto$tratamientos)) {
    registrar(id, "Descartada por conflicto", paste(
      "La V2 había seleccionado la propuesta.",
      paste(conflicto$motivos[[id]], collapse = " ")), "alerta")
  }
  rec <- conflicto$tratamientos
  avisos <- c(avisos, conflicto$alertas)
  
  if (ausentes >= 5) {
    for (id in rec) {
      registrar(id, "Información incompleta", sprintf(
        "Faltan %d de 10 mediciones. Con cinco o más ausencias la V2 retira las propuestas de tratamiento.",
        ausentes), "alerta")
    }
    rec <- character()
    avisos <- c(avisos, "Información incompleta. Tratamiento pendiente.")
  }
  salida()
}

# Una misma etiqueta puede aparecer en varias reglas con distinta confianza.
explicar_regla <- function(i, s) {
  id <- r$rhs[i]
  d <- s$decisiones[[id]]
  if (s$anomalia) return("La V2 detuvo la inferencia al detectar una posible anomalía.")
  if (id %in% recs && !length(s$dx)) return("Sin diagnóstico, la V2 no evaluó esta regla terapéutica.")
  if (d$tipo == "fca") return(NULL)
  if (length(intersect(s$cierre, if (id %in% dxs) dxs else recs))) {
    return("El paciente cumple el antecedente. La decisión procede del cierre de FCA.")
  }
  if (r$conf[i] < umbral_v2) return("Esta regla no alcanza el 85 % de confianza exigido por la V2.")
  "Esta regla alcanza el 85 % de confianza y aporta la etiqueta como candidata."
}
