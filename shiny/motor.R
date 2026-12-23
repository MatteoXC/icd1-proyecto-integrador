resolver_conflictos <- function(
    paciente, diagnosticos, tratamientos) {

  activos <- names(paciente)[paciente == 1]

  alertas <- character(0)

  # Conflicto 1: riesgo de sangrado
  if (any(c(
    "SYM_Active_GI_Bleeding_Melena",
    "LAB_Severe_Thrombocytopenia"
  ) %in% activos)) {

    tratamientos <- setdiff(
      tratamientos,
      c(
        "REC_Dual_Antiplatelet_Heparin",
        "REC_CT_Angiogram_Anticoagulation",
        "REC_Stroke_Unit_IV_Thrombolysis"
      )
    )

    alertas <- c(
      alertas,
      "Riesgo de sangrado. Revisión necesaria."
    )
  }

  # Conflicto 2: hemoptisis
  if ("SYM_Hemoptysis" %in% activos) {

    tratamientos <- setdiff(
      tratamientos,
      "REC_CT_Angiogram_Anticoagulation"
    )

    alertas <- c(
      alertas,
      "Hemoptisis. Revisar anticoagulación."
    )
  }

  # Conflicto 3: administración de fluidos
  if (all(c(
    "DX_Septic_Shock",
    "DX_Decompensated_Heart_Failure"
  ) %in% diagnosticos)) {

    tratamientos <- setdiff(
      tratamientos,
      c(
        "REC_ICU_Norepinephrine_Fluids",
        "REC_IV_Furosemide_Oxygen"
      )
    )

    alertas <- c(
      alertas,
      "Conflicto en la administración de fluidos."
    )
  }

  list(
    tratamientos = tratamientos,
    alertas = alertas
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

inferir <- function(b, ausentes) {
  inter <- rowSums(m[,b,drop=FALSE])
  ext <- if(length(b)) which(inter==length(b)) else integer()
  n <- length(ext)
  cierre <- comunes(ext)
  activas <- which(rowSums(incidencia[,setdiff(obs,b),drop=FALSE])==0)
  a <- r[activas,]
  simples <- intersect(dxs, a$rhs[a$conf==1 & lengths(ante[activas])==1])
  anomalia <- length(simples)>=2 && !any(rowSums(m[,simples,drop=FALSE])==length(simples))
  avisos <- character()
  if(ausentes>0) avisos <- paste("Variables numéricas ausentes:",ausentes)
  dx <- rec <- character()
  od <- ot <- "FCA exacto"
  salida <- function() list(dx=dx,rec=rec,od=if(length(dx)) od else "Abstención",
    ot=if(length(rec)) ot else "Abstención",alertas=avisos,anomalia=anomalia,
    ext=ext,cierre=cierre,activas=activas,b=b,
    jaccard=inter/pmax(1,totales+length(b)-inter))
  if(anomalia || !length(b)){
    avisos <- c(avisos,if(anomalia) "Posible anomalía. Combinación sin precedentes en el histórico. Revisar registro." else "Sin atributos activos para inferir.")
    return(salida())
  }
  candidatos <- unique(a$rhs[a$conf>=.85])
  dx <- intersect(dxs,cierre)
  if(!length(dx)){
    od <- "Reglas + FCA"
    dx <- Filter(function(x){
      p <- perfiles[[x]]
      length(p)>0 && mean(p %in% b)>=.5 && all(grep("^SYM_",p,value=TRUE) %in% b)
    },intersect(dxs,candidatos))
  }
  if(!length(dx)) avisos <- c(avisos,"Evidencia insuficiente.")
  if(length(dx)){
    rec <- intersect(recs,cierre)
    if(!length(rec)){
      ot <- "Reglas + FCA"
      rec <- Filter(function(x){
        if(x=="REC_IV_Broad_Spectrum_Antibiotics")
          return(any(dx %in% c("DX_Bacterial_Pneumonia","DX_Septic_Shock")))
        if(x=="REC_Avoid_Anticoagulation_IVC_Filter_Endoscopy")
          return(any(dx %in% c("DX_Pulmonary_Embolism","DX_Acute_Coronary_Syndrome","DX_Acute_Ischemic_Stroke")))
        length(requisitos[[x]])>0 && all(requisitos[[x]] %in% dx)
      },intersect(recs,candidatos))
    }
    if(n>0 && n<5 && "FCA exacto" %in% c(od,ot))
      avisos <- c(avisos,paste("Escaso respaldo histórico. Episodios compatibles:",n))
  }
  conflicto <- resolver_conflictos(setNames(as.integer(obs %in% b),obs),dx,rec)
  rec <- conflicto$tratamientos
  avisos <- c(avisos,conflicto$alertas)
  if(ausentes>=5){
    rec <- character()
    avisos <- c(avisos,"Información incompleta. Tratamiento pendiente.")
  }
  salida()
}
