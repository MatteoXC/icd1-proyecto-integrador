# Opcional. Ejecutar en la sesión que contiene los objetos de la memoria.
# Mantener el orden de las columnas del modelo para los nombres en español.
local({
  plantilla <- readRDS("shiny/modelo.rds")
  w <- as.data.frame(df_wide)
  casos <- as.data.frame(df_triage)
  m <- as.matrix(mat_final)[w$Patient_ID,colnames(plantilla$m),drop=FALSE]==1
  reglas <- reglas_significativas
  lhs <- arules::LIST(arules::lhs(reglas),decode=TRUE)
  rhs <- arules::LIST(arules::rhs(reglas),decode=TRUE)
  q <- arules::quality(reglas)
  stopifnot(all(lengths(rhs)==1),!anyNA(m),all(unlist(lhs) %in% colnames(m)),
            all(unlist(rhs) %in% colnames(m)),length(lhs)==3347)
  r <- data.frame(rhs=unlist(rhs,use.names=FALSE),conf=q$confidence,n=round(q$support*nrow(m)))
  saveRDS(list(m=m,unidad=w$Hospital_Unit,casos=casos,lhs=lhs,r=r),"modelo_nuevo.rds")
  message("Modelo exportado a modelo_nuevo.rds. El modelo incluido sigue intacto.")
})
