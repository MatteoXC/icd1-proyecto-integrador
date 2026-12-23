# Ejecutar desde la carpeta que contiene shiny/ y referencia.csv
local({
  ref <- read.csv("referencia.csv")
  anterior <- setwd("shiny")
  on.exit(setwd(anterior))
  source("motor.R",local=TRUE)
  igual <- function(x,y) setequal(x,setdiff(strsplit(y,", ",fixed=TRUE)[[1]],"-"))
  stopifnot(identical(casos$Case_ID,ref$Caso),nrow(casos)==15,nrow(r)==3347)
  for(i in seq_len(nrow(casos))){
    d <- casos[i,]
    s <- inferir(perfil(d),sum(is.na(d[variables])))
    stopifnot(length(s$ext)==ref$Coincidencias[i],igual(s$dx,ref$DX_V2[i]),
              igual(s$rec,ref$REC_V2[i]),s$anomalia==(i %in% 14:15))
    message(d$Case_ID," OK")
  }
  # Comprobar soporte y confianza de cada regla contra la matriz.
  for(i in seq_len(nrow(r))){
    f <- rowSums(m[,ante[[i]],drop=FALSE])==length(ante[[i]])
    n <- sum(f & m[,r$rhs[i]])
    stopifnot(n==r$n[i],abs(n/sum(f)-r$conf[i])<1e-10)
  }
  message("Verificados 15 casos y 3.347 reglas.")
})
