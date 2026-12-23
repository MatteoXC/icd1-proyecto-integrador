library(shiny)
source("motor.R",local=TRUE)

nombres <- setNames(strsplit(paste0(
"Hipertensión|Tabaquismo|Obesidad|Diabetes|Fibrilación auricular|Inmunosupresión|Estasis venosa crónica|Asma o EPOC|Uso crónico de AINE|Úlcera o sangrado digestivo previo|",
"Dolor torácico opresivo|Irradiación al brazo o mandíbula|Sudoración|Disnea|Ortopnea paroxística|Edema bilateral de piernas|Dolor torácico pleurítico|Hemoptisis|Taquicardia súbita|Tos productiva|Escalofríos|Sibilancias|Alteración mental|Poliuria y polidipsia|Respiración de Kussmaul|Náuseas o vómitos|Oliguria o anuria|Dolor lumbar|Hemiparesia súbita|Afasia o disartria|Erupción malar y artralgia|Sangrado digestivo activo|Crepitantes o edema pulmonar|",
"Elevación de ST|NT-proBNP elevado|Dímero D positivo|PCR elevada|Procalcitonina alta|Cetonas y acidosis|Hiperpotasemia|Signo isquémico en TC|ANA y anti-ADN positivos|Trombocitopenia grave|",
"Síndrome coronario agudo|Insuficiencia cardíaca descompensada|Embolia pulmonar|Neumonía bacteriana|Shock séptico|Broncoespasmo grave / EPOC|Cetoacidosis diabética|Lesión renal aguda|Síndrome cardiorrenal|Ictus isquémico agudo|Lupus sistémico|",
"Cateterismo e ICP primaria|Doble antiagregación y heparina|Furosemida IV y oxígeno|Angio-TC y anticoagulación|Antibióticos IV de amplio espectro|UCI, noradrenalina y fluidos|Broncodilatadores y corticoides|Insulina IV y potasio|Valoración por nefrología y de diálisis|Unidad de ictus y trombólisis IV|Reumatología y corticoides|Evitar anticoagulación, filtro de cava y endoscopia|Restricción de fluidos y vasopresores precoces"),"|",fixed=TRUE)[[1]],c(flags,dxs,recs))
medidas <- c("Edad · años","Sistólica · mmHg","Pulso · lpm","SpO₂ · %","Temperatura · °C","Leucocitos · 10³/µL","Troponina I · ng/L","Lactato · mmol/L","Creatinina · mg/dL","Glucosa · mg/dL")
maximos <- c(130,300,300,100,45,100,Inf,Inf,Inf,1000)
minimos <- c(0,0,0,0,30,0,0,0,0,0)
panel <- function(...) div(class="panelx",...)
ficha <- function(titulo,x,origen) panel(
  div(class="fila",h3(titulo),span(class="badge2",origen)),
  if(length(x)) lapply(x,function(y) div(class="hallazgo",strong(nombres[[y]]),tags$small(y)))
  else p("Sin propuesta para este perfil."))
grupo <- function(prefijo,titulo,d){
  f <- flags[startsWith(flags,prefijo)]
  selectizeInput(prefijo,titulo,setNames(f,nombres[f]),selected=f[which(unlist(d[f])==1)],
                 multiple=TRUE,options=list(placeholder="Añadir…",plugins=list("remove_button")))
}
ui <- fluidPage(lang="es",title="Pulso · Simulador de triaje",
  tags$head(tags$link(rel="stylesheet",href="estilo.css")),
  tags$header(div(class="marco fila",
    div(class="marca",HTML('<svg width="43" height="32" viewBox="0 0 43 32" aria-hidden="true"><path d="M1 17h10l5-13 9 25 6-16 4 4h7" fill="none" stroke="#57e0c3" stroke-width="3" stroke-linejoin="round"/></svg>'),"Pulso"),
    div(class="contexto","DATOS SIMULADOS  /  USO ACADÉMICO"))),
  div(class="marco",
    h1("Simulador de triaje"),p(class="intro","Explora el histórico de 7.500 episodios. Las propuestas reproducen patrones simulados y carecen de validación clínica."),
    div(class="layout",
      tags$aside(panel(
        div(class="fila",h3("Perfil del paciente"),actionLink("reset","Restablecer")),
        selectInput("caso",NULL,c(casos$Case_ID,"Entrada manual"),selected="TRIAGE_07",selectize=FALSE),
        p("Puedes editar cualquier caso. Deja en blanco las mediciones desconocidas."),
        uiOutput("formulario"))),
      tags$main(
        uiOutput("resumen"),
        tabsetPanel(id="vista",
          tabPanel("Inferencia",uiOutput("salida"),
            panel(tags$details(tags$summary("Cómo se obtiene el resultado"),
              p("FCA busca episodios con todos los atributos activos y obtiene sus etiquetas comunes. Si faltan diagnósticos o tratamientos, se consultan reglas con confianza mínima del 85 %."),
              p("Los candidatos diagnósticos deben compartir al menos la mitad del perfil y todos sus síntomas comunes. Se comprueba la compatibilidad de los tratamientos y se aplican los filtros de conflictos."),
              p("Con cinco o más mediciones ausentes se omiten los tratamientos. Las combinaciones anómalas suspenden ambas propuestas. Una alerta ausente no garantiza seguridad."))),
            uiOutput("atributos")),
          tabPanel("Reglas y grafo",panel(h3("Asociaciones activadas"),
            p("El filtro solo modifica la exploración. También se muestran candidatos descartados por la V2."),
            div(class="dos",selectInput("destino","Diagnóstico o tratamiento",c("Todos"="*",setNames(c(dxs,recs),nombres[c(dxs,recs)])),selectize=FALSE),
              selectInput("umbral","Confianza mínima",c("50 %"=".5","85 %"=".85","100 %"="1"),selected=".85",selectize=FALSE)),
            uiOutput("grafo"),uiOutput("lista"))),
          tabPanel("Histórico",panel(h3("Episodios similares"),
            p("Jaccard compara los atributos observables compartidos con el total de atributos activos en ambos perfiles. Una coincidencia FCA puede incluir rasgos adicionales."),
            div(class="dos",selectInput("unidad","Unidad",c("Todas"="*",sort(unique(datos$unidad))),selectize=FALSE),
                selectInput("tipo","Selección",c("Más similares","Solo extensión FCA"),selectize=FALSE)),
            uiOutput("vecinos")),uiOutput("concepto"))
        )))))
server <- function(input,output,session){
  base <- reactive({
    input$reset
    if(input$caso=="Entrada manual"){
      d <- casos[1,]; d[variables] <- NA_real_; d[flags] <- 0
    } else d <- casos[match(input$caso,casos$Case_ID),]
    d
  })
  output$formulario <- renderUI({
    d <- base()
    tagList(div(class="dos medidas",lapply(seq_along(variables),function(i)
      numericInput(variables[i],medidas[i],d[[variables[i]]],min=minimos[i],max=if(is.finite(maximos[i]))maximos[i] else NA,step=if(i %in% c(5:10)) .01 else 1))),
      grupo("RF_","Antecedentes",d),grupo("SYM_","Síntomas",d),grupo("LAB_","Pruebas positivas",d))
  })
  actual <- reactive({
    v <- vapply(variables,function(x){z <- input[[x]]; if(length(z)) as.numeric(z) else NA_real_},numeric(1))
    validate(need(all(is.na(v) | (v>=minimos & v<=maximos)),"Medición fuera del rango del simulador. Revisa los valores."))
    z <- escalar(as.data.frame(as.list(v)))
    b <- c(input$RF_,input$SYM_,input$LAB_,colnames(z)[which(z[1,])])
    s <- inferir(intersect(obs,b),sum(is.na(v)))
    s$editado <- !isTRUE(all.equal(unname(v),as.numeric(base()[1,variables]))) || !setequal(b,perfil(base()))
    s
  }) |> debounce(170)
  output$resumen <- renderUI({
    s <- actual()
    div(class="indicadores",lapply(seq_len(3),function(i)
      div(tags$small(c("Rasgos activos","Coincidencias FCA","Reglas activadas")[i]),
        strong(c(length(s$b),length(s$ext),length(s$activas))[i]))))
  })
  output$salida <- renderUI({
    s <- actual()
    tagList(div(class="estado",input$caso,if(s$editado)" · editado" else "", "  /  Motor híbrido V2"),
      if(length(s$alertas))div(class=if(s$anomalia)"riesgo rojo" else "riesgo",strong("Avisos del modelo"),lapply(s$alertas,div)),
      ficha("Diagnósticos",s$dx,s$od),ficha("Tratamientos propuestos",s$rec,s$ot))
  })
  chips <- function(x) if(length(x)) lapply(x,function(z)span(class="chip",z)) else p("Sin atributos.")
  output$atributos <- renderUI(panel(tags$details(tags$summary("Atributos de entrada"),chips(actual()$b))))
  ids <- reactive({
    a <- actual()$activas
    a <- a[r$conf[a]>=as.numeric(input$umbral) & (input$destino=="*" | r$rhs[a]==input$destino)]
    a[order(-r$conf[a],-r$n[a])]
  })
  output$grafo <- renderUI({
    a <- ids()
    if(!length(a)) return(p("Sin reglas para estos filtros."))
    top <- head(unique(r$rhs[a]),3)
    tagList(h4("Grafo de asociaciones"),
      p("Se muestran hasta tres destinos y sus tres mejores reglas por confianza y soporte. Los atributos unidos por + deben aparecer juntos."),
      lapply(top,function(y){
        g <- head(a[r$rhs[a]==y],3)
        div(class="red",div(lapply(g,function(i)div(class="rama",
          div(class="nodo",r$texto[i]),
          div(class="flecha",sprintf("%.1f %%",100*r$conf[i]),div("⟶"))))),
          div(class="nodo destino",y))
      }))
  })
  output$lista <- renderUI({
    a <- ids()
    if(!length(a)) return(NULL)
    tagList(h4(paste(length(a),"reglas en la selección")),div(class="scroll",
      tags$table(tags$thead(tags$tr(lapply(c("Antecedente","Consecuente","Conf.","Soporte","Lift","Casos"),tags$th))),
      tags$tbody(lapply(a,function(i)tags$tr(lapply(c(r$texto[i],r$rhs[i],sprintf("%.1f%%",100*r$conf[i]),sprintf("%.2f%%",100*r$n[i]/nrow(m)),round(r$lift[i],2),r$n[i]),tags$td)))))))
  })
  output$vecinos <- renderUI({
    s <- actual()
    a <- which(s$jaccard>0 & (input$unidad=="*" | datos$unidad==input$unidad))
    if(input$tipo=="Solo extensión FCA") a <- intersect(a,s$ext)
    if(!length(a)) return(p("Sin coincidencias para esta selección."))
    i <- a[order(-s$jaccard[a])]
    tagList(p(paste("Mostrando",min(20,length(i)),"de",length(i),"episodios. Abre cada fila para ver sus etiquetas.")),
      lapply(head(i,20),function(j)tags$details(class="episodio",
        tags$summary(rownames(m)[j]," · ",sprintf("%.1f %%",100*s$jaccard[j]),if(j %in% s$ext)" · FCA" else ""),
        p(datos$unidad[j]),chips(colnames(m)[m[j,]]))))
  })
  output$concepto <- renderUI({
    s <- actual()
    panel(h3("Concepto formal del perfil"),p("Cierre en el histórico completo, independiente del filtro de unidad."),
      if(!length(s$ext))p("Sin extensión no se infieren etiquetas exactas.") else chips(s$cierre))
  })
}
shinyApp(ui,server)
