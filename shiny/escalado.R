variables <- c("Age_Years","Systolic_BP_mmHg","Heart_Rate_bpm","SpO2_pct","Temp_C",
               "WBC_10e3_uL","Troponin_I_ng_L","Lactate_mmol_L","Creatinine_mg_dL","Glucose_mg_dL")
escalar <- function(d) {
  m <- with(d, cbind(Age_Years >= 65, Age_Years >= 80, SpO2_pct <= 87, SpO2_pct <= 91,
                    Troponin_I_ng_L >= 50, Troponin_I_ng_L >= 200, Lactate_mmol_L >= 2,
                    Lactate_mmol_L >= 4, Creatinine_mg_dL >= 1.5, Creatinine_mg_dL >= 3))
  colnames(m) <- paste(rep(variables[c(1,4,7,8,9)],each=2),
                      rep(c(">=","<=",">=",">=",">="),each=2),c(65,80,87,91,50,200,2,4,1.5,3))
  intervalo <- function(i, cortes, etiquetas) {
    x <- d[[variables[i]]]
    a <- cbind(x <= cortes[1], x > cortes[2] & x <= cortes[3], x > cortes[3])
    colnames(a) <- paste(variables[i],"is",etiquetas)
    a
  }
  m <- cbind(m,
    intervalo(2,c(90,140,180),c("Hypotension","Hypertension","Crisis")),
    intervalo(3,c(60,100,120),c("Bradycardia","Tachycardia","SevereTachy")),
    intervalo(5,c(36,38,39),c("Hypothermia","Fever","HighFever")),
    intervalo(6,c(4,12,20),c("Leukopenia","Leukocytosis","SevereLeuko")),
    intervalo(10,c(70,250,400),c("Hypoglycemia","Hyperglycemia","SevereHyper")))
  m[is.na(m)] <- FALSE
  m
}
