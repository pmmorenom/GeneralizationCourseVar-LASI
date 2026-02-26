# PREDICTION VARIABLES ALUMNO
################################################################################################################################################
source("getPredictionsPerInt_VC.R")
actividad = c("racha_accesos", "perc_dias", "consistencia")
videos = c("perc_opened", "perc_viewed", "perc_lect_compl", "avg_repeticiones", "avg_pausas")
ejercicios = c("nota_media", "avg_intentos", "media_primer", "perc_intentados", "perc_ex_compl", "CFA", "racha_ej")
curso = c("area", "isInstructorPaced", "nejercicios", "nvideos", "avg_length", "num_personal", "isEnglish")
alumno = c(actividad,videos,ejercicios)
todas = c(alumno,curso)

a1 = getPredictionsPerInt_VC("alumno",alumno,"glm") 
a2 = getPredictionsPerInt_VC("actividad",actividad,"glm") 
a3 = getPredictionsPerInt_VC("videos",videos,"glm") 
a4 = getPredictionsPerInt_VC("ejercicios",ejercicios,"glm") 

a5 = getPredictionsPerInt_VC("alumno",alumno,"rf") 
a6 = getPredictionsPerInt_VC("actividad",actividad,"rf")
a7 = getPredictionsPerInt_VC("videos",videos,"rf") 
a8 = getPredictionsPerInt_VC("ejercicios",ejercicios,"rf") 

a9 = getPredictionsPerInt_VC("alumno",alumno,"svm") 
a10 = getPredictionsPerInt_VC("actividad",actividad,"svm") 
a11 = getPredictionsPerInt_VC("videos",videos,"svm") 
a12 = getPredictionsPerInt_VC("ejercicios",ejercicios,"svm") 

a13 = getPredictionsPerInt_VC("alumno",alumno,"dt") 
a14 = getPredictionsPerInt_VC("actividad",actividad,"dt") 
a15 = getPredictionsPerInt_VC("videos",videos,"dt") 
a16 = getPredictionsPerInt_VC("ejercicios",ejercicios,"dt")

atot = rbind(a1$auc, a2$auc,a3$auc, a4$auc, a5$auc,a6$auc, a7$auc, a8$auc,a9$auc, a10$auc, a11$auc,a12$auc, a13$auc, a14$auc,a15$auc, a16$auc)
save(atot, file="atot.Rda")

atot2 = atot
atot2 = atot2[!(atot2$algorithm == "svm" & atot2$variable == "videos"),]
atot2 = atot2[!(atot2$algorithm == "svm" & atot2$variable == "actividad"),]
atot2 = atot2[!(atot2$algorithm == "svm" & atot2$variable == "ejercicios"),]
atot2 = atot2[!(atot2$algorithm == "dt" & atot2$variable == "videos"),]
atot2 = atot2[!(atot2$algorithm == "dt" & atot2$variable == "actividad"),]
atot2 = atot2[!(atot2$algorithm == "dt" & atot2$variable == "ejercicios"),]
#atot2 = atot2[!(atot2$algorithm == "rf" & atot2$variable == "videos"),]
#atot2 = atot2[!(atot2$algorithm == "rf" & atot2$variable == "actividad"),]
#atot2 = atot2[!(atot2$algorithm == "rf" & atot2$variable == "ejercicios"),]
atot2 = atot2[!(atot2$algorithm == "glm" & atot2$variable == "videos"),]
atot2 = atot2[!(atot2$algorithm == "glm" & atot2$variable == "actividad"),]
atot2 = atot2[!(atot2$algorithm == "glm" & atot2$variable == "ejercicios"),]
atot2$algorithm[atot2$algorithm == "glm"] = "rg"

ggplot(atot2,aes(x=periodos,y=AUC,colour=as.factor(variable):as.factor(algorithm)))+geom_point(size=4)+geom_line(size=1.25,aes(alpha=1))+theme_bw()+theme(plot.title =element_text(hjust=0.5), text= element_text(size = 25), legend.position="top")+xlab("Semana")+guides(col = guide_legend(nrow = 2))+scale_color_discrete(name='Variables:algoritmo')+scale_alpha(guide="none")

### Análisis vídeos y ejercicios
load("df_semALL.Rda")
plot(dfall$perc_lect_compl, dfall$perc_intentados, xlab="Porcentaje de vídeos completados", ylab="Porcentaje de ejercicios intentados")
cor.test(dfall$perc_lect_compl, dfall$perc_intentados)