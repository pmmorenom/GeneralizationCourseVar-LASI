# PREDICTION VARIABLES ALUMNO
################################################################################################################################################
source("getPredictions_VC.R")
actividad = c("racha_accesos", "perc_dias", "consistencia")
videos = c("perc_opened", "perc_viewed", "perc_lect_compl", "avg_repeticiones", "avg_pausas")
ejercicios = c("nota_media", "avg_intentos", "media_primer", "perc_intentados", "perc_ex_compl", "CFA", "racha_ej")
curso = c("area", "isInstructorPaced", "nejercicios", "nvideos", "avg_length", "num_personal", "isEnglish")
alumno = c(actividad,videos,ejercicios)
todas = c(alumno,curso)

a1 = getPredictions_VC("alumno",alumno,"glm") # 10.58451 s
a2 = getPredictions_VC("actividad",actividad,"glm") # 9.267777 s
a3 = getPredictions_VC("videos",videos,"glm") # 9.006531 s
a4 = getPredictions_VC("ejercicios",ejercicios,"glm") # 9.487144 s

a5 = getPredictions_VC("alumno",alumno,"rf") # 5.426817 min
a6 = getPredictions_VC("actividad",actividad,"rf") # 1.746888 min
a7 = getPredictions_VC("videos",videos,"rf") # 3.745305 min
a8 = getPredictions_VC("ejercicios",ejercicios,"rf") # 3.342986 min

a9 = getPredictions_VC("alumno",alumno,"svm") # 2.111745 min
a10 = getPredictions_VC("actividad",actividad,"svm") # 2.72472 min
a11 = getPredictions_VC("videos",videos,"svm") # 3.188022 min
a12 = getPredictions_VC("ejercicios",ejercicios,"svm") # 1.95718 min

a13 = getPredictions_VC("alumno",alumno,"dt") # 15.91489 s
a14 = getPredictions_VC("actividad",actividad,"dt") # 11.60726 s 
a15 = getPredictions_VC("videos",videos,"dt") # 12.5735 s
a16 = getPredictions_VC("ejercicios",ejercicios,"dt") # 15.85369 s

atot = rbind(a1$auc, a2$auc,a3$auc, a4$auc, a5$auc,a6$auc, a7$auc, a8$auc,a9$auc, a10$auc, a11$auc,a12$auc, a13$auc, a14$auc,a15$auc, a16$auc)
save(atot, file="atot_dract.Rda")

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