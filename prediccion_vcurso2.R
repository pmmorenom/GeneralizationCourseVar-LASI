# PREDICTION VARIABLES CURSO
################################################################################################################################################
source("getPredictionsPerInt_VC2.R")
actividad = c("racha_accesos", "perc_dias", "consistencia")
videos = c("perc_opened", "perc_viewed", "perc_lect_compl", "avg_repeticiones", "avg_pausas")
ejercicios = c("nota_media", "avg_intentos", "media_primer", "perc_intentados", "perc_ex_compl", "CFA", "racha_ej")
curso = c("area", "isInstructorPaced", "nejercicios", "nvideos", "avg_length", "num_personal", "isEnglish")
alumno = c(actividad,videos,ejercicios)
todas = c(alumno,curso)
r1 = getPredictionsPerInt_VC2("alumno",alumno,"rf")
r2 = getPredictionsPerInt_VC2("curso",curso,"rf")
r3 = getPredictionsPerInt_VC2("todas",todas,"rf")
r4 = getPredictionsPerInt_VC2("dinamica",character(),"rf", TRUE)
r5 = getPredictionsPerInt_VC2("curso_din",curso,"rf", TRUE)
r6 = getPredictionsPerInt_VC2("todas_din",todas,"rf", TRUE)
r7 = getPredictionsPerInt_VC2("alumno_din",alumno,"rf", TRUE)
save(r1,file="r1.Rda")
save(r2,file="r2.Rda")
save(r3,file="r3.Rda")
save(r4,file="r4.Rda")
save(r5,file="r5.Rda")
save(r6,file="r6.Rda")
save(r7,file="r7.Rda")

rtot = rbind(r1$auc, r2$auc,r3$auc, r4$auc, r5$auc, r6$auc, r7$auc)
save(rtot, file="rcurso_alumno2.Rda")
# Evolución tempo
ggplot(rtot,aes(x=periodos,y=AUC,colour=as.factor(variable)))+geom_point(size=4)+geom_line(size=1.25,aes(alpha=0.3))+theme_bw()+theme(plot.title =element_text(hjust=0.5), text= element_text(size = 25), legend.position="top")+xlab("Semana")+guides(col = guide_legend(nrow = 1))+scale_color_discrete(name='Variables', labels=c("Alumno","Curso","Todas"))+scale_alpha(guide="none")

# Importancia de las variables cuando están todas
vImp2 = reshape2::melt(r3$imp, id=c("variable"))
names(vImp2)[2] = "periodo"
vImp2$periodo = as.numeric(vImp2$periodo)
ggplot(vImp2,aes(x=periodo,y=value/100,colour=as.factor(variable)))+geom_point(size=4)+geom_line(size=1.25,aes(alpha=1))+theme_bw()+theme(plot.title =element_text(hjust=0.5), text= element_text(size = 25), legend.position="top")+xlab("Semana")+ylab("Importancia de la variable")+scale_color_discrete(name="Variable")+scale_alpha(guide="none")

# Las 8 mejores
most_imp = as.character(arrange(as.data.frame(summarize(group_by(vImp2,variable),avg_imp=mean(value))),desc(avg_imp))$variable[1:8])
vImp3 = vImp2[vImp2$variable %in% most_imp,]
ggplot(vImp3,aes(x=periodo,y=value/100,colour=as.factor(variable)))+geom_point(size=4)+geom_line(size=1.25,aes(alpha=1))+theme_bw()+theme(plot.title =element_text(hjust=0.5), text= element_text(size = 25), legend.position="top")+xlab("Semana")+ylab("Importancia de la variable")+scale_color_discrete(name="Variable")+scale_alpha(guide="none")


# Análisis de la importancia de las variables con solo las de curso
vImp2 = reshape2::melt(r2$imp, id=c("variable"))
names(vImp2)[2] = "periodo"
vImp2$periodo = as.numeric(vImp2$periodo)
ggplot(vImp2,aes(x=periodo,y=value/100,colour=as.factor(variable)))+geom_point(size=4)+geom_line(size=1.25,aes(alpha=1))+theme_bw()+theme(plot.title =element_text(hjust=0.5), text= element_text(size = 25), legend.position="top")+xlab("Semana")+ylab("Importancia de la variable")+scale_color_discrete(name="Variable")+scale_alpha(guide="none")

# Análisis de las variables concretas
load("df_semALL.Rda")
dfall$dr = 0
dfall$dr[dfall$perc_intentados >=0.75] = 1
dfd = subset(dfall, select=c(username,course_id,dr,perc_intentados))
load("df_curso.Rda")
dfd2 = merge(dfd,df_curso,by="course_id")

par(mfrow=c(2,2), mar = c(5, 5, 0, 1), oma = c(0, 0, 2, 0), cex.lab=1.7, cex.axis=1.7, cex.main=1.7, cex.sub=1.7)
boxplot(dfd2$avg_length/60~dfd2$dr, ylab="Duración media vídeos (min)", xlab="Abandono", names=c("Sí","No"))
boxplot(dfd2$nvideos~dfd2$dr, ylab="Número de vídeos", xlab="Abandono", names=c("Sí","No"))
boxplot(dfd2$nejercicios~dfd2$dr, ylab="Número de ejercicios", xlab="Abandono", names=c("Sí","No"))
boxplot(dfd2$num_personal~dfd2$dr, ylab="Número de personal", xlab="Abandono", names=c("Sí","No"))
sum(dfd2$isEnglish == 0 & dfd2$dr == 1) 
sum(dfd2$isEnglish == 1 & dfd2$dr == 1) 
sum(dfd2$isEnglish == 0 & dfd2$dr == 0) 
sum(dfd2$isEnglish == 1 & dfd2$dr == 0) 
boxplot(dfd2$perc_intentados~dfd2$isEnglish)
plot(dfd2$avg_length, dfd2$perc_intentados)