## FIGURA VARIABLES CURSO
library("ggplot2")
library("ggpubr")

load("rcurso_alumno.Rda")
p1 = ggplot(rtot,aes(x=periodos,y=AUC,colour=as.factor(variable)))+geom_point(size=4)+geom_line(size=1.25,aes(alpha=1))+theme_bw()+theme(plot.title =element_text(hjust=0.5), text= element_text(size = 25), legend.position="top")+xlab("Semana")+guides(col = guide_legend(nrow = 1))+scale_color_discrete(name='Variables', labels=c("Alumno","Curso","Todas"))+scale_alpha(guide="none")+ggtitle("Abandono (completitud)")

load("rcurso_alumno_dract.Rda")
p2 = ggplot(rtot,aes(x=periodos,y=AUC,colour=as.factor(variable)))+geom_point(size=4)+geom_line(size=1.25,aes(alpha=1))+theme_bw()+theme(plot.title =element_text(hjust=0.5), text= element_text(size = 25), legend.position="top")+xlab("Semana")+guides(col = guide_legend(nrow = 1))+scale_color_discrete(name='Variables', labels=c("Alumno","Curso","Todas"))+scale_alpha(guide="none")+ggtitle("Abandono (actividad)")

load("rcurso_alumno_nm.Rda")
p3 = ggplot(rtot,aes(x=periodos,y=AUC,colour=as.factor(variable)))+geom_point(size=4)+geom_line(size=1.25,aes(alpha=1))+theme_bw()+theme(plot.title =element_text(hjust=0.5), text= element_text(size = 25), legend.position="top")+xlab("Semana")+guides(col = guide_legend(nrow = 1))+scale_color_discrete(name='Variables', labels=c("Alumno","Curso","Todas"))+scale_alpha(guide="none")+ggtitle("Éxito")


ggarrange(p2,p1,p3, ncol = 3, nrow = 1, common.legend = TRUE, legend = "bottom")

# Comparar porcentajes
al = rtot[rtot$variable == "alumno", ]
cr = rtot[rtot$variable == "curso",]
td = rtot[rtot$variable == "todas",]

mean(td$AUC - al$AUC)