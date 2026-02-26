# PREDICCIÓN CURSOS CONCRETOS
library("dplyr")
library("caret")

# Cargar variables dependientes
load("df_semALL.Rda")
dfall$grade = dfall$nota_media*dfall$perc_intentados
dfall$dr = 0
dfall$dr[dfall$grade >=0.5] = 1
dfd = subset(dfall, select=c(username,course_id,dr))

# Cargar variables de curso
load("df_curso.Rda")

# Cargar variables a mitad de curso
sem = 8
filename = paste("df_sem", sem, ".Rda", sep="")
load(filename)

df2 = subset(df,select=-c(area,isInstructorPaced,nejercicios,nvideos,avg_length,num_personal,isEnglish))
df3 = merge(df2,df_curso,by="course_id")
Xy = df3
Xy = subset(Xy, select=-c(eficiencia, pers, dropout, no_act_vid, no_act_ex))
Xy = merge(Xy, dfd, by=c("course_id","username"))

num_cursos = length(levels(as.factor(Xy$course_id)))
nalum = as.data.frame(summarize(group_by(Xy,course_id), nalum=n()))

#Quitar variables de curso primero
#Xy = subset(Xy, select=-c(area,isInstructorPaced,nejercicios,nvideos,avg_length,num_personal,isEnglish))

# Entrenar con 15 y dejar 1
results = data.frame(curso=character(), auc_train=numeric(), auc_test=numeric(), stringsAsFactors=FALSE)
i = 1
for(i in seq(num_cursos)){
	curso = nalum$course_id[i]
	print(nalum$course_id[i])
	Xy_train = Xy[as.numeric(as.factor(Xy$course_id)) != i,]
	Xy_test = Xy[as.numeric(as.factor(Xy$course_id)) == i,]

	df_dr = subset(Xy_train, select=-c(course_id, username))
	df_dr$dr = as.factor(df_dr$dr)
	levels(df_dr$dr) <- make.names(levels(factor(df_dr$dr)))

	# Modelo para dropout
	set.seed(2);
	modFit_dr <- train(dr~., data=df_dr, trControl=trainControl(method="repeatedcv", number=10, repeats=1, classProbs=TRUE, summaryFunction =twoClassSummary), method="rf", metric="ROC")

	df_test = subset(Xy_test, select=-c(dr,username, course_id))
	pred_dr = predict(modFit_dr, df_test, type="prob")$X1

	Xy_test$pred_dr = pred_dr

	auc_train = modFit_dr$results[modFit_dr$results$mtry == as.numeric(modFit_dr$bestTune),]$ROC
	auc_test = ModelMetrics::auc(Xy_test$dr, Xy_test$pred_dr)

	res_curso = c(curso, auc_train, auc_test)
	results[i,] = res_curso
}

results$auc_train = as.numeric(results$auc_train)
results$auc_test = as.numeric(results$auc_test)

save(results,file="concretos_nm_curso.Rda")
save(results,file="concretos_nm.Rda")

## Grabar concretos_concurso y concretos_sinvcurso
load("concretos_nm_curso.Rda")
results1 = results
load("concretos_nm.Rda")
results2 = merge(results,results1, by="curso")
names(results2)=c("curso","auc_tr_sinvcurso","auc_ts_sinvcurso","auc_tr_convcurso","auc_ts_convcurso")
names(nalum)[1] = "curso"
results3 = merge(results2,nalum, by="curso")
dr_rate = as.data.frame(summarize(group_by(Xy,course_id), dr_ratio = 1-mean(dr)))
names(dr_rate)[1] = "curso"
results4 = merge(results3,dr_rate, by="curso")
results5 = results4[results4$nalum > 15,]
mean(results5$auc_ts_convcurso - results5$auc_ts_sinvcurso, na.rm=T)
mean(results4[results4$auc_ts_convcurso - results4$auc_ts_sinvcurso > 0,]$auc_ts_convcurso - results4[results4$auc_ts_convcurso - results4$auc_ts_sinvcurso > 0,]$auc_ts_sinvcurso, na.rm=T)