# PREDICCIÓN CURSOS CONCRETOS
library("dplyr")
library("caret")

# Cargar variables de curso
load("df_curso.Rda")

# Cargar variables a mitad de curso
sem = 8
filename = paste("df_sem", sem, ".Rda", sep="")
load(filename)

df2 = subset(df,select=-c(area,isInstructorPaced,nejercicios,nvideos,avg_length,num_personal,isEnglish))
df3 = merge(df2,df_curso,by="course_id")
Xy = df3
Xy = subset(Xy, select=-c(eficiencia, pers, no_act_vid, no_act_ex))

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
	df_dr$dropout = as.factor(df_dr$dropout)
	levels(df_dr$dropout) <- make.names(levels(factor(df_dr$dropout)))

	# Modelo para dropout
	set.seed(2);
	modFit_dr <- train(dropout~., data=df_dr, trControl=trainControl(method="repeatedcv", number=10, repeats=1, classProbs=TRUE, summaryFunction =twoClassSummary), method="rf", metric="ROC")

	df_test = subset(Xy_test, select=-c(dropout,username, course_id))
	pred_dr = predict(modFit_dr, df_test, type="prob")$X1

	Xy_test$pred_dr = pred_dr

	auc_train = modFit_dr$results[modFit_dr$results$mtry == as.numeric(modFit_dr$bestTune),]$ROC
	auc_test = ModelMetrics::auc(Xy_test$dropout, Xy_test$pred_dr)

	res_curso = c(curso, auc_train, auc_test)
	results[i,] = res_curso
}

results$auc_train = as.numeric(results$auc_train)
results$auc_test = as.numeric(results$auc_test)

save(results, file="concretos_dract_curso.Rda")
save(results, file="concretos_dract.Rda")

## Grabar concretos_concurso y concretos_sinvcurso
load("concretos_dract_curso")
results1 = results
load("concretos_dract.Rda")
results2 = merge(results,results1, by="curso")
names(results2)=c("curso","auc_tr_sinvcurso","auc_ts_sinvcurso","auc_tr_convcurso","auc_ts_convcurso")
names(nalum)[1] = "curso"
results3 = merge(results2,nalum, by="curso")
dr_rate = as.data.frame(summarize(group_by(Xy,course_id), dr_ratio = mean(dropout)))
names(dr_rate)[1] = "curso"
results4 = merge(results3,dr_rate, by="curso")
results5 = results4[results4$nalum > 15,]
mean(results5$auc_ts_convcurso - results5$auc_ts_sinvcurso, na.rm=T)