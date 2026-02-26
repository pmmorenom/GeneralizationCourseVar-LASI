# PREDICCIÓN CURSOS CONCRETOS
library("dplyr")
library("caret")

# Porcentaje mínimo de interacción
per_min = 0.3

# Cargar variables dependientes
load("df_semALL.Rda")
dfall$dr = 0
dfall$dr[dfall$perc_intentados >=0.75] = 1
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
Xy = subset(Xy, select=-c(area,isInstructorPaced,nejercicios,nvideos,avg_length,num_personal,isEnglish))

# Entrenar con 15 y dejar 1
results = data.frame(curso=character(), auc_tr_tod=numeric(), auc_tr_int=numeric(), auc_tod_tod=numeric(), auc_int_tod=numeric(), auc_tod_int=numeric(), auc_int_int=numeric(), aux_misto = numeric(), stringsAsFactors=FALSE)
i = 1
for(i in seq(num_cursos)){
	curso = nalum$course_id[i]
	print(nalum$course_id[i])
	Xy_train = Xy[as.numeric(as.factor(Xy$course_id)) != i,]
	Xy_test = Xy[as.numeric(as.factor(Xy$course_id)) == i,]

	df_dr = subset(Xy_train, select=-c(course_id, username))
	df_dr$dr = as.factor(df_dr$dr)
	levels(df_dr$dr) <- make.names(levels(factor(df_dr$dr)))
	
	# Datos con alumnos que interaccionan al menos un porcentaje
	Xy2 = Xy[Xy$perc_intentados > per_min,]
	Xy2_train = Xy2[as.numeric(as.factor(Xy2$course_id)) != i,]
	Xy2_test = Xy2[as.numeric(as.factor(Xy2$course_id)) == i,]
	Xy3 = Xy[Xy$perc_intentados <= per_min,]
	Xy3_test = Xy3[as.numeric(as.factor(Xy3$course_id)) == i,]
	
	df_dr2 = subset(Xy2_train, select=-c(course_id, username))
	df_dr2$dr = as.factor(df_dr2$dr)
	levels(df_dr2$dr) <- make.names(levels(factor(df_dr2$dr)))
	

	# Modelo para dropout con todos los alumnos
	set.seed(2);
	modFit_dr <- train(dr~., data=df_dr, trControl=trainControl(method="repeatedcv", number=10, repeats=1, classProbs=TRUE, summaryFunction =twoClassSummary), method="rf", metric="ROC")
	
	# Modelo dropout con los que más interaccionan
	set.seed(2);
	modFit_dr2 <- train(dr~., data=df_dr2, trControl=trainControl(method="repeatedcv", number=10, repeats=1, classProbs=TRUE, summaryFunction =twoClassSummary), method="rf", metric="ROC")

	# Predecir con los dos modelos
	df_test = subset(Xy_test, select=-c(dr,username, course_id))
	df_test2 = subset(Xy2_test, select=-c(dr,username, course_id))
	df_test3 = subset(Xy3_test, select=-c(dr,username, course_id))
	pred_dr = predict(modFit_dr, df_test, type="prob")$X1 # Predecir con el modelo de todos a todos
	pred_dr2 = predict(modFit_dr2, df_test2, type="prob")$X1 # Predecir con el modelo de los que interaccionan más a los que interaccionan más
	pred_dr3 = predict(modFit_dr, df_test2, type="prob")$X1 # Predecir con el modelo con todos solo a los que interaccionan más
	pred_dr4 = predict(modFit_dr2, df_test, type="prob")$X1 # Predecir con el modelo de los que interaccionan más a todos
	pred_dr5 = predict(modFit_dr, df_test3, type="prob")$X1 # Predecir con el modelo de todos a los que interaccionan menos
	
	Xy_test$pred_dr = pred_dr
	Xy_test$pred_dr4 = pred_dr4
	Xy2_test$pred_dr2 = pred_dr2
	Xy2_test$pred_dr3 = pred_dr3
	Xy3_test$pred_dr5 = pred_dr5
	Xy2_test$pred_dr5 = pred_dr2
	Xy_mixto = rbind(subset(Xy2_test, select=c(course_id,username,dr,pred_dr5)), subset(Xy3_test, select=c(course_id,username,dr,pred_dr5)))

	auc_tr_tod = modFit_dr$results[modFit_dr$results$mtry == as.numeric(modFit_dr$bestTune),]$ROC
	auc_tr_int = modFit_dr2$results[modFit_dr2$results$mtry == as.numeric(modFit_dr2$bestTune),]$ROC
	auc_tod_tod = ModelMetrics::auc(Xy_test$dr, Xy_test$pred_dr) 
	auc_int_tod = ModelMetrics::auc(Xy_test$dr, Xy_test$pred_dr4) # Modelo de los que interaccionan más a todos
	auc_tod_int = ModelMetrics::auc(Xy2_test$dr, Xy2_test$pred_dr3) # Modelo de todos a los que interaccionan más
	auc_int_int = ModelMetrics::auc(Xy2_test$dr, Xy2_test$pred_dr2)
	auc_mixto = ModelMetrics::auc(Xy_mixto$dr, Xy_mixto$pred_dr5)

	res_curso = c(curso, auc_tr_tod, auc_tr_int, auc_tod_tod, auc_int_tod, auc_tod_int, auc_int_int, auc_mixto)
	results[i,] = res_curso
}

results$auc_tr_tod = as.numeric(results$auc_tr_tod)
results$auc_tr_int = as.numeric(results$auc_tr_int)
results$auc_tod_tod = as.numeric(results$auc_tod_tod)
results$auc_int_tod = as.numeric(results$auc_int_tod)
results$auc_int_tod = as.numeric(results$auc_int_tod)
results$auc_int_int = as.numeric(results$auc_int_int)
results$aux_misto = as.numeric(results$aux_misto)
names(results)[8] = "auc_mixto"

names(nalum)[1] = "curso"
results2 = merge(results,nalum, by="curso")

save(results2, file="results_interacciones.Rda")