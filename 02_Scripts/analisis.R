# ESTUDIO TRANSVERSAL

library(epiR)

respuestas <- read.csv("01_RawData/respuestas.csv") # Generar un objeto que contenga las respuestas, para no modificar el archivo original

###############################################################################################################

# Cribado inicial

respuestas <- subset (respuestas, consentimiento == "Si") # Quita las respuestas de participantes que no dieron su consentimiento

respuestas <- subset (respuestas, estudiante == "si") # Filtra los participantes que no son estudiantes universitarios

respuestas <- subset (respuestas, pregunta_control == "2") # Quita los participantes que no respondieron satisfactoriamente la pregunta control

###############################################################################################################################################

# PRIMER ANÁLISIS: NIVELES DE ESTRÉS Y DOLOR DE CABEZA

# Prevalencia global y razón de prevalencias por niveles de exposición. Estrés y dolor de cabeza.

# Separar el estrés por niveles de exposición

nada <- subset (respuestas, nivel_estres == "nada de estrés")
bajo <- subset (respuestas, nivel_estres == "estrés bajo")
moderado <- subset (respuestas, nivel_estres == "estrés moderado")
elevado <- subset (respuestas, nivel_estres == "estrés elevado")

# Separar los 4 grupos según si tuvieron tolerancia al medicamento

dolor_nada <- subset (nada, dolor_cabeza == "si")
nodolor_nada <- subset (nada, dolor_cabeza == "no")
dolor_bajo <- subset (bajo, dolor_cabeza == "si")
nodolor_bajo <- subset (bajo, dolor_cabeza == "no")
dolor_moderado <- subset (moderado, dolor_cabeza == "si")
nodolor_moderado <- subset (moderado, dolor_cabeza == "no")
dolor_elevado <- subset (elevado, dolor_cabeza == "si")
nodolor_elevado <- subset (elevado, dolor_cabeza == "no")

# Conteo de individuos por grupo

conteo_dn <- length(dolor_nada$consentimiento) # Se usó la variable consentimiento para hacer el conteo
conteo_ndn <- length(nodolor_nada$consentimiento)
conteo_db <- length(dolor_bajo$consentimiento)
conteo_ndb <- length(nodolor_bajo$consentimiento)
conteo_dm <- length(dolor_moderado$consentimiento)
conteo_ndm <- length(nodolor_moderado$consentimiento)
conteo_de <- length(dolor_elevado$consentimiento)
conteo_nde <- length(nodolor_elevado$consentimiento)

# Dataframe para el análisis

grupos <- data.frame (dolor_cabeza = c(conteo_dn, conteo_db, conteo_dm, conteo_de), no_dolor_cabeza = c(conteo_ndn, conteo_ndb, conteo_ndm, conteo_nde))
row.names(grupos) <- c("Nada", "Bajo", "Moderado", "Elevado")
grupos
grupos <- as.matrix(grupos)

# Prevalencia global

dolor_cabeza <- c(conteo_dn, conteo_db, conteo_dm, conteo_de)
no_dolor_cabeza <- c(conteo_ndn, conteo_ndb, conteo_ndm, conteo_nde)
prev_global <- sum(dolor_cabeza)/(sum(no_dolor_cabeza)+sum(dolor_cabeza))

print(paste("La prevalencia global de dolor de cabeza en estudiantes es de", prev_global))

# Usando epi.2by2 (epiR), se calcula Prev risk ratio, Prev odds ratio, Attrib prev in the exposed, Attrib fraction in 
# the exposed, Attrib prev in the population, Attrib fraction in the population y el E-value.

# Como ninguna persona reportó no tener estrés, se usará como nivel basal el estrés bajo

rp_b_m <- matrix(c(conteo_dm, conteo_ndm,conteo_db, conteo_ndb), nrow = 2, byrow = TRUE) # Primero para bajo y moderado
epi.2by2(rp_b_m, method = "cross.sectional")

rp_b_e <- matrix(c(conteo_de, conteo_nde, conteo_db, conteo_ndb), nrow = 2, byrow = TRUE)
epi.2by2(rp_b_e, method = "cross.sectional")

rp_m_e <- matrix(c(conteo_de, conteo_nde, conteo_dm, conteo_ndm), nrow = 2, byrow = TRUE)
epi.2by2(rp_m_e, method = "cross.sectional")

###################################################################################################################

# SEGUNDO ANÁLISIS: FRECUENCIA DE DOLOR DE CABEZA Y POSIBLE TOLERANCIA

# Para este análisis en específico, filtraré las respuestas con la variable de tolerancia para que el evento tenga solo 2 outcomes (descartar a quienes no toman medicamentos y a quienes no se fijan en la dosis)

resp_f_tol <- subset (respuestas, posible_tolerancia == "si" | posible_tolerancia == "no") # Respuestas filtradas por tolerancia

# Prevalencia global y razón de prevalencias por niveles de exposición. Frecuencia de dolor y posible tolerancia.

# Separar la frecuencia de dolor por niveles de exposición

fd_nunca <- subset (respuestas, frecuencia_dolor == "Nunca.")
fd_F12 <- subset (respuestas, frecuencia_dolor == "1 o 2 veces.")
fd_F34 <- subset (respuestas, frecuencia_dolor == "3 o 4 veces.")
fd_F5m <- subset (respuestas, frecuencia_dolor == "5 veces o más.")

# Separar los 4 grupos según si tuvieron posible tolerancia

fd_tolerancia_nunca <- subset (fd_nunca, posible_tolerancia == "si")
fd_notolerancia_nunca <- subset (fd_nunca, posible_tolerancia == "no")
fd_tolerancia_F12 <- subset (fd_F12, posible_tolerancia == "si")
fd_notolerancia_F12 <- subset (fd_F12, posible_tolerancia == "no")
fd_tolerancia_F34 <- subset (fd_F34, posible_tolerancia == "si")
fd_notolerancia_F34 <- subset (fd_F34, posible_tolerancia == "no")
fd_tolerancia_F5m <- subset (fd_F5m, posible_tolerancia == "si")
fd_notolerancia_F5m <- subset (fd_F5m, posible_tolerancia == "no")

# Conteo de individuos por grupo

fd_conteo_tn <- length(fd_tolerancia_nunca$consentimiento) # Se usó la variable consentimiento para hacer el conteo
fd_conteo_ntn <- length(fd_notolerancia_nunca$consentimiento)
fd_conteo_tF12 <- length(fd_tolerancia_F12$consentimiento)
fd_conteo_ntF12 <- length(fd_notolerancia_F12$consentimiento)
fd_conteo_tF34 <- length(fd_tolerancia_F34$consentimiento)
fd_conteo_ntF34 <- length(fd_notolerancia_F34$consentimiento)
fd_conteo_tF5m <- length(fd_tolerancia_F5m$consentimiento)
fd_conteo_ntF5m <- length(fd_notolerancia_F5m$consentimiento)

# Dataframe para el análisis

fd_grupos <- data.frame (tolerancia = c(fd_conteo_tn, fd_conteo_tF12, fd_conteo_tF34, fd_conteo_tF5m), no_tolerancia = c(fd_conteo_ntn, fd_conteo_ntF12, fd_conteo_ntF34, fd_conteo_ntF5m))
row.names(fd_grupos) <- c("Nunca", "F12", "F34", "F5m")
fd_grupos
fd_grupos <- as.matrix(fd_grupos)

# Prevalencia global

fd_tolerancia <- c(fd_conteo_tn, fd_conteo_tF12, fd_conteo_tF34, fd_conteo_tF5m)
fd_no_tolerancia <- c(fd_conteo_ntn, fd_conteo_ntF12, fd_conteo_ntF34, fd_conteo_ntF5m)
fd_prev_global <- sum(fd_tolerancia)/(sum(fd_no_tolerancia)+sum(fd_tolerancia))

print(paste("La prevalencia global de posible tolerancia es de", fd_prev_global))

# Usando epi.2by2 (epiR), se calcula Prev risk ratio, Prev odds ratio, Attrib prev in the exposed, Attrib fraction in 
# the exposed, Attrib prev in the population, Attrib fraction in the population y el E-value.

# Se usará Nunca como nivel basal

fd_rp_F12_n <- matrix(c(fd_conteo_tF12, fd_conteo_ntF12, fd_conteo_tn, fd_conteo_ntn), nrow = 2, byrow = TRUE) # Primero para F12 y Nunca
epi.2by2(fd_rp_F12_n, method = "cross.sectional")

fd_rp_F34_n <- matrix(c(fd_conteo_tF34, fd_conteo_ntF34, fd_conteo_tn, fd_conteo_ntn), nrow = 2, byrow = TRUE)
epi.2by2(fd_rp_F34_n, method = "cross.sectional")

fd_rp_F5m_n <- matrix(c(fd_conteo_tF5m, fd_conteo_ntF5m, fd_conteo_tn, fd_conteo_ntn), nrow = 2, byrow = TRUE)
epi.2by2(fd_rp_F5m_n, method = "cross.sectional")

###################################################################################################################

# TERCER ANÁLISIS: 
# Prevalencia de dolor de cabeza estratificada por sexos 

# Primero se separa por sexo  (exposición), voy a tomar a las mujeres como mi grupo expuesto y a los hombres como el nivel basal (como el control)
mujeres <- subset (respuestas, sexo == "mujer")
hombres <- subset (respuestas, sexo == "hombre")

# Después se separa por si tuvieron o no dolor (evento) 
# se hace la separación entre la exposición y los eventos, en este caso hay que separar a hombres y mujeres (expuestos) a los que les ha dolido o no les ha dolido la cabza (evento)
si_dolor_m <- subset (mujeres, dolor_cabeza == "si") 
no_dolor_m <- subset (mujeres, dolor_cabeza == "no")

si_dolor_h <- subset (hombres, dolor_cabeza == "si")
no_dolor_h <- subset (hombres, dolor_cabeza == "no")

# Despues de separar las respuestas por grupos, se hace el conteo de individuos por grupo (en este caso utilice los objetos que hice en la separacion por grupos)
conteo_sdm <- length(si_dolor_m$consentimiento)
conteo_ndm <- length(no_dolor_m$consentimiento)
conteo_sdh <- length(si_dolor_h$consentimiento)
conteo_ndh <- length(no_dolor_h$consentimiento)

# Posteriormente vamos a hacer la tabla de 2x2
# se le va a asignar un nombre al vector (dolor_cabeza y no_dolor_cabeza), en donde vamos a unir los que si tienen dolor de cabeza y los que no tienen dolor de cabeza (sin importar si son hombres o mujeres por que lo que quiero ver es el evento)
tabla_2x2 <- data.frame (dolor_cabeza = c(conteo_sdm, conteo_sdh), no_dolor_cabeza = c(conteo_ndm, conteo_ndh))
row.names(tabla_2x2) <- c("Mujer", "Hombre") #le pones nombre a los renglones 
tabla_2x2
tabla_2x2 <- as.matrix(tabla_2x2) #haces la matriz de la tabla de 2x2


#Finalmente calculamos la prevalencia por sexos
# la formula de la prevalencia es numero de casos/total de personas en ese grupo (o sea los que si tienen y no tienen el evento) y se hace por grupo (sexos)
prev_mujeres <- c(conteo_sdm / (conteo_sdm + conteo_ndm))
prev_hombres <- c(conteo_sdh / (conteo_sdh + conteo_ndh))
razon_prev <- c(prev_mujeres / prev_hombres)

print(paste("Prevalencia en mujeres es de:", prev_mujeres))
print(paste("Prevalencia en hombres es de:", prev_hombres))
print(paste("Razón de prevalencias entre Mujeres y Hombres es de:", razon_prev))

# Por último, utilizando epi.2by2 (epiR), se calcula Prev risk ratio, Prev odds ratio, Attrib prev in the exposed, Attrib fraction in 
# the exposed, Attrib prev in the population, Attrib fraction in the population y el E-value.

reporte_prev_sexo <- matrix(c(conteo_sdm, conteo_ndm, conteo_sdh, conteo_ndh), nrow = 2, byrow = TRUE)
epi.2by2(reporte_prev_sexo, method = "cross.sectional")


########################################################################################################################################################################

# CUARTO ANÁLISIS:
# Frecuencia sobre la tolerancia por consumo de medicamentos


# Primero se separa por quien consume medicamentos para el dolor de cabeza (exposición), no voy a incluir a los que no les ha dolido la cabez y por lo tanto no han tomado medicamento
cm_no <- subset (respuestas, toma_medicamento == "no")
cm_si <- subset (respuestas, toma_medicamento == "si")

# Después se separa por si hay una posible tolerancia a los medicamentos (evento)
cm_tolerancia_no <- subset (cm_no, posible_tolerancia == "si")
cm_notolerancia_no <- subset (cm_no, posible_tolerancia == "no")
cm_tolerancia_si <- subset (cm_si, posible_tolerancia == "si")
cm_notolerancia_si <- subset (cm_si, posible_tolerancia == "no")

# Conteo de individuos por grupo
cm_conteo_tn <- length(cm_tolerancia_no$consentimiento) # Se usó la variable consentimiento para hacer el conteo
cm_conteo_ntn <- length(cm_notolerancia_no$consentimiento)
cm_conteo_ts <- length(cm_tolerancia_si$consentimiento)
cm_conteo_nts <- length(cm_notolerancia_si$consentimiento)

# Dataframe para el análisis
cm_grupos <- data.frame (tolerancia = c(cm_conteo_tn, cm_conteo_ts), no_tolerancia = c(cm_conteo_ntn, cm_conteo_nts))
row.names(cm_grupos) <- c("No_medicamento", "Si_medicamento")
cm_grupos
cm_grupos <- as.matrix(cm_grupos)

# Prevalencia global
cm_tolerancia <- c(cm_conteo_tn, cm_conteo_ts)
cm_no_tolerancia <- c(cm_conteo_ntn, cm_conteo_nts)
cm_prev_global <- sum(cm_tolerancia)/(sum(cm_no_tolerancia)+sum(cm_tolerancia))

print(paste("La prevalencia global de posible tolerancia es de", cm_prev_global))

# Usando epi.2by2 (epiR), se calcula Prev risk ratio, Prev odds ratio, Attrib prev in the exposed, Attrib fraction in 
# the exposed, Attrib prev in the population, Attrib fraction in the population y el E-value.

# Se usará No tomar medicamento como nivel basal

cm_rp_si_no <- matrix(c(cm_conteo_ts, cm_conteo_nts, cm_conteo_tn, cm_conteo_ntn), nrow = 2, byrow = TRUE)
epi.2by2(cm_rp_si_no, method = "cross.sectional")
