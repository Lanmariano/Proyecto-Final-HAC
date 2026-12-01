if (!require ("pacman")) install.packages ("pacman") 
pacman::p_load (here, tidyverse)

################################################################################
###                   IMPORTAMOS LA BASE(s) DE DATOS                         ###
################################################################################

# REF-V01 Base limpia de bancos 
clean_bancos <- read_rds(
  here('Clean_Data','clean_base_bancos_bienestar.rds'))
glimpse(clean_bancos)

################################################################################
###                CONSTRUCCION: VARIABLES POR MUNICIPIO                     ###
################################################################################

## REF-V02          La base de datos que construiremos a continuación, parte de la base
##          clean_bancos'-> [filas= 32,084, columnas= 6].Esta base se construye
##          con motivo de registrar plausiblemente los bancos del bienestar por
##          municipio a traves del tiempo, creando asi 5 variables nuevas:
##
##          - bansefi_21Q2 ~ antes de la expansión [2021Q2]
##
##          - llegada_21Q3_24Q1 ~ las primeras sucursales, primer periodo en que 
##                                aparecen entre [2021Q3-2024Q1]
##
##          - nuevos_bancos ~ la diferencia entre la cantidad de sucursales al  
##                            inicio y al final [2021Q2 vs. 2024Q2]
##
##          - sospechoso ~ marcamos los municipios que puedieran tener contado 
##                         un banjercito como banco del bienestar
##
##          - revision ~ marcamos con 3 valores distintos aquellas observaciones 
##                       que tienen que ser revisadas y explicadas 
##
##          A su vez, este trabajo implica tener una fila por municipio, no por 
##          periodo como si lo hace la base 'clean_bancos'


### Primer variable nueva 'bansefi_21Q2' ###                            

var_1 <- clean_bancos |>          # REF-V03 FILTRAMOS POR EL PERIODO DE INTERES PARA ESTA 
  filter(                         # VARIABLE QUE ES '2021Q2'
    periodo == '2021Q2'
  )   
nrow(var_1)                       # REF-V04 CONTAMOS LAS FILAS Y LOS MUNICIPIOS UNICOS,
n_distinct(var_1$cve_mun)         # PARA CONFIRMAR QUE NO HAYA MUNICIPIOS SIN 
                                  # IDENTIFICAR

            #Dado que para ambos datos obtenemos 2469; seguimos...

var_1 <- var_1 |>                 # REF-V05 DESPUES DE HABER FILTRADO USAMOS MUTATE PARA
  mutate(                         # CREAR NUESTRA VARIABLE DUMMY 'bansefi_21Q2'.
    bansefi_21Q2 = case_when(     # IGUAL O MAYOR A UNO ES IGUAL A HABER TENIDO 
      suc_bienestar >= 1 ~ TRUE,  # SUCURSAL PRIORI A LA EXPANSION. 
      suc_bienestar == 0 ~ FALSE
    )                              
  ) |> 
  select(                         # SELECCIONAMOS LAS COLUMNAS QUE QUEREMOS
    cve_mun,
    bansefi_21Q2
  )
glimpse(var_1)
count(var_1,bansefi_21Q2)
var_1  
            #Confirmamos que la variable se creo debiamente y es una variable 
            #<lgl>; terminamos con la primer variable; seguimos...


### Segunda variable nueva 'llegada_21Q3_24Q1' ###  

var_2 <- clean_bancos |>      
  filter(                          # REF-V06 FILTRAMOS POR EL INTERVALO DE INTERES QUE ES          
    periodo >= '2021Q3',           # IGUAL AL PERIODO DE EXPANSION DE LOS BANCOS,
    periodo <= '2024Q1'            # ES DECIR, [2021Q3:2024Q1] 
  )
  
n_distinct(var_2$cve_mun)          # REF-V07 CORROBORAMOS QUE TENGAMOS 2469 MUNICIPIOS                 
n_distinct(var_2$periodo)          # CORROBORAMOS QUE TENGAMOS 11 PERIODOS UNICOS
                                   # YA QUE ENTRE 2021Q3:2024Q1 HAY 11 TRIMESTRES
nrow(var_2)                        # LA CANTIDAD DE FILAS ES 27,146 QUE NO COINCIDE CON LAS 27159
glimpse(var_2)                     # QUE DEBERIAN SER SI TENEMOS 11 TRIMESTRES Y 2469 MUNICIPIOS.
                                   # LA DIFERENCIA ES DE 13 OBSERVACIONES, ESTAS SE TRATAN EN EL 
                                   # SCRIPT: 'Cleanup_base_bancos_bienestar'

var_2 <- var_2 |>                 
  left_join(                       # REF-V08 HACEMOS EL 'join' CON LA VARIABLE ANTERIOR PARA
    var_1, by = 'cve_mun'          # PODER QUITAR LOS CASOS QUE TENIAN SUCURSAL A PRIORI
  ) |> 
  filter(                          # AHORA FILTRAMOS TODOS LOS MUNICIPIOS QUE 
    bansefi_21Q2 == FALSE,         # A PRIORI NO TENIAN SUCURSAL, Y LUEGO TODOS
    suc_bienestar > 0              # LOS QUE PERCIBIEORN UNA SUCURSAL DURANTE EL 
    ) |>                           # PERIODO DE EXPANSION 
  group_by(                        
    cve_mun                        # ACOMDAMOS POR MUNICIPIOS          
  ) |>  
  summarise(                       # CREAMOS UNA VARIABLE QUE NOS DICE EL PRIMER             
    llegada_21Q3_24Q1 = min(periodo)# PERIODO EN EL  QUE UN MUNICIPIO PERCIBIO UNA
  )                                # SUCURSAL DURANTE LA EXPANSION
                                  
var_2                              
nrow(var_2)  
count(var_2,llegada_21Q3_24Q1)

            #Dado que nos arroja 1481 filas vemos que hay una diferencia de 500  
            #municipios menos que los 1981 municipios esperados por no tener 
            #sucursal a priori. Ahora concluimos que entonces 500 municipios 
            #no recibieron nunca una sucursal

### Tercer variable nueva 'delta_bancos' ### 

parte_2021 <- clean_bancos |>      # REF-V09 CREAMOS UN OBJETO QUE CONTENGA UNICAMENTE LAS     
  filter(                          # SUCURSALES EN EL TRIMESTRE BASE = '2021Q2
    periodo == '2021Q2'                    
  ) |>                                        
  select(                                
    cve_mun,                       
    suc_bienestar                           
  ) |>                                     
  rename(suc_21Q2 = suc_bienestar)                             
  
parte_2024 <- clean_bancos |>      # REF-V10 CREAMOS UN OBJETO QUE CONTENGA UNICAMENTE LAS
  filter(                          # SUCURSALES EN EL TRIMESTRE DE META = '2024Q2'
    periodo == '2024Q2'                
  ) |>                                    
  select(                                    
    cve_mun,
    suc_bienestar
  ) |> 
  rename(suc_24Q2 = suc_bienestar)

var_3 <- parte_2024 |>            # REF-V11 CREMOS AHORA NUESTRA TERCER VARIABLE HACIENDO       
  left_join(                      # UN 'join' ENTRE LOS OBJETOS 'parte_2021' Y 
    parte_2021                    # 'parte_2024' PARA DESPUES CREAR NUESTRA VARIABLE
    , by = 'cve_mun') |>          # QUE NOS DICE CUANTOS BANCOS SE PERCIBIERON DURANTE
  mutate(                         # EL INTERVALO
    delta_bancos = (suc_24Q2 - suc_21Q2)
  )

glimpse(var_3)                    # REF-V12 VERIFICAMOS QUE TENGAMOS QUE TODO SIGA CONSTANTE  
n_distinct(var_3$cve_mun)         # FILAS Y MUNICIPIOS DISTINTOS
nrow(var_3)                       
            
            #Dado que confirmamos tener 2,469 filas y municipios distintos; seguimos...

sum(is.na(var_3))                 # REF-V13 BUSCAMOS NA's
var_3 |>                          
  summarise(                      # ORGANIZAMOS NUESTROS RESULTADOS  
    min = min(                   
      delta_bancos,na.rm = TRUE),
    max = max(
      delta_bancos,na.rm = TRUE),
    cantidad_negativos = sum(
      delta_bancos < 0,na.rm = TRUE),
    tot_mun_con_cambio = sum(
      (delta_bancos > 0) +
      (delta_bancos < 0)
      )
    )

            #No tenemos 'NA's', sin embargo, tenemos 4 municipios con valor '-1', 
            #esto implica que hubo sucursales que cerraron o se dejaron de reportar;
            #seguimos...

### Cuarta variable nueva 'sospechoso' ### 

clean_bancos |>                   # REF-V14 BUSCAMOS LOS PERIODOS QUE NO REGISTRAN NINGUNA 
  filter(is.na(                   # NA PARA PODER USAR ALGUNO DE ESTOS COMO REFERENCIA 
    sospechoso_banjercito_nuevo)  # AL FILTRAR 
  ) |> 
  count(periodo)

            #Dado que solos los periodos '2022Q2' & '2022Q3' registran NA's en esta variable
            #entonces tomamos cualquier otros e.g. 2024Q2; seguimos...

var_4 <- clean_bancos |>          # REF-V15 CREAMOS NUESTRA CUARTA VARIABLE. FILTRAMOS POR PERIODO '2024Q2'
  filter(                         # '2024Q2'; ESTO QUE NOS PERMITE TENER 1 MUNICIPIO POR FILA
    periodo == '2024Q2'
  ) |>                            # SELECCIONAMOS LAS VARIABLES DE INTERES RENOMBRANDO 
  select(                         # 'sospechoso_banjercito_nuevo' POR 'sospechoso' 
    cve_mun,
    sospechoso = sospechoso_banjercito_nuevo 
  ) 

var_4 |>                          # REF-V16 BUSCAMOS CUALES Y CUANTOS MUNICIPIOS TIENEN         
  filter(                         # ESTA SOSPECHA
    sospechoso == TRUE
  )
var_4 |> 
  summarise(
    sin_sospecha = sum(sospechoso == FALSE),
    con_sospecha = sum(sospechoso == TRUE)
  )
  
glimpse(var_4)                    # REF-V17 VERIFICAMOS QUE TENGAMOS QUE TODO SIGA CONSTANTE  
n_distinct(var_4$cve_mun)         # FILAS Y MUNICIPIOS DISTINTOS; Y BUSCAMOS NA's
nrow(var_4)
sum(is.na(var_4))

              #Dado que confirmamos tener 2,469 filas, no NA's y municipios distintos; seguimos...

### Quinta variable nueva 'revision' ### 

# REF-V18 LA DOCUMENTACION DE DONDE EXTRAJIMOS LA BASE DE DATOS DE LOS BANCOS DEL BIENESTAR 
# MENCIONA QUE HAY 9 MUNICIPIOS QUE 'CIERRAN' EN '2021Q4': 08067, 13031, 13042, 
# 17019, 21043, 21197, 07064, 10018 & 15006 Y REAPARECEN EN ALGUN MOMENTO EXCEPTO 15006. 
# LOS VAMOS A IDENTIFICAR Y REVISAR PORQUE CAEN DENTRO DE NUESTRO INTERVALO DE INTERES  
# QUE PUEDE AFECTAR NUESTRO ANALISIS

var_5 <- var_1 |>                 # REF-V19 QUEREMOS CREAR UN OBJETO QUE ASIGNE UN VALOR DE REVISION A CADA MUNICIPIO,
  select(-bansefi_21Q2)           # POR LO TANTO, TOMAMOS UN EL OBJETO 'var_1' DONDE FILA = MUNICIPIO; NOS 
nrow(var_5)                       # DESHACEMOS DEL RESTO DE COLUMNAS Y REVISAMOS QUE EL NUMERO DE FILAS SEA = 2469


#PASO A  — encontrar a cada grupo (3 objetos chicos):
#  incierta  (3)  <- municipios con NA en suc_bienestar
#quedan_en_0  (9)  <- >0 en 2021Q2 y ==0 en 2021Q4
#negativos (4)  <- delta_bancos < 0
##############PASO B  — base con los 2,469 municipios        (var_5: ya está)
#PASO C  — etiquetar: mutate + case_when en var_5, preguntando
#"¿este cve_mun está en el objeto chico?"
#PASO D  — checks: 2,469 filas; 9/3/3/2,454; 0 NA
      
cierres_2021Q4 <- clean_bancos |> # REF-V20 CREAMOS UN OBJETO QUE CONTENGA UNICAMENTE LAS     
  filter(                         # SUCURSALES EN EL TRIMESTRE QUE CIERRAN, ES DECIR,
    periodo == '2021Q4'           # EN '2021Q4'. 
    ) |>                                        
  select(                                
    cve_mun,                       
    suc_bienestar                           
    ) |>                                     
  rename(
    suc_21Q4_cierre = suc_bienestar
    )
nrow(cierres_2021Q4)              # REVISAMOS QUE TENGA TODOS LOS MUNICIPIOS

              #Arroja 2469 municipios; seguimos...

complete_2021 <- parte_2021 |>    # REF-V21 HACEMOS EL 'joint' entre 'parte_2021' y 'cierres_2021Q4'
  left_join(                      # PARA VER EL TENER 'suc_21Q2' Y 'suc_21Q4_cierre' EN COLUMNAS 
    cierres_2021Q4                # JUNTAS PARA POSTERIORMENTE COMPARAR EL CAMBIO 
    , by = 'cve_mun'
  )
nrow(complete_2021)               # REVISAMOS QUE SIGA TENIENDO LA MISMA CANTIDAD DE MUNICIPIOS
          
              #Arroja 2469 municipios; seguimos...

quedan_en_0 <- complete_2021 |> 
    filter(
      suc_21Q2 > 0 & 
      suc_21Q4_cierre == 0
    )
nrow(quedan_en_0)

              #REF-V22 Arroja 9, es decir, los municipios que en el 'baseline' cerraron
              #en 2021Q4, fueron parte de los cierres, son los mismos 9 que reporta 
              #la documentación


incierta <- clean_bancos |>       
  filter(                         # REF-V23 CREAMOS OTRO OBJETO QUE TENGA LOS MUNICIPIOS           
    is.na(suc_bienestar)          # CON 'NA's' 
  ) |>                                   
  distinct(cve_mun)
nrow(incierta)

            #Arroja que 3 municipios tiene 'NA's' ,por lo tanto, no sabemos el dato 
            #ni cuando fue la primer llegada de la sucursal porque pudo ser en este 
            #trimestre, es contingente.

negativos <- var_3 |>             # REF-V24 CREAMOS UN OBJETO QUE MARQUE LOS MUNICIPIOS
  filter(                         # CON UNA DIFERENCIA NEGATIVA ENTRE 24Q2 - 21Q2,
    delta_bancos < 0              # POR ELLO USAMOS EL OBJETO 'var_3' QUE YA CONTIENE
  )                               # ESTOS DATOS.
                                
nrow(negativos)                   # COMPROBAMOS QUE SEAN 4 NEGATIVOS

            #Arroja municipios 4 negativos, por lo tanto, confirmamos 

var_5 <- var_5 |>                 # REF-V25 SOBRE NUESTRO OBJETO DE LA QUINTA VARIBALE CREAMOS      
  mutate(                         # LA VARIABLE DE 'revision' QUE DA LOS VALORES DE:
    revision = case_when(         #   ~ 'No se sabe su llegada': CUANDO EXISTEN NA's EN ALGUN PERIODO  
      cve_mun %in%                #      PERDEMOS LA POSIBILIDAD DE DETERMINAR LA LLEGADA DE UNA SUCURSAL 
        incierta$cve_mun ~        #   ~ 'Quedan en 0': ES PARA LOS MUNICIPIOS QUE SE REGISTRABAM EN 21Q2 Y SE
        'No se sabe su llegada',  #       DEJARON DE PERCIBIR EN 21Q4. ESTE VALOR SE CONDICIONA ANTES QUE EL DE 
      cve_mun %in%                #      'Delta NEGATIVA', POR ELLO, EL MUNICIPIO '15006' POSTERIORMENTE NO ES
        quedan_en_0$cve_mun ~     #       TOMADO POR EL VALOR 'Delta NEGATIVA' AUNQUE TAMBIEN PERTENECE A ESE 
        'Quedan en 0',            #       CONJUNTO DE VALORES, CONSECUENTEMENTE SOLO HAY 3 NEGATIVOS Y NO 4 COMO ANTES
      cve_mun %in%                #   ~ 'Delta NEGATIVA': ESTA REPORTA LOS MUNICIPIOS QUE TIENE MENOS SUCURSALES  
        negativos$cve_mun ~       #      EN 2024Q2 QUE DURANTE EL TRIMESTRE DEL 'BASELINE':2021Q2
        'Delta NEGATIVA',               
      TRUE ~ 'ninguna'                    
    )
  )

var_5 |> 
   summarise(
    tot_quedan_en_0 = sum(
      revision == 'Quedan en 0'
    ),
    tot_negativos = sum(
      revision == 'Delta NEGATIVA'
    ),
    tot_inciertos = sum(
      revision == 'No se sabe su llegada'
    ),
    tot_NO_necesitan_rev = sum(
      revision == 'ninguna'
    ),
    tot_necesitan_rev = sum(
      revision %in% c(
        'Quedan en 0',
        'Delta NEGATIVA',
        'No se sabe su llegada')
      )
  ) 


            #verificamos que todo sea coherente, 9 quedan en 0, hay 3 negativos, 3 inciertos y sin revision 2454
            #en total 15 + 2454 = 2469 que es igual al numero de municipios. 

glimpse(var_5)                    # REF-V26 VERIFICAMOS QUE TENGAMOS QUE TODO SIGA CONSTANTE  
n_distinct(var_4$cve_mun)         # FILAS Y MUNICIPIOS DISTINTOS; Y BUSCAMOS NA's
nrow(var_5)
sum(is.na(var_5))
            
            #Dado que confirmamos tener 2,469 filas, y no NA's y municipios distintos; seguimos...

################################################################################
###               FIN DE CONSTRUCCION DE VARIABLES POR MUNICIPIO             ###
################################################################################

###--------------------------------------------------------------------------###
###              CONSTRUCCIONS DE LA BASE: BANCOS_MUNICIPIO                  ###
###--------------------------------------------------------------------------###

bancos_municipio <- var_1 |>      # REF-V27 PEGAMOS LOS 5 OBJETOS QUE CONTIENEN NUESTRAS 
  left_join(                      # 5 VARIABLES EN UN SOLO OBJETO QUE ES NUESTRA 
    var_2, by = 'cve_mun') |>     # NUEVA BASE DE DATOS: 'bancos_municipio'
  left_join(
    var_3, by = 'cve_mun') |> 
  left_join(
    var_4, by = 'cve_mun') |> 
  left_join(
    var_5, by = 'cve_mun')

glimpse(bancos_municipio)         # REF-V28 REVISAMOS LAS 8 COLUMNAS Y SUS TIPOS 
colSums(is.na(bancos_municipio))
n_distinct(
  bancos_municipio$cve_mun)
nrow(bancos_municipio)

            #Arroja 2469 filas y 2469 municipios distintos, por lo tanto, ningun 'join'
            #duplico filas. Hay 988 NA's, todos en 'llegada_21Q3_24Q1': 488 son municipios
            #que ya tenian Bansefi en 2021Q2 (no hay llegada que fechar) y 500 nunca
            #recibieron sucursal. Para distinguirlos usamos 'bansefi_21Q2'. Conservamos
            #'suc_21Q2' y 'suc_24Q2' para poder verificar 'delta_bancos'; seguimos...

###--------------------------------------------------------------------------###
###              FIN: CONSTRUCCIONS DE LA BASE: BANCOS_MUNICIPIO             ###
###--------------------------------------------------------------------------###

write_csv(bancos_municipio, here('Clean_Data', 'Base_bancos_municipio.csv')) # SE ESCRIBE Y SE GUARDA EL .csv DE LA BASE LIMPIA
write_rds(bancos_municipio, here('Clean_Data', 'Base_bancos_municipio.rds')) # SE ESCRIBE Y SE GUARDA EL .rds DE LA BASE LIMPIA. 




    
    
    
    
    