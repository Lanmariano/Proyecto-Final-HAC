  if (!require ("pacman")) install.packages ("pacman") 
  pacman::p_load (here, tidyverse)
  
  ################################################################################
  ###                   IMPORTAMOS LA BASE(s) DE DATOS                         ###
  ################################################################################
  
  # REF-B01 Base tratada que contiene los bancos del bienestar por trimestre 
  base_bancos_bienestar <- read_csv(
    here('Raw_Data','datos_sucursales_bienestar','sucursales_bienestar_obs.csv') 
    , locale = locale(encoding = 'UTF-8')
    , guess_max=9999)
  glimpse(base_bancos_bienestar)
  
  # REF-B02 Base de marginación que es el molde general
  clean_base_marginacion <- read_rds(  
    here('Clean_Data', 'clean_base_marginacion.rds'))
  glimpse(clean_base_marginacion)
  
  ################################################################################
  ###                 LIMPIEZA: BASE DE BANCOS DEL BIENESTAR                   ###
  ################################################################################
                                  
  base_bancos_bienestar |>        # REF-B03 COMPROBAMOS QUE EL ID = 'cve_mun' SEA DE 5 CARACTERES PARA
    count(nchar(cve_mun))         # PODER HACER EL MERGE CON LAS OTRAS BASES
  
            #dado que arroja 5 caracteres para todos los codigos, sabemos que la 
            #variable 'cve_mun' cumple con el formato para su codigo municipal 
            #ya no es necesario agregar o quitar ceros; seguimos ...
                                                     
  n_distinct(                     # REF-B04 HALLAMOS QUE EL NUMERO DE MUNICIPIOS DISTINTOS EN LA BASE
    base_bancos_bienestar$cve_mun)
                    
            #!!! dado que el número de municipios es 2475, es decir, 6 mas que la base de 
            #marginacion con 2469 municipios; entonces es necesario tratar los datos
  
  
  lista_periodos <- unique(       # REF-B05 INDAGAMOS CUANTOS PERIODOS DISTINTOS HAY PARA         
    base_bancos_bienestar$periodo)# UBICAR AQUELLOS QUE NOS INTERESAN, ES DECIR EL
  lista_periodos                  # INTERVALO DE 2021Q2–2024Q2
  n_distinct(lista_periodos)
  
  
  clean_bbb <- base_bancos_bienestar |> 
    filter(                       # REF-B06 FILTRAMOS LA BASE POR FILAS PARA QUEDARNOS UNICAMENTE 
      periodo >= '2021Q2',        # CON LOS DATOS QUE ENTRAN EN EL INTERVALO DE INTERES:
      periodo <= '2024Q2')        # 2021Q2–2024Q2. 
  
  n_distinct(clean_bbb$periodo)   # REF-B07 COMPROBAMOS QUE SEAN 13 PERIODOS UNICAMENTE 
  
            #dado que arroja 13 sabemos que tenemos el intervalo bien definido; seguimos ...
  
  clean_bbb |>                    # REF-B08 COMPROBAMOS QUE NO HAY DUPLICADOS
    count(cve_mun, periodo) |> 
    filter(n > 1)
    
            #dado que el tibble arrojado es de 0 filas x 3 columnas, sabemos que 
            #no hay duplicados; seguimos ...
    
  clean_bbb <- clean_bbb |>       # REF-B09 SELECCIONAMOS SOLO LAS VARIABLES QUE NOS INTERESAN
    select(                       # LA JUSTIFICACION SE ENCUENTRA EN LA SECCION DE 'DATOS'
      cve_mun, periodo, 
      suc_bienestar,
      suc_bienestar_obs,
      fuente_obs,
      sospechoso_banjercito_nuevo
    )
  
  glimpse(clean_bbb)              # REF-B10 COMPROBAMOS QUE SOLO NOS QUEDAN LAS VARIABLES QUE QUEREMOS
  
            #dado que observamos solo 6 columnas/variables; seguimos ... 
  
  ### A CONTINUACION, SE TRATAN LOS SEIS MUNICIPIOS EXTRAS DE 'base_bancos_bienestar' ### 
  
  setdiff(                        # REF-B11 BUSCAMOS AQUELLOS 6 MUNICIPIOS QUE NO SE ENCUENTRAN EN LA 
    base_bancos_bienestar$cve_mun,# BASE DE MARGINACION
    clean_base_marginacion$CVE_MUN
    )
  
            #ahora podemos ubicar que los municipios con los códigos: "02007", "04013", "12082", "12083",
            #"12084" & "12085", de 'base_bancos_bienestar' no se encuentran en 'clean_base_marginacion'
  
  setdiff(                        # REF-B12 AHORA BUSCAMOS LOS MUNICIPIOS DE LA BASE 'clean_bbb'(QUE ES LA BASE DE BANCOS ACOTADA A NUESTRO INTERVALO)
    clean_bbb$cve_mun,            # QUE NO SE ENCUENTRAN EN 'clean_base_marginacion' QUE ES EL 'CAST/MOLDE' DE LOS MUNICIPIOS.
    clean_base_marginacion$CVE_MUN # DE ESTA FORMA PODEMOS REPORTAR AQUELLOS MUNICIPIOS QUE EXISTEN EN NUESTRO INTERVALO ACOTADO PERO QUE 
  )                               # NO EXISTEN EN 'clean_base_marginacion' DEL 2020.
  
            #ahora sabemos que los municipios con los códigos: "02007", "04013", "12082" & "12084"
            #pertenecen al intervalo: 2021Q2–2024Q2, sin embargo, no existían en el 2020.
            #el complemento es = 12083 y 12085, el cual no pertenece a nuestro intervalo 
            #ni al año 2020
  
  
  base_bancos_bienestar |>        # REF-B13 BUSCAMOS A QUE PERIODO CORRESPONDEN LOS DOS MUNICIPIOS                    
    filter(cve_mun %in% c(        # QUE FALTABAN POR UBICAR 
      '12083',                          
      '12085')) |>                         
    group_by(cve_mun) |>              
      summarise(                     
        primer_periodo = min(periodo)
        )
                                     
            #ahora sabemos que los municipios '12083' & '12085' corresponden 
            #a trimestre '2025Q1'; seguimos ...
  
  
  setdiff(                        # REF-B14 BUSCAMOS QUE MUNICIPIOS DE LA BASE DE MARGINACION NO SE 
   clean_base_marginacion$CVE_MUN,# ENCUENTRAN EN LA BASE DE BANCOS DEL BIENESTAR
   clean_bbb$cve_mun           
  )
            #dado que nos arroja 'character(0)' sabemos que todos los municipios de la base 
            #de marginacion se encuentran en la base de bancos del bienestar; seguimos...
  
  
  marginacion_y_bancos <- clean_base_marginacion |> # REF-B15 CREAMOS UN CONJUNTO 'marginacion_y_bancos' QUE ES UN SEMI_JOIN
    semi_join(                                      # DONDE: X = clean_base_marginacion & Y = clean_bbb. 
      clean_bbb
      , by = c('CVE_MUN' = 'cve_mun')
    ) 
  glimpse(marginacion_y_bancos)
            
            #El 'semi_join' en este caso genera 2,469 filas y 8 columnas, usando como referencia
            #clean_base_marginacion$CVE_MUN (x) y clean_bbb$cve_mun (y). Es la misma lógica que el 
            #codigo anterior pero cambiando X <-> Y. Asi confirmamos que todos los municipios de 
            #'clean_base_marginacion' = 2,469, existen en la base 'clean_bbb' 
  
  
  bancos_y_marginacion <- clean_bbb |> # REF-B16 CREAMOS UN CONJUNTO 'bancos_y_marginacion' QUE ES UN SEMI_JOIN
    semi_join(                         # DONDE: X = clean_bbb & Y = clean_base_marginacion.
       clean_base_marginacion          # ESTE CONJUNTO ES ESCENCIAL PUES CONTIENE TODOS LOS MUNICIPIOS Y
      , by = c('cve_mun' = 'CVE_MUN')  # BANCOS DEL BIENESTAR DE NUESTRO INTERVALO DE INTERES, QUE TAMBIEN 
      )                                # EXISTEN EN LA BASE DE MARGINACION QUE USAMOS COMO 'CAST' 
  glimpse(bancos_y_marginacion)
  
            #El 'semi_join' en este caso genera 32,084 filas y 6 columnas, usando como referencia
            #clean_bbb$cve_mun(x) y clean_base_marginacion$CVE_MUN(y). Esto implica que R tomó la
            #base X y filtró todos los municipios de la base X que también estan en la base Y. 
            #notese que de 32,099 filas ahora hay 32,084, eso corresponde a que no están considerados
            #los municipios "02007", "04013", "12082" & "12084" porque no existen en 'clean_base_marginacion'
   
  
  sum(is.na(bancos_y_marginacion))# REF-B17 BUSCAMOS TODOS LOS NA's del conjunto 'bancos_y_marginacion'
  
            #dado que arroja 10 NA's, a continuación debemos identificarlos y tratarlos 
  
  NAs_per_col <- bancos_y_marginacion |>  # REF-B18 PARA IDENTIFICAR LOS 'NA's' EMPEZAMOS POR BUSCAR EN TODAS LAS VARIABLES 
    summarise(across(                     # CON 'across()', AQUELLAS QUE CONTIENEN NA's. 
      cve_mun:sospechoso_banjercito_nuevo    
      , \(x) sum(is.na(x))))              # Source - https://stackoverflow.com/a/67968570
  glimpse(NAs_per_col)                    # Posted by YCR             
  NAs_per_col                             # Retrieved 2026-11-27, License - CC BY-SA 4.0
  
            #dado que 'suc_bienestar' &  'sospechoso_banjercito_nuevo' son las variables con 'NA's',
            #ahora es necesario identificar si estos 'NA's' intersectan en fila, es decir, que haya 
            #dos 'NA's' por fila. Además, tambien necesario identificar los codigos municipales y
            #periodos. 
                      
  NAs_rows <- bancos_y_marginacion |>     # REF-B19 FILTRAMOS LAS FILAS QUE TIENEN 'NA's' EN LAS VARIABLES    
    filter(is.na(suc_bienestar) &         # 'suc_bienestar' &  'sospechoso_banjercito_nuevo', Y LUEGO
    is.na(sospechoso_banjercito_nuevo)    # SELECCIONAMOS ESTAS DOS VARIABLES MAS 'cve_mun' y  'periodo' 
           )|>                            # QUE NOS PERMITE IDENTIFICAR LOS MUNICIPIOS QUE NO TIENEN  
    select(cve_mun,                       # DATOS EN ESTAS VARIABLES.     
         periodo,                     
         suc_bienestar,
         sospechoso_banjercito_nuevo)
  glimpse(NAs_rows)
  NAs_rows   
                          
            ###!!! la base de datos 'base_bancos_bienestar' usa dos fuentes para construir la base de datos.
            ###    Nuestra fuente de la base de datos -> 'base_bancos_bienestar'= 'sucursales_bienestar_obs.csv' 
            ###    declara en su notebook que se utilizaron dos fuentes distintas para construir la base, este 
            ###    hecho es la razón de tener 5 NAs. La justificación completa se encuentra en el documento.  
  
  
  
  n_municipios <- n_distinct(      # REF-B20 DECLARAMOS 'n_municipios' COMO TODO LOS MUNICIPIOS QUE PODEMOS USAR 
    bancos_y_marginacion$cve_mun)  # PORQUE ESTAN EN LA BASE DE MARGINACION = 2469     
  n_municipios
  
  n_periodos <-n_distinct(         # REF-B21 DECLARAMOS 'n_periodos' COMO TODOS LOS PERIODOS TRIMESTRALES        
    bancos_y_marginacion$periodo)  # CORRESPONDIENTES A NUESTRO INTERVALO DE INTERES = 13 
  n_periodos 
  
  #IDEAL
  n_municipios * n_periodos        # REF-B22 MULTIPLICAMOS 'n_municipios * n_periodos PARA OBTENER EL PRODUCTO 
                                   # EQUIVALENTE A TODOS LOS DATOS QUE DEBERIAMOS TENER = 32097. LOS 2469
                                   # MUNICIPIOS DEBERIAN CORRESPONDER INDIVIDUALMENTE CON 13 PERIODOS
  
  #FUENTE
  nrow(bancos_y_marginacion)       # REF-B23 EL NUMERO DE FILAS DEL CONJUNTO 'bancos_y_marginacion' ES EQUIVALENTE 
                                   # A TODAS LAS OBSERVACIONES DE LA BASE DE BANCOS QUE TIENE UNA CORRESPONDENCIA 
                                   # EN EL 'CAST' DE MUNICIPIOS QUE ES LA BASE DE MARGINACION 
  
  n_municipios * n_periodos - nrow(       # REF-B24 BUSCAMOS LA DIFERENCIA ENTRE IDEAL Y FUENTE 
    bancos_y_marginacion) 
  
            #asi encontramos que existen 13 observaciones de diferencia entre el IDEAL y la FUENTE
            #a continuacion, las identificamos:
  
  c_1 <- bancos_y_marginacion |>   # REF-B25 c_1: comprobacion 1. CONTAMOS EL NUMERO DE MUNICIPIOS 
    count(cve_mun) |>              # DE LA FUENTE Y FILTRAMOS AQUELLOS QUE TIENEN MENOS DE  
      filter(n < n_periodos)       # 13 PERIODOS QUE ES LO IDEAL
  c_1
  
            #nos arroja 6 municipios con menos de 13 periodos. La suma de esos periodos faltantes 
            #debe ser igual a 13 que son las observaciones faltantes para tener la base IDEAL
  
  n_periodos*nrow(c_1)-(sum(c_1$n))
  
            #arroja 13
  
  c_2 <- bancos_y_marginacion |>   # REF-B26 c_2: comprobacion 2. CONTAMOS LOS PERIODOS DE LA FUENTE 
    count(periodo) |>              # QUE SON 13 Y CADA UNO DEBE TENER TODOS  LOS MUNICIPIOS,
      filter(n < n_municipios)     # ENTONCES FILTRAMOS AQUELLOS CON MENOS DE 2469 QUE ES LO 
  c_2                              # IDEAL. 
  
            #nos arroja 3 periodos (2022Q1–Q3) con menos de 2469 municipios contenidos en cada uno, que es justo el 
            #periodo donde hay un cambio de bases. la suma de municipios faltantes debe de ser igual a  13 que son 
            #las observaciones faltantes para tener la base IDEAL
  
  (n_municipios*nrow(c_2))-(sum(c_2$n))
  
            #arroja 13 
  
            #!!! En el documento se encuentra la justificacion completa respecto a los datos faltantes 
            #    encontrados en esta seccion. Seguimos...
  
  ###
  ###
  ###
  
  bancos_y_marginacion |>          # REF-B27 BUSCAMOS QUE NO HAYA VALORES INCOHERENTES EN LA CANTIDAD DE BANCOS DEL
    summarise(                     # BIENESTAR MEDIDO POR TRIMESTRE YA QUE A ESTA MEDICION SE LE RESTARON 
      min_1 = min(                 # LOS BANJERCITO; ASI UBICAMOS LA EXISTENCIA DE NEGATIVOS O NUMEROS NO RAZONABLES 
        suc_bienestar,na.rm = TRUE),
      max_1 = max(
        suc_bienestar,na.rm = TRUE),
      min_2 = min(
        suc_bienestar_obs,na.rm = TRUE),
      max_2 = max(
        suc_bienestar_obs,na.rm = TRUE)
  )
  
            #dado que los minimos son 0 y los maximos 12 y 13, entonces comprobamos que tenemos 
            #numeros reales plausibles 
  
  bancos_y_marginacion |>          # REF-B28 DESGLOSAMOS LAS VARIABLES 'fuente_obs' y 'sospechoso_banjercito_nuevo'        
    count(                                  
      fuente_obs)                                
  bancos_y_marginacion |>                       
    count(
      sospechoso_banjercito_nuevo
    )
  
  bancos_y_marginacion |>          # REF-B29 BUSCAMOS LOS MUNICIPIOS QUE TIENEN SOSPECHA DE TENER UN BANJERCITO             
    select(                        # CONTADO COMO BANCO DEL BIENESTAR. 
      cve_mun,
      periodo,
      sospechoso_banjercito_nuevo,
      fuente_obs
    ) |> 
    filter(
      sospechoso_banjercito_nuevo
    ) |> 
    count(
      cve_mun
    ) 
  
            #observamos que son 8 municipios los que tienen sospecha de tener un posible Banjercito en vez
            #de Banco del bienestar. [15072, 15120, 16022, 20174, 20413, 21108, 23009 & 29017]
  
  ################################################################################
  ###                         FIN DE LA LIMPIEZA                               ###
  ################################################################################
  
  write_csv(bancos_y_marginacion, here('Clean_Data', 'clean_base_bancos_bienestar.csv')) # SE ESCRIBE Y SE GUARDA EL .csv DE LA BASE LIMPIA
  write_rds(bancos_y_marginacion, here('Clean_Data', 'clean_base_bancos_bienestar.rds')) # SE ESCRIBE Y SE GUARDA EL .rds DE LA BASE LIMPIA. 





