if (!require ("pacman")) install.packages ("pacman") 
pacman::p_load (here, tidyverse)

################################################################################
###                   IMPORTAMOS LA BASE(s) DE DATOS                         ###
################################################################################

# REF-E01 Base raw de votos por fecha 
votos_mun_magar <- read_csv(
  here('Raw_Data', 'datos_electoral','magar','aymu1970-on.coalAgg.csv'))
glimpse(votos_mun_magar)


# REF-E02 Base limpia de marginacion, el molde
clean_base_marginacion <- read_rds(  
  here('Clean_Data', 'clean_base_marginacion.rds'))
glimpse(clean_base_marginacion)

# REF-E03 Base maestra tratada por Razo
base_maestra_Razo <- read_rds(  
  here('Raw_Data','datos_electoral', 'base_maestra_Razo.rds'))
glimpse(base_maestra_Razo)

################################################################################
###                        LIMPIEZA: BASE ELECTORAL                          ###
################################################################################

clean_electoral <- votos_mun_magar |>   # REF-E04 CREAMOS UN OBJETO QUE CONSERVE SOLO LAS   
  select(                               # VARIABLES QUE NOS INTERESAN. 'inegi' POR 
    inegi,                              # EL ID, 'date' POR EL PERIODO, 'status' PARA
    date,                               # SABER COMO OCURRIO ESA ELECCION, Y 'win' 
    status,                             # PARA SABER EL PARTIDO GANADOR. 
    win
  )
glimpse(clean_electoral)
nrow(clean_electoral)
colSums(is.na(clean_electoral))
clean_electoral |> 
  filter(is.na(date))

            #Arroja 36,725 filas, 4 columnas (las que nos interesan, justificacion
            #completa en el documento) y 1 NA en la columna de 'date' que corresponde 
            #al municipio 16056 segun la clave del INEGI; seguimos...

clean_electoral <- clean_electoral |> 
  filter(                               # REF-E05 FILTRAMOS DE NUESTRO 'BASELINE' HACIA ABAJO
    date < 20210101,                    # CON LA COLUMNA 'date' < 20210101; LUEGO,
    !is.na(inegi)                       # FILTRAMOS LOS CODIGOS QUE SON DISTINTOS DE 
  )                                     # 'NA's' EN LA COLUMNA 'inegi'
  nrow(clean_electoral)

            #Dado que arroja 32,666, buscamos la diferencia sustrayendo esta resultado
            #al resultado antes de filtrar

nrow(votos_mun_magar) - nrow(clean_electoral)                           

            #Arroja 4058 QUE CORRESPONDE AL NUMERO DE ELECCIONES DESPUES DE 2021-01-01, y 
            #una fila sin fecha que es 16056 notada anteriormente
            
ultima_eleccion <- clean_electoral |>   # REF-E06 BUSCAMOS HASTA QUE FECHA TENEMOS ELECCION
  group_by(
    inegi
    ) |>
  filter(date == max(date)
         ) |> 
  ungroup() 

ultima_eleccion |>                      # REF-E07 REVISAMOS QUE HAYA DISTINTAS FECHAS PARA COMPROBAR 
  distinct(date)                        # QUE NO SE HAYA HECHO SOBRE UN SOLO PERIODO max. GENERAL

              #Dado que arroja distintos periodos podemos asumir que no se filtro sobre el 
              #periodo max general sino municipal

nrow(ultima_eleccion)                   # REF-E08 REVISAMOS EL NUMERO DE FILAS QUE TIENE EL OBJETO
n_distinct(ultima_eleccion$inegi)       # REVISAMOS EL CUANTOS MUNICIPIOS DISTINTOS HAY 

            #Esperariamos encontrar la misma cantidad de ambas lineas; sin embargo, hay 2470
            #filas y 2468 municipios distintos quiere decir que hay dos municipios duplicados

duplicados <- ultima_eleccion |>        # REF-E09 CREAMOS UN OBJETO QUE CONTENGA LOS DUPLICADOS
  count(inegi) |> 
  filter(                               # FILTRAMOS CON 'n>1' PARA OBTENER LAS CLAVES QUE 
    n > 1                               # QUE EL CONTEO, CUENTA DOS VECES
    )
duplicados

n_distinct(duplicados$inegi)            # REF-E10 VEMOS QUE SUS CLAVES SEAN DISTINTAS Y POR LO TANTO,
                                        # COMPROBAR 2 MUNICIPIOS DISTINTOS

            #Arroja dos municipios distintos entonces confirmamos que se duplicaron: 20130
            #Y 21175

ultima_eleccion |>                      # REF-E11 BUSCAMOS EL RESTO DE DATOS SOBRE LAS OBSERVACIONES
  filter(                               # 20130 Y 21175; FILTRAMOS CODIGO DE INEGI Y DENTRO DE 
    inegi %in% duplicados$inegi         # ESTOS, CUALES ESTAN EN EL OBJETO DE 'duplicados'
  )
              
            #Arroja un tibble y observamos 'date': 2018-12-09 y 2018-07-01; tambien los 
            #'status': appointed y cancelled; por ultimo 'win': concejomunicipal y 0,
            #las elecciones canceladas para nuestro analisis son removidas pues se fueron
            #y hay justificacion al respecto: notas de Magar, columna notas de 
            #aymu1970-on.coalAgg.csv (repositorio emagar/elecRetrns)

sin_duplicados <-                       # REF-E12 CREAMOS UN OBJETO QUE TENGA LAS ELECCIONES
  ultima_eleccion |>                    # NO CANCELADAS DE LOS DUPLICADOS
  filter(!
    (inegi %in% 
      duplicados$inegi &
    status == 'cancelled'
  )
  )
sin_duplicados
n_distinct(sin_duplicados$inegi)
nrow(sin_duplicados)                    # VEMOS EL NUMERO DE FILAS
           
            #Esperabamos tener entonces el mismo numero de filas que de municipios distintos 
            #sacando los duplicados con status de 'cancelled' y se confirma; seguimos...

sin_duplicados |>                       # REF-E13 REVISAMOS TODOS LOS VALORES DE LA VARIABLE 'win'
  distinct(
    win
  )
       
              #Arroja 89 valores distintos dentro de la variable 'win'; sin embargo, no necesitamos 
              #todos los valores individualmente para analizar si no identificar 3 categorias: 
              #
              #   sin_partido ~ si el valor es igual '0' o 'concejomunicipal' entonces lo 
              #                 contamos 'sin_partido' porque no puede entrar en nuestro analisis,
              #                 tambien asignamos este valor a las elecciones antes de 2016-01-01,
              #                 y a las elecciones anuladas por tanto canceladas
              #
              #   morena_true ~ si la coalicion o partido ganador contiene o es morena  
              #                 entonces se suma en esta columna
              #
              #   morena_false ~ si gobierna cualquier otro partido o independiente 
              #
              #el orden importa proque cuando asignemos estos 3 valores a cada municipio 
              #con 'case_when' entonces el valor: 'sin_partido' va  seleccionar 4 valores 
              #especificos que luego no tomaran el valor: 'morena_false' puesto que ya estan 
              #separados; además, este recogerá todos los municipios con elecciones antes de
              #2016-01-01 y las elecciones anuladas/canceladas. Posteriormente, 'morena_true'
              #es el valor asignado a las elecciones cuyo ganador tenga en su string 'morena'
              #y el resto de valores = TRUE son 'morena_false'

# REF-E14  date < 20160101: SOLO LAS ELECCIONES DE 2016 A 2020 DAN UN ALCALDE EN FUNCIONES EN 2021T2.
#  LA MAS ANTIGUA QUE SIGUE VIGENTE ES TLAXCALA 2016 (60 MUNICIPIOS; PERIODO 2017-2021).
#  ENTRE 2008 Y 2014 NO HAY NINGUNA "ULTIMA ELECCION". LOS 9 CASOS ANTERIORES A 2016 QUE
#  QUEDAN FUERA DEL CORTE DE 2016  NO TIENEN ALCALDE DE PARTIDO EN 2021T2:
#    - 6 DE OAXACA (ULTIMA ELECCION 1995; 20016, 20082, 20310, 20348, 20367, 20400): 
#      PASARON A USOS Y COSTUMBRES EN 1995/1998
#    - CHERAN, MICH. (16024; ULTIMA ELECCION 2007): USOS Y COSTUMBRES DESDE 2011
#    - AYUTLA DE LOS LIBRES, GRO. (12012; ULTIMA ELECCION 2015): USOS Y COSTUMBRES DESDE 2018
#    - 7999 (2015): NO ES MUNICIPIO, ES LA ZONA EN LITIGIO CHIAPAS-OAXACA
#  FUENTE: NOTAS DE MAGAR, COLUMNA 'notas' DE aymu1970-on.coalAgg.csv (emagar/elecRetrns).
#  LOS 411 DE OAXACA (1992) Y LOS 4 DE BCS (1971) YA ERAN USOS Y COSTUMBRES / DATOS VIEJOS.
# REF-E15   status == 'cancelled': LA CONDICION PARA 'cancelled' SE DEBE A QUE SIGUEN HABIENDO TRES
# STATUS CON ESTE VALOR DEBIDO A QUE SE ANULO AL GANADOR 

elecciones_win_morena <-                # REF-E16 CREAMOS UN OBJETO QUE CONTENGA LOS VALORES QUE QUEREMOS ASIGNAR  
  sin_duplicados |>                     # EN ESTE CREAMOS LA COLUMNA 'morena_wins' Y USANDO 'case_when()' +
  mutate(                               # 'str_detect()' LOGRAMOS CREAR LOS 3 VALORES DESEADOS ASIGNADOS A 
    morena_wins = case_when(            # CADA ELECCION
      win == '0' 
        ~ 'sin_partido',
      win == 'concejomunicipal' 
        ~ 'sin_partido',
      date < 20160101                  
        ~ 'sin_partido', 
      str_detect(win, 'morena') 
        ~ 'morena_true',
      status == 'cancelled'            
        ~'sin_partido',                 
      TRUE ~ 'morena_false'            
    )
  )
elecciones_win_morena

glimpse(elecciones_win_morena)          # REF-E17 VERIFICAMOS QUE TENGAMOS QUE TODO SIGA CONSTANTE  
n_distinct(elecciones_win_morena$inegi) # FILAS Y MUNICIPIOS DISTINTOS; Y BUSCAMOS NA's
nrow(elecciones_win_morena)
sum(is.na(elecciones_win_morena))
            
              #Dado que arroja 2468 municipios distintos y 2468 filas sabemos que no hay duplicados, ademas
              #no tenemos 'NA's'; seguimos...

elecciones_win_morena |> 
  summarise(
    morena_true = sum(
      morena_wins == 'morena_true'),
    morena_false = sum(
      morena_wins == 'morena_false'),
    sin_partido = sum(
      morena_wins == 'sin_partido' 
    )
  )

            #REF-E18 Arroja morena_true = 381, morena_false = 1658, sin_partido = 429, total = 2468
            #confirmamos que la suma de valores es igual al numero de muncipios, por lo tanto, 
            #uno por eleccion.

### REF-E19 !!! LA VARIABLE 'inegi' DE MAGAR ES LA CLAVE MUNICIPAL DEL INEGI (LA MISMA
###     DE CONAPO), NO LA DEL INE: LA CLAVE DEL INE ES LA COLUMNA 'ife' Y ES DISTINTA
###     (e.g. EL LLANO, AGS.: inegi = 1010 = CONAPO 01010; ife = 1011)

elecciones_win_morena |>                # REF-E20 REVISAMOS 3 CONDICIONES DE 'inegi' 1 SI SU CODIGO ES            
  summarise(                            # MAYOR A 5, IGUAL 5 O MENOR A 5 Y CARCTERES
    codigo_mayor_a_5 = sum(
      nchar(inegi) > 5),
    codigo_igual_a_5 = sum(
      nchar(inegi) == 5),
    codigo_menor_a_5 = sum(
      nchar(inegi)  <  5)
    )

            #Arroja 0 para mas de 5 caracteres, 2177 igual a 5, y para codigos menores a 5 
            #caracteres 291;seguimos...

elecciones_win_morena |>                # REF-E21 COMPROBAMOS QUE SEAN 291 CODIGOS DE MUNICIPIOS   
  distinct(                             # DISTINTOS
    inegi) |> 
  filter(
    nchar(inegi) < 5
  ) |> 
nrow()
  
            #Arroja 291, confirmamos codigos distintos y que no hay duplicados; seguimos...



elecciones_formateo <- 
  elecciones_win_morena |>              # REF-E22 AGREGAMOS UN "0" A LA IZQUIERDA DEL ID -> 'inegi'
  mutate(                               # QUE CORRESPONDE AL CODIGO POR MUNICIPIO. DE ESTA 
    inegi = if_else(                    # FORMA PODEMOS HACER EL MERGE CON LAS OTRAS BASES.
      nchar(inegi) == 4, 
      paste0(
        "0",inegi), 
      as.character(inegi)
    )
  )

elecciones_formateo <-                  # REF-E23 RENOMBRAMOS LA COLUMNA 'inegi' POR 'cve_mun' PARA     
  elecciones_formateo|>                 # TENGA EL MISMO PATRON QUE LAS OTRAS BASES
rename(                                      
  cve_mun = inegi                           
)                                         
elecciones_formateo                      

elecciones_formateo |>                  # REF-E24 COMPROBAMOS QUE TODOS LOS ELEMENTOS DE LA COLUMNA 
  count(nchar(cve_mun))                 # 'CVE_MUN' MANTENGAN 5 CARACTERES, QUE SEAN 2468 
                                        # QUE NO HAYA CODIGOS IRRACIONALES
elecciones_formateo |>                  
  summarise(
    codigo_5 = sum(nchar(
      cve_mun) == 5),
    codigo_irracional = sum(nchar(
      cve_mun) != 5)
    )


            #Arroja que todos mantienen 5 caracteres, seguimos teniendo 2468 observaciones de codigos
            #y todos tiene 5 digitos; seguimos...

codigos_nuevos <-                       # REF-E27 BUSCAMOS SI HAY CODIGOS DISTINTOS   
  setdiff(                              # QUE NO CORRESPONDAN A 'elecciones_formateo'
  clean_base_marginacion$CVE_MUN,       # CREAMOS UN OBJETO CON LOS CODIGOS DE LOS MUNICIPIOS
  elecciones_formateo$cve_mun            
)
codigos_nuevos                          

fuera_del_cast <-                       # REF-E26 CREAMOS OTRO OBJETO CON LOS CODIGOS QUE LA BASE QUE
  setdiff(                              # LIMPIAMOS DE MAGAR CONTIENE PERO LA DEL CAST NO
  elecciones_formateo$cve_mun,          
  clean_base_marginacion$CVE_MUN
)
fuera_del_cast

            #Arroja los municipios: "02006" "04012" "07125" "17034" "17035" "17036", estos municipios
            #pertenecen a nuestro molde 'clean_base_marginacion' pero no a la base que hemos limpiado
            #'elecciones_formateo'. Por otra parte, los municipios "03004" "03005" "03006" "03007" "07999"
            #existen en 'elecciones_formateo' pero no en 'clean_base_marginacion' 

clean_base_marginacion |>               # REF-E28 BUSCAMOS LOS CODIGOS NUEVOS QUE INTRODUCE LA BASE DE           
  filter(                               # MARGINACION 
    CVE_MUN %in% codigos_nuevos
  ) |> 
select(                                 # SELECCIONAMOS LAS VARIABLES QUE NOS AYUDEN A IDENTIFICAR 
  CVE_MUN,                              # EL MUNICIPIO Y ANALIZAR SU ESTATUS PARA NUESTRO ANALISIS
  NOM_ENT,
  NOM_MUN
)
            #Arroja excactamente los mismos: "02006" "04012" "07125" "17034" "17035" "17036" codigos de antes
            #+ SUS NOMBRES DE MUNICIPIO E IDENTIDAD, PODEMOS VER 4 ESTADOS DISTINTOS Y 6 MUNICIPIOS DISTINTOS
            #se quedan en nuestro 'join' al final como 'NA's'


votos_mun_magar |>                      # REF-E29 FILTRAMOS USANDO 'as.numeric()' en 'codigos_nuevos'       
  filter(                               # PORQUE LA BASE DE MAGAR LEE 'inegi' COMO NUMEROS NO              
    inegi %in% as.numeric(              # TEXTO
      codigos_nuevos)                             
  ) |>                               
  select(                               # SELECCIONAMOS LAS VARIABLES QUE NOS AYUDEN A IDENTIFICAR 
    inegi,                              # EL MUNICIPIO Y ANALIZAR SU ESTATUS PARA NUESTRO ANALISIS
    date,
    status,
    win
  )

            #De los 6 códigos nuevos, solo 3 aparecen en Magar 2006, 4012, 7125, y todas sus 
            #elecciones son posteriores al corte el 2021-06-06 o después. Los 3 de Morelos: 17034, 17035 y 17036, 
            #no aparecen en la base de Magar nunca


base_maestra_Razo |>                    # REF-E30 BUSCAMOS LOS CODIGOS NUEVOS DE LA BASE DE MAGAR EN LA BASE 
  filter(                               # DE RAZO
    CVE_MUN %in% codigos_nuevos
  ) |> 
  select(
    CVE_MUN,
    morena_alcalde, 
    alc_motivo_na
    )

            #Razo los marca como NA ('sin elección en la base entre 2016 y el corte');
            #coincide con nuestra regla, cuyo corte es el 1-ene-2021

votos_mun_magar |>                      # REF-E31 BUSCAMOS EN LA BASE DE MAGAR LOS MUNICIPIOS FUERA        
  filter(                               # DEL CAST
    inegi %in% as.numeric(                 
      fuera_del_cast)                         
    )|>
  select(
    inegi, 
    yr,
    mun,
    status, 
    notas
  )      

            
            #Los 4 de BCS (3004–3007) tienen su última elección en 1971; según las notas de Magar desaparecieron 
            #y los absorbió La Paz. El 7999 es Belisario Domínguez, zona en litigio entre Chiapas y Oaxaca, 2012 y 2015. 
            #Ninguno está en el cast de marginacion, por eso salen en la unión

elecciones_formateo |>    # REF-E32
  filter(
    cve_mun %in% fuera_del_cast
  ) |> 
  count(morena_wins)

            #Arroja 5 municipios 'sin_partido', no afectan el conteo de municipios ganados por 
            #morena

base_electoral <-                       # REF-E25 EMPEZAMOS A CREAR LA 'base_electoral'. CON UN 'left_join'                 
  clean_base_marginacion |>             # DONDE X= 'clean_base_marginacion' & Y= 'elecciones_formateo
  left_join(                            # Y LO HACEMOS MEDIANTE SUS CODIGOS DE MUNICIPIO: 'CVE_MUN' = 'cve_mun'
    elecciones_formateo,                              
    by = c('CVE_MUN' = 'cve_mun')                        
  )     
glimpse(base_electoral)
count(base_electoral, morena_wins)
n_distinct(base_electoral$CVE_MUN)      # REVISAMOS CUANTOS MUNICIPIOS DISTINTOS TENEMOS
nrow(base_electoral)                    # EL NUMERO DE FILAS Y LAS VARIABLES

            #Arroja 2469 municpios, es decir 1 mas que antes. 1,658 municipios donde morena no 
            #esta en el poder, 381 donde sí, 424 sin partido, y 6 NA's. El codigo extra viene 
            #de que 2,468 -5 +6 = 2469, la diferencia es porque hay 5 municipios no estan en la
            #base marginacion pero si en la de Magar y luego hay 6 que introduce la de marginacion
            #que la base de Magar no tiene estos NA's son municipios que dejamos como:
            #NA's como en la base de Razo ya que no tienen elección en la base entre 2016 y el corte
            #los municipios 02006, 04012 y 07125; luego 17034, 17035 y 17036 no llegan nunca a la base de=
            #Magar porque son de usos y costumbres por lo tanto, podríamos interpretar su condicion de 
            #no tener eleccion como equivalente a 'sin_partido' y así 424 sin_partido + 6 NA = 430 para 
            #nuestra 'base_electoral' 

razo_morena <-    # REF-E33
  base_maestra_Razo |> 
  select(
    CVE_MUN,
    morena_alcalde
  )

validacion_con_Razo <-                  # REF-E34 AHORA HACEMOS EL JOINT CON LA 'base_maestra_Razo' que 
  base_electoral |>                     # NOS APORTA LA COLUMNA 'morena_alcalde'
  left_join(
    razo_morena,
    by = 'CVE_MUN'
  )
validacion_con_Razo |>
count(
  morena_wins,
  morena_alcalde
  )

            #Arroja 4 combinaciones: 1,658 (0), 381 (1), 424 + 6 = 430 (NA). Nuestra regla 
            #coincide con morena_alcalde de Razo en los 2,469 municipios




