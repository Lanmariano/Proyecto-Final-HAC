if (!require ("pacman")) install.packages ("pacman") 
pacman::p_load (here, tidyverse)

################################################################################
###                   IMPORTAMOS LA BASE(s) DE DATOS                         ###
################################################################################

base_marginacion <- read_csv( #REF-M01 base de la conapo 
  here("Raw_Data","datos_marginacion", "marginacion_2020.csv")
    , locale = locale(encoding = "UTF-8"))
glimpse(base_marginacion)

################################################################################
###                     LIMPIEZA: BASE DE MARGINACIÓN                        ###
################################################################################

clean_bm <- base_marginacion |> # REF-M02 AGREGAMOS UN "0" A LA IZQUIERDA DEL ID -> 'CVE_MUN'
  mutate(                       # QUE CORRESPONDE AL CODIGO POR MUNICIPIO. DE ESTA FORMA
    CVE_MUN = if_else(          # PODEMOS HACER EL MERGE CON LA OTRA BASE POSTERIORMENTE.
      nchar(CVE_MUN) == 4, 
      paste0(
        "0",CVE_MUN), 
      as.character(CVE_MUN)
    )
  )
clean_bm |>                     # REF-M03 COMPROBAMOS QUE TODOS LOS ELEMENTOS DE LA COLUMNA 
  count(nchar(CVE_MUN))         # 'CVE_MUN' MANTENGAN 5 CARACTERES. 

          #dado que 'nchar()' arroja que los 2,469 municipios tienen 5 caracteres,
          #sabemos que la variable 'CVE_MUN' cumple con el formato para su codigo municipal;
          #seguimos ...

clean_bm |>                     # REF-M04 ASEGURAMOS QUE NO HAYA DUPLICADOS 
  count(CVE_MUN) |> 
  filter(n > 1)

          #como nos arroja '0' entonces no hay duplicados; seguimos ...

sum(is.na(clean_bm))            # REF-M05 BUSCAMOS {MISSING VALUES} HACIENDO QUE R RESUMA
                                # CUANTOS NA's hay

          #dado que no hay NA's; seguimos ...

accentless <- function(       # REF-M06 Cita de donde sacamos la función: 
    mod                         # Source - https://stackoverflow.com/a/75843920
    ) {                         # Posted by Dave Jarvis
  chartr(                       # Retrieved 2026-11-23, License - CC BY-SA 4.0                         
    "áéóūáéíóúÁÉÍÓÚýÝàèìòùÀÈÌÒÙâêîôûÂÊÎÔÛãõÃÕñÑäëïöüÄËÏÖÜÿçÇ",  # CREAMOS ESTA FUNCION PARA 
    "aeouaeiouAEIOUyYaeiouAEIOUaeiouAEIOUaoAOnNaeiouAEIOUycC",  # DESHACERNOS DE LOS ACENTOS
    mod)
}

clean_bm <- clean_bm |>         # REF-M07 APLICAMOS LA FUNCION A LAS COLUMNAS DESEADAS
  mutate(
    across(c(NOM_MUN,NOM_ENT),accentless)
  )

accents_left <- str_detect(     # REF-M08 COMPROBAMOS QUE LOS ACENTOS SE HAYAN IDO
  c(
    clean_bm$NOM_MUN,
    clean_bm$NOM_ENT
    ), 
  "[áéóūáéíóúÁÉÍÓÚýÝàèìòùÀÈÌÒÙâêîôûÂÊÎÔÛãõÃÕñÑäëïöüÄËÏÖÜÿçÇ]"
)
any(accents_left)

          #dado que nos arroja 'FALSE' sabemos que no quedan acentos; seguimos ... 

clean_bm |>                     # REF-M09 COMPROBAMOS QUE HAYA 32 ESTADOS 
  distinct(CVE_ENT, NOM_ENT) |> 
count()
          
          #dado que nos arroja n = 32 estados distintos; seguimos ... 

unique(clean_bm$GM_2020)        # REF-M10 VEMOS CUANTOS NIVELES MANEJA LA VARIABLE 'GM_2020'
clean_bm <- clean_bm |>         # REF-M11 TRANSFORMAMOS LOS NIVELES DE 'GM_2020' DE TEXTO 'chr' 
  mutate(                       # A FACTOR 'fct' PARA PODER USARLO FACILMENTE EN LOS PLOTS
    GM_2020 = factor(
      GM_2020, levels = c(
        'Muy bajo',
        'Bajo',
        'Medio',
        'Alto',
        'Muy alto')
      )
    )

sum(is.na(clean_bm))            # REF-M12 COMPROBAMOS QUE DESPUES DE CONVERTIR A FACTOR LA VARIABLE 
                                # 'GM_2020' NO SE HAYAN CONVERTIDO EN NA's ALGUNOS ELEMENTOS

          #dado que la suma de NA's arroja 0 sabemos que no hubo distorsiones en la base; seguimos ...

glimpse(clean_bm)               # REF-M13 COMPROBAMOS QUE EN EFECTO LA VARIABLE 'GM_2020' HAYA PASADO
                                # DE <chr> A <fct> 
          
          #dado que notamos el cambio a <fct>; seguimos ...                          

clean_bm <- clean_bm |>         # REF-M14 NOS DESHACEMOS DE LAS COLUMNAS/VARIABLES QUE NO USAREMOS: 
  select(-c(                    # ANALF, SBASC, OVSDE, OVSEE, OVSAE, OVPT, VHAC & PO2SM.
    ANALF : VHAC, 
    PO2SM,
    )
  )       

glimpse(clean_bm)               # REF-M15 NOS ASEGURAMOS DE TENER SOLO LAS VARIABLES DESEADAS:
                                # POB_TOT (variable de ponderación), CVE_ENT, NOM_ENT, CVE_MUN, NOM_MUN, 
                                # IM_2020 (este indice es "contraintuitivo", entre más 
                                # alto sea hay menos marginación ), GM_2020 & IMN_2020, & PL.5000

################################################################################
###                         FIN DE LA LIMPIEZA                               ###
################################################################################


dir.create(here('Clean_Data'), showWarnings = FALSE)  # CREAMOS CARPETA PARA GUARDAR LOS DATOS LIMPIOS 
write_csv(clean_bm, here('Clean_Data', 'clean_base_marginacion.csv')) # SE ESCRIBE Y SE GUARDA EL .csv DE LA BASE LIMPIA
write_rds(clean_bm, here('Clean_Data', 'clean_base_marginacion.rds')) # SE ESCRIBE Y SE GUARDA EL .rds DE LA BASE LIMPIA. 
                                                                      # ESTE SE ESCRIBE PORQUE GUARDA EL CAMBIO A FACTOR DE
                                                                      # LA VARIABLE 'GM_2020'

