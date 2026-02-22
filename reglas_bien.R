install.packages("sets", dependencies = T)

#Establecimiento de libreria
library(sets)


#Establecer universo 1
universollantas <- seq(0.8, 8, 0.1,)

#Establecer universo 2
universoluces <- seq(25, 90, 1,)

#Establecer universo 3
universosonido <- seq(65, 110, 1,)

#Establecer universo 4
universofreno <- seq(2, 10, 0.5,)

#Establecer universo 5
universocalificacion <- seq(0, 50, 1,)

#Creacion de las variables
variables <- set(
  llantas = fuzzy_variable(mala = fuzzy_trapezoid_gset(corners = c(0, 0.8, 1.1, 1.8),universe = universollantas),
                           regular = fuzzy_trapezoid_gset(corners = c(1.4, 2, 3, 4.8),universe= universollantas),
                           buena = fuzzy_trapezoid_gset(corners = c(4, 5, 8, 10),universe= universollantas)),
  
  luces = fuzzy_partition(varnames = c(bajo = 25, ideal = 65, alto = 90), sd = 8, universe = universoluces),
  
  sonido = fuzzy_partition(varnames = c(bajo = 65, moderado = 85, fuerte = 110), sd = 7,universe = universosonido),
  
  frenos = fuzzy_partition(varnames = c(corto = 2, medio = 6, largo = 10), radius = 3, FUN = fuzzy_cone,universe = universofreno),
  
  calificacion = fuzzy_variable(no_optimo = fuzzy_trapezoid_gset(corners = c(-2, 0, 12, 20),universe= universocalificacion),
                                optimo = fuzzy_trapezoid_gset(corners = c(15, 20, 35, 37),universe= universocalificacion),
                                muy_optimo = fuzzy_trapezoid_gset(corners = c(36, 45, 50, 52),universe= universocalificacion))
)


reglas <- 
  set(
    fuzzy_rule( llantas %is% buena && luces %is% bajo && sonido %is% bajo && frenos %is% corto , calificacion %is% muy_optimo),
    fuzzy_rule( llantas %is% buena && luces %is% bajo && sonido %is% moderado && frenos %is% corto , calificacion %is% optimo),
    fuzzy_rule( llantas %is% buena && luces %is% ideal && sonido %is% bajo && frenos %is% corto , calificacion %is% muy_optimo),
    fuzzy_rule( llantas %is% buena && luces %is% ideal && sonido %is% bajo && frenos %is% medio , calificacion %is% muy_optimo),
    fuzzy_rule( llantas %is% buena && luces %is% ideal && sonido %is% moderado && frenos %is% corto , calificacion %is% muy_optimo),
    fuzzy_rule( llantas %is% buena && luces %is% ideal && sonido %is% moderado && frenos %is% medio , calificacion %is% muy_optimo),
    fuzzy_rule( llantas %is% buena && luces %is% ideal && sonido %is% fuerte && frenos %is% corto , calificacion %is% muy_optimo),
    fuzzy_rule( llantas %is% buena && luces %is% alto && sonido %is% bajo && frenos %is% corto , calificacion %is% muy_optimo),
    fuzzy_rule( llantas %is% buena && luces %is% alto && sonido %is% moderado && frenos %is% corto , calificacion %is% muy_optimo),
    fuzzy_rule( llantas %is% regular && luces %is% bajo && sonido %is% bajo && frenos %is% corto , calificacion %is% optimo),
    fuzzy_rule( llantas %is% regular && luces %is% ideal && sonido %is% bajo && frenos %is% corto , calificacion %is% muy_optimo),
    fuzzy_rule( llantas %is% mala && luces %is% bajo && sonido %is% fuerte && frenos %is% corto , calificacion %is% no_optimo),
    fuzzy_rule( llantas %is% regular && luces %is% ideal && sonido %is% moderado && frenos %is% corto , calificacion %is% muy_optimo),
    fuzzy_rule( llantas %is% regular && luces %is% alto && sonido %is% moderado && frenos %is% corto , calificacion %is% optimo),
    fuzzy_rule( llantas %is% regular && luces %is% ideal && sonido %is% fuerte && frenos %is% corto , calificacion %is% optimo),
    fuzzy_rule( llantas %is% regular && luces %is% alto && sonido %is% bajo && frenos %is% corto , calificacion %is% muy_optimo),
    fuzzy_rule( llantas %is% regular && luces %is% alto && sonido %is% fuerte && frenos %is% corto , calificacion %is% optimo),
    fuzzy_rule( llantas %is% mala && luces %is% bajo && sonido %is% moderado && frenos %is% corto , calificacion %is% no_optimo),
    fuzzy_rule( llantas %is% mala && luces %is% alto && sonido %is% moderado && frenos %is% corto , calificacion %is% optimo),
    fuzzy_rule( llantas %is% mala && luces %is% bajo && sonido %is% bajo && frenos %is% corto , calificacion %is% optimo),
    fuzzy_rule( llantas %is% mala && luces %is% alto && sonido %is% bajo && frenos %is% corto , calificacion %is% optimo),
    fuzzy_rule( llantas %is% mala && luces %is% ideal && sonido %is% fuerte && frenos %is% corto , calificacion %is% optimo),
    fuzzy_rule( llantas %is% mala && luces %is% ideal && sonido %is% moderado && frenos %is% corto , calificacion %is% optimo),
    fuzzy_rule( llantas %is% mala && luces %is% ideal && sonido %is% bajo && frenos %is% corto , calificacion %is% muy_optimo),
    
    fuzzy_rule( llantas %is% buena && luces %is% bajo && sonido %is% bajo && frenos %is% medio , calificacion %is% optimo),
    fuzzy_rule( llantas %is% buena && luces %is% bajo && sonido %is% bajo && frenos %is% largo , calificacion %is% optimo),
    fuzzy_rule( llantas %is% buena && luces %is% bajo && sonido %is% moderado && frenos %is% medio , calificacion %is% optimo),
    fuzzy_rule( llantas %is% buena && luces %is% bajo && sonido %is% moderado && frenos %is% largo , calificacion %is% no_optimo),
    fuzzy_rule( llantas %is% buena && luces %is% bajo && sonido %is% fuerte && frenos %is% corto , calificacion %is% optimo),
    fuzzy_rule( llantas %is% buena && luces %is% bajo && sonido %is% fuerte && frenos %is% medio , calificacion %is% no_optimo),
    fuzzy_rule( llantas %is% buena && luces %is% ideal && sonido %is% bajo && frenos %is% largo , calificacion %is% muy_optimo),
    fuzzy_rule( llantas %is% buena && luces %is% ideal && sonido %is% moderado && frenos %is% largo , calificacion %is% optimo),
    fuzzy_rule( llantas %is% buena && luces %is% ideal && sonido %is% fuerte && frenos %is% medio , calificacion %is% optimo),
    fuzzy_rule( llantas %is% buena && luces %is% alto && sonido %is% bajo && frenos %is% medio , calificacion %is% muy_optimo),
    fuzzy_rule( llantas %is% buena && luces %is% alto && sonido %is% fuerte && frenos %is% corto , calificacion %is% optimo),
    fuzzy_rule( llantas %is% buena && luces %is% alto && sonido %is% moderado && frenos %is% medio , calificacion %is% optimo),
    fuzzy_rule( llantas %is% regular && luces %is% bajo && sonido %is% bajo && frenos %is% medio , calificacion %is% optimo),
    fuzzy_rule( llantas %is% regular && luces %is% bajo && sonido %is% moderado && frenos %is% corto , calificacion %is% no_optimo),
    fuzzy_rule( llantas %is% regular && luces %is% bajo && sonido %is% moderado && frenos %is% medio , calificacion %is% optimo),
    fuzzy_rule( llantas %is% regular && luces %is% bajo && sonido %is% fuerte && frenos %is% corto , calificacion %is% no_optimo),
    fuzzy_rule( llantas %is% regular && luces %is% bajo && sonido %is% fuerte && frenos %is% medio , calificacion %is% no_optimo),
    fuzzy_rule( llantas %is% regular && luces %is% ideal && sonido %is% bajo && frenos %is% medio , calificacion %is% muy_optimo),
    fuzzy_rule( llantas %is% regular && luces %is% ideal && sonido %is% moderado && frenos %is% medio , calificacion %is% optimo),
    fuzzy_rule( llantas %is% regular && luces %is% alto && sonido %is% bajo && frenos %is% medio , calificacion %is% optimo),
    fuzzy_rule( llantas %is% regular && luces %is% ideal && sonido %is% fuerte && frenos %is% medio , calificacion %is% optimo),
    fuzzy_rule( llantas %is% mala && luces %is% bajo && sonido %is% bajo && frenos %is% medio , calificacion %is% no_optimo),
    fuzzy_rule( llantas %is% regular && luces %is% alto && sonido %is% fuerte && frenos %is% medio , calificacion %is% no_optimo),
    fuzzy_rule( llantas %is% mala && luces %is% bajo && sonido %is% moderado && frenos %is% medio , calificacion %is% no_optimo),
    fuzzy_rule( llantas %is% mala && luces %is% bajo && sonido %is% fuerte && frenos %is% medio , calificacion %is% no_optimo),
    fuzzy_rule( llantas %is% mala && luces %is% ideal && sonido %is% bajo && frenos %is% medio , calificacion %is% optimo),
    fuzzy_rule( llantas %is% mala && luces %is% ideal && sonido %is% fuerte && frenos %is% medio , calificacion %is% no_optimo),
    fuzzy_rule( llantas %is% mala && luces %is% alto && sonido %is% bajo && frenos %is% medio , calificacion %is% optimo),
    fuzzy_rule( llantas %is% mala && luces %is% ideal && sonido %is% moderado && frenos %is% medio , calificacion %is% optimo),
    fuzzy_rule( llantas %is% mala && luces %is% alto && sonido %is% moderado && frenos %is% medio , calificacion %is% no_optimo),
    fuzzy_rule( llantas %is% mala && luces %is% alto && sonido %is% fuerte && frenos %is% largo , calificacion %is% no_optimo),
    fuzzy_rule( llantas %is% mala && luces %is% alto && sonido %is% fuerte && frenos %is% medio , calificacion %is% no_optimo),
    
    fuzzy_rule( llantas %is% buena && luces %is% bajo && sonido %is% fuerte && frenos %is% largo , calificacion %is% no_optimo),
    fuzzy_rule( llantas %is% buena && luces %is% ideal && sonido %is% fuerte && frenos %is% largo , calificacion %is% optimo),
    fuzzy_rule( llantas %is% buena && luces %is% alto && sonido %is% bajo && frenos %is% largo , calificacion %is% optimo),
    fuzzy_rule( llantas %is% buena && luces %is% alto && sonido %is% moderado && frenos %is% largo , calificacion %is% optimo),
    fuzzy_rule( llantas %is% buena && luces %is% alto && sonido %is% fuerte && frenos %is% medio , calificacion %is% optimo),
    fuzzy_rule( llantas %is% buena && luces %is% alto && sonido %is% fuerte && frenos %is% largo , calificacion %is% no_optimo),
    fuzzy_rule( llantas %is% regular && luces %is% bajo && sonido %is% bajo && frenos %is% largo , calificacion %is% no_optimo),
    fuzzy_rule( llantas %is% regular && luces %is% bajo && sonido %is% moderado && frenos %is% largo , calificacion %is% no_optimo),
    fuzzy_rule( llantas %is% regular && luces %is% bajo && sonido %is% fuerte && frenos %is% largo , calificacion %is% no_optimo),
    fuzzy_rule( llantas %is% regular && luces %is% ideal && sonido %is% bajo && frenos %is% largo , calificacion %is% optimo),
    fuzzy_rule( llantas %is% regular && luces %is% ideal && sonido %is% moderado && frenos %is% largo , calificacion %is% optimo),
    fuzzy_rule( llantas %is% regular && luces %is% ideal && sonido %is% fuerte && frenos %is% largo , calificacion %is% no_optimo),
    fuzzy_rule( llantas %is% regular && luces %is% alto && sonido %is% bajo && frenos %is% largo , calificacion %is% optimo),
    fuzzy_rule( llantas %is% regular && luces %is% alto && sonido %is% moderado && frenos %is% largo , calificacion %is% no_optimo),
    fuzzy_rule( llantas %is% regular && luces %is% alto && sonido %is% moderado && frenos %is% medio , calificacion %is% optimo),
    fuzzy_rule( llantas %is% regular && luces %is% alto && sonido %is% fuerte && frenos %is% largo , calificacion %is% no_optimo),
    fuzzy_rule( llantas %is% mala && luces %is% bajo && sonido %is% bajo && frenos %is% largo , calificacion %is% no_optimo),
    fuzzy_rule( llantas %is% mala && luces %is% bajo && sonido %is% moderado && frenos %is% largo , calificacion %is% no_optimo),
    fuzzy_rule( llantas %is% mala && luces %is% bajo && sonido %is% fuerte && frenos %is% largo , calificacion %is% no_optimo),
    fuzzy_rule( llantas %is% mala && luces %is% ideal && sonido %is% bajo && frenos %is% largo , calificacion %is% optimo),
    fuzzy_rule( llantas %is% mala && luces %is% ideal && sonido %is% moderado && frenos %is% largo , calificacion %is% no_optimo),
    fuzzy_rule( llantas %is% mala && luces %is% ideal && sonido %is% fuerte && frenos %is% largo , calificacion %is% no_optimo),
    fuzzy_rule( llantas %is% mala && luces %is% alto && sonido %is% bajo && frenos %is% largo , calificacion %is% no_optimo),
    fuzzy_rule( llantas %is% mala && luces %is% alto && sonido %is% moderado && frenos %is% largo , calificacion %is% no_optimo),
    fuzzy_rule( llantas %is% mala && luces %is% alto && sonido %is% fuerte && frenos %is% corto , calificacion %is% no_optimo)
  )

#construccion del sistema
sistema <- fuzzy_system(variables, reglas)
sistema
plot(sistema)

#inferencia 1
inferencia1 <- fuzzy_inference(sistema, list(llantas = 4, luces = 25, sonido = 65, frenos = 2))
inferencia1
plot(inferencia1)

#Defuzificacion #
def = gset_defuzzify(inferencia1, "centroid")
def

#Analisis resultado
plot(sistema$variables$calificacion)
lines(inferencia1, col = "purple", lwd = 2)