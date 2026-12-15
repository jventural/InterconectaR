# =============================================================================
#  Análisis de grafos exploratorio (EGA), fase por fase, como en ExGraf,
#  y al final el informe redactado con Claude: InterconectaR::ega_report(),
#  guardado en Word con ega_report_word()
# =============================================================================
#  Ejemplo: los 25 ítems del Big Five Inventory (psych::bfi), respuestas de
#  1 a 6, con el sexo de cada persona para la invarianza.
#  Cada sección corresponde a una pestaña de ExGraf.
#
#  Paquetes (se instalan una sola vez):
#    install.packages(c("EGAnet", "psych", "remotes"))
#    remotes::install_github("jventural/InterconectaR")   # versión 1.4.0 o mayor
#
#  Avisos que pueden aparecer (no son errores):
#    Si tu R no está actualizado, al cargar EGAnet y al terminar bootEGA(),
#    invariance(), hierEGA() o riEGA() verás algo como
#      Hubo 24 avisos (use warnings() para verlos)
#    y warnings() dirá "package 'EGAnet' was built under R version ...".
#    Significa que CRAN compiló el paquete con un R más nuevo que el tuyo.
#    Los resultados son válidos. Se repite porque esas funciones trabajan en
#    paralelo y cada núcleo vuelve a cargar el paquete. Se quita instalando
#    la versión más reciente de R (https://cran.r-project.org).
# =============================================================================

library(EGAnet)
library(InterconectaR)


# ---- 1. Datos y variables ---------------------------------------------------

data(bfi, package = "psych")

datos <- na.omit(bfi[, 1:26])          # 25 ítems + sexo, sin respuestas en blanco
items <- datos[, 1:25]                 # A = amabilidad, C = responsabilidad,
                                       # E = extraversión, N = neuroticismo,
                                       # O = apertura
sexo  <- ifelse(datos$gender == 1, "Hombre", "Mujer")   # vector de texto, no factor

dim(items)                             # personas e ítems
table(sexo)


# ---- 2. Reparto de respuestas -----------------------------------------------
# ¿Hay ítems donde casi todos marcan la opción más baja o la más alta?

floor_ceiling(items, min_value = 1, max_value = 6)


# ---- 3. Redundancia entre ítems (UVA) ---------------------------------------
# Pares de ítems que se solapan tanto que miden casi lo mismo.
# Si UVA sugiere retirar alguno, se decide con el contenido de los ítems,
# no solo con el número. En este ejemplo se conservan los 25.

uva <- UVA(items)
summary(uva)


# ---- 4. Dimensiones de la escala (EGA) --------------------------------------
# Red de correlaciones parciales (glasso) y comunidades (Walktrap).

ega <- EGA(items, model = "glasso", algorithm = "walktrap")

ega$n.dim          # número de dimensiones
ega$TEFI           # ajuste por entropía: cuanto más bajo, mejor
net.loads(ega)     # cargas de red: .15 pequeña, .25 moderada, .35 grande


# ---- 5. Estabilidad (bootEGA) -----------------------------------------------
# Se repite el EGA en 500 muestras simuladas y se mira cuánto se sostiene.
# Tarda unos minutos.

boot <- bootEGA(items, model = "glasso", algorithm = "walktrap",
                iter = 500, seed = 2026, plot.itemStability = FALSE)

boot$frequency                 # en qué proporción salió cada número de dimensiones

estab <- stability_summary(boot)
estab                          # estabilidad de cada ítem y consistencia estructural
estab$plot_items
estab$plot_dimensions


# ---- 6. Invarianza de medición entre hombres y mujeres ----------------------
# Compara las cargas de red de cada ítem entre grupos con 500 permutaciones.
# Para decidir se lee p_BH (corregida); el asterisco de la salida usa la p
# sin corregir.

inv <- invariance(items, groups = sexo, iter = 500, seed = 2026)
inv


# ---- 7. Modelos avanzados ---------------------------------------------------

# 7a. Jerarquía de dimensiones: ¿las dimensiones se agrupan en otras mayores?
#     EGAnet avisa que hierEGA "is experimental": es un aviso de sus autores,
#     no un error; la función puede cambiar en versiones futuras.
hier <- hierEGA(items, scores = "network")
hier

# 7b. Efectos de redacción: ¿los ítems redactados en sentido inverso forman
#     una dimensión propia? riEGA quita ese efecto y vuelve a estimar.
wording <- riEGA(items, model = "glasso", algorithm = "walktrap")
wording


# ---- 8. Informe redactado con Claude ----------------------------------------
#
#  ega_report() redacta el "Análisis de datos" y los "Resultados" con las
#  cifras de los objetos de arriba. Necesita una CLAVE DE API de Anthropic.
#
#  Cómo crear la clave (una sola vez):
#   1. Entra a https://platform.claude.com/settings/keys con una cuenta de
#      Anthropic (no es la misma que la de claude.ai).
#   2. Carga saldo en "Billing": la API se paga por uso.
#   3. Pulsa "Create Key" y copia la clave (empieza con sk-ant-).
#   4. Guárdala en R sin escribirla en el script:
#        usethis::edit_r_environ()
#      y en el archivo que se abre añade esta línea:
#        ANTHROPIC_API_KEY=sk-ant-...tu clave...
#      Guarda y reinicia R.
#
#  Modelo: por defecto usa Claude Haiku 5.5, el más económico
#  (US$ 0.10 por millón de tokens de entrada y US$ 0.50 por millón de salida;
#  un informe como este cuesta menos de un centavo de dólar).
#  Con model = "opus" usa Claude Opus 5.5: redacta con más cuidado y cuesta
#  unas 40 veces más.
#
#  Solo se envían resúmenes (cargas, estabilidades, pruebas), nunca las
#  respuestas de las personas. Todo lo enviado queda en informe$facts.

if (Sys.getenv("ANTHROPIC_API_KEY") == "") {

  message("Falta la clave de la API: sigue los pasos 1 a 4 de arriba, ",
          "reinicia R y vuelve a correr esta sección.")

} else {

  # Con todos los análisis de arriba el informe sale completo, como el de
  # ExGraf: análisis preliminar (data y uva), dimensionalidad, cargas,
  # estabilidad (boot), invarianza (inv) y análisis adicionales (hier y
  # wording). Los que no pases simplemente no aparecen.
  informe <- ega_report(ega, boot, invariance = inv,
                        data = items, uva = uva, hier = hier, wording = wording,
                        language = "es",   # "en" para inglés
                        model = "haiku")   # "opus" para Claude Opus 5.5
  print(informe)

  # Guardar el informe en Word: título, fecha, análisis de datos, resultados
  # por secciones con sus figuras y la tabla de cargas, y referencias en
  # APA 7. Necesita el paquete officer: install.packages("officer")
  ega_report_word(informe, "informe_EGA.docx", overwrite = TRUE)
}

# Es un borrador: revísalo contra informe$facts antes de usarlo.
