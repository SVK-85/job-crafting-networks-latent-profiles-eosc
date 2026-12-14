#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                              ┏┓┏┳┓┏┓┏┓  ┏┓                                   #
#                              ┗┓ ┃ ┣ ┃┃  ┏┛                                   #
#                              ┗┛ ┻ ┗┛┣┛  ┗━                                   #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                   Variable registry and bilingual codebook                   #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 2.1 Define the instrument metadata and column prefixes
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 2.1.1 Store the display names used in the codebook
# The VAR4 and VAR5 names contain acronyms that conflict with
# the separate abbreviations below. The prefixes determine the headers.
instrument_names <- c(
  "VAR4" = "Job Crafting Scale (JCQ)",
  "VAR5" = "Job Crafting Questionnaire (JCS)",
  "VAR6" = "Work and Meaning Inventory WAMI)",
  "VAR7" = "Utrecht Work Engagement Scale (UWES-9)"
)

# 2.1.2 Map the source blocks to their instrument abbreviations
instrument_abbreviations <- c(
  "VAR4" = "JCS",
  "VAR5" = "JCQ",
  "VAR6" = "WAMI",
  "VAR7" = "UWES-9"
)

# 2.1.3 Set the prefixes for the numbered analysis columns
instrument_variable_prefixes <- c(
  "VAR4" = "jcs",
  "VAR5" = "jcq",
  "VAR6" = "wami",
  "VAR7" = "uwes"
)

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 2.2 Register participant fields and instrument response scales
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 2.2.1 Initialize the registry with the participant ID and age
variable_registry <- list()
variable_registry[["ID"]] <- list(
  variable_labels = c(ID = "ID"),
  value_labels = NULL
)
variable_registry[["VAR1"]] <- list(
  variable_labels = c(VAR1 = "Age"),
  value_labels = NULL
)

# 2.2.2 Map gender and education codes to response labels
variable_registry[["VAR2"]] <- list(
  variable_labels = c(VAR2 = "Gender"),
  value_labels = c(
    "Male" = 0,
    "Female" = 1,
    "I do not identify with any of these options" = 2
  )
)
# EGB stands for Educación General Básica and ESO for
# Educación Secundaria Obligatoria.
variable_registry[["VAR3"]] <- list(
  variable_labels = c(VAR3 = "Educational_level"),
  value_labels = c(
    "Incomplete primary education" = 0,
    "Primary education (EGB or equivalent)" = 1,
    "Secondary education (ESO or intermediate vocational training)" = 2,
    "High school or advanced vocational training" = 3,
    "University degree (Diploma, Bachelor's or equivalent)" = 4,
    "Postgraduate university degree (Master's, Doctorate)" = 5
  )
)

# 2.2.3 Register codes 1–7 for the 21 JCS items
# The deposited file supports integer codes 1–7. The published Methods
# report 1–5. See the independent raw-data audit for this discrepancy.
# Tims et al. (2012), https://doi.org/10.1016/j.jvb.2011.05.009
# Bakker et al. (2018), https://doi.org/10.7334/psicothema2016.293
variable_registry[["VAR4"]] <- list(
  instrument_name = instrument_names[["VAR4"]],
  instrument_abbreviation = instrument_abbreviations[["VAR4"]],
  variable_labels = stats::setNames(
    paste0(instrument_variable_prefixes[["VAR4"]], "_", sprintf("%02d", 1:21)),
    paste0("VAR4.", 1:21)
  ),
  allowed_values = 1:7,
  value_labels = c("Never" = 1, "Always" = 7)
)

# 2.2.4 Register the 15 JCQ items and their six response levels
# Slemp and Vella-Brodrick (2013), https://doi.org/10.5502/ijw.v3i2.1
# Letona-Ibañez et al. (2019), https://doi.org/10.1371/journal.pone.0223539
variable_registry[["VAR5"]] <- list(
  instrument_name = instrument_names[["VAR5"]],
  instrument_abbreviation = instrument_abbreviations[["VAR5"]],
  variable_labels = stats::setNames(
    paste0(instrument_variable_prefixes[["VAR5"]], "_", sprintf("%02d", 1:15)),
    paste0("VAR5.", 1:15)
  ),
  allowed_values = 1:6,
  value_labels = c("Hardly ever" = 1, "Very often" = 6)
)

# 2.2.5 Register the ten WAMI items and their five response levels
# Steger et al. (2012), https://doi.org/10.1177/1069072711436160
# For use in Spanish, see Letona-Ibañez et al. (2021).
# https://doi.org/10.3390/ijerph18105383
variable_registry[["VAR6"]] <- list(
  instrument_name = instrument_names[["VAR6"]],
  instrument_abbreviation = instrument_abbreviations[["VAR6"]],
  variable_labels = stats::setNames(
    paste0(instrument_variable_prefixes[["VAR6"]], "_", sprintf("%02d", 1:10)),
    paste0("VAR6.", 1:10)
  ),
  allowed_values = 1:5,
  value_labels = c("Not at all true of me" = 1, "Totally true of me" = 5)
)

# 2.2.6 Register codes 0–6 for the nine UWES items
# The deposited file supports integer codes 0–6 and contains no sevens.
# The published Methods report 1–7. See the independent raw-data audit.
# Schaufeli et al. (2006), https://doi.org/10.1177/0013164405282471
variable_registry[["VAR7"]] <- list(
  instrument_name = instrument_names[["VAR7"]],
  instrument_abbreviation = instrument_abbreviations[["VAR7"]],
  variable_labels = stats::setNames(
    paste0(instrument_variable_prefixes[["VAR7"]], "_", sprintf("%02d", 1:9)),
    paste0("VAR7.", 1:9)
  ),
  allowed_values = 0:6,
  value_labels = c("Never" = 0, "Always (every day)" = 6)
)

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 2.3 Align English and Spanish wording by source item
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 2.3.1 Register the JCS wording in both languages
# The numeric suffix maps VAR4.1 to jcs_01 and so on within each block.
# 2.3.1.1 Store the English items from Tims et al. (2012)
variable_registry[["VAR4"]]$item_wording_en <- c(
  VAR4.1 = "I try to develop my capabilities",
  VAR4.2 = "I try to develop myself professionally",
  VAR4.3 = "I try to learn new things at work",
  VAR4.4 = "I make sure that I use my capacities to the fullest",
  VAR4.5 = "I decide on my own how I do things",
  VAR4.6 = "I make sure that my work is mentally less intense",
  VAR4.7 = "I try to ensure that my work is emotionally less intense",
  VAR4.8 = paste0(
    "I manage my work so that I try to minimize contact with ",
    "people whose problems affect me emotionally"
  ),
  VAR4.9 = paste0(
    "I organize my work so as to minimize contact with people ",
    "whose expectations are unrealistic"
  ),
  VAR4.10 = paste0(
    "I try to ensure that I do not have to make many difficult ",
    "decisions at work"
  ),
  VAR4.11 = paste0(
    "I organize my work in such a way to make sure that I do not ",
    "have to concentrate for too long a period at once"
  ),
  VAR4.12 = "I ask my supervisor to coach me",
  VAR4.13 = "I ask whether my supervisor is satisfied with my work",
  VAR4.14 = "I look to my supervisor for inspiration",
  VAR4.15 = "I ask others for feedback on my job performance",
  VAR4.16 = "I ask colleagues for advice",
  VAR4.17 = paste0(
    "When an interesting project comes along, I offer myself ",
    "proactively as project co-worker"
  ),
  VAR4.18 = paste0(
    "If there are new developments, I am one of the first to ",
    "learn about them and try them out"
  ),
  VAR4.19 = paste0(
    "When there is not much to do at work, I see it as a chance ",
    "to start new projects"
  ),
  VAR4.20 = paste0(
    "I regularly take on extra tasks even though I do not ",
    "receive extra salary for them"
  ),
  VAR4.21 = paste0(
    "I try to make my work more challenging by examining the ",
    "underlying relationships between aspects of my job"
  )
)
# 2.3.1.2 Store the Spanish items from Bakker et al. (2018)
variable_registry[["VAR4"]]$item_wording_es <- c(
  VAR4.1 = "Yo trato de desarrollar mis capacidades",
  VAR4.2 = "Yo trato de desarrollarme profesionalmente",
  VAR4.3 = "Yo trato de aprender cosas nuevas en el trabajo",
  VAR4.4 = "Yo me aseguro de que puedo utilizar mis capacidades al máximo",
  VAR4.5 = "Yo decido por mí mismo cómo hacer las cosas",
  VAR4.6 = "Yo me cercioro de que mi trabajo sea mentalmente menos intenso",
  VAR4.7 = paste0(
    "Yo trato de asegurarme de que mi trabajo sea emocionalmente ",
    "menos intenso"
  ),
  VAR4.8 = paste0(
    "Yo puedo administrar mi trabajo, así que trato de minimizar ",
    "el contacto con personas cuyos problemas me afectan emocionalmente"
  ),
  VAR4.9 = paste0(
    "Yo organizo mi trabajo con el fin de minimizar el contacto ",
    "con las personas cuyas expectativas no son realistas"
  ),
  VAR4.10 = paste0(
    "Yo trato de asegurarme de que no tengo que tomar decisiones ",
    "difíciles en el trabajo."
  ),
  VAR4.11 = paste0(
    "Yo organizo mi trabajo de tal manera que me aseguro que no ",
    "tengo que concentrarme durante un período demasiado largo."
  ),
  VAR4.12 = "Yo le pido a mi supervisor que me haga de coach",
  VAR4.13 = "Yo me pregunto si mi supervisor está satisfecho con mi trabajo",
  VAR4.14 = "Yo miro a mi supervisor para tener inspiración",
  VAR4.15 = paste0(
    "Yo pido a los demás que me den feedback sobre mi desempeño ",
    "en el trabajo"
  ),
  VAR4.16 = "Yo pido consejos a los colegas",
  VAR4.17 = paste0(
    "Cuando aparece un proyecto interesante, yo me ofrezco de ",
    "manera proactiva a los compañeros de trabajo para trabajar en él"
  ),
  VAR4.18 = paste0(
    "Si hay nuevos desarrollos, yo soy uno de los primeros en ",
    "aprender acerca de ellos y probarlos"
  ),
  VAR4.19 = paste0(
    "Cuando no hay mucho que hacer en el trabajo, yo lo veo como ",
    "una oportunidad para iniciar nuevos proyectos"
  ),
  VAR4.20 = paste0(
    "Regularmente yo realizo tareas adicionales a pesar de que ",
    "no recibo salario extra por ellas."
  ),
  VAR4.21 = paste0(
    "Yo trato de hacer el trabajo más difícil para examinar las ",
    "relaciones subyacentes entre los distintos aspectos de mi trabajo"
  )
)

# 2.3.2 Match the JCQ wording to the Spanish item order
# Both vectors follow the Spanish order. VAR5.12 maps to original
# English item 13 and VAR5.13 to original English item 12.
# 2.3.2.1 Store the English items from Slemp and Vella-Brodrick (2013)
variable_registry[["VAR5"]]$item_wording_en <- c(
  VAR5.1 = "Introduce new approaches to improve your work",
  VAR5.2 = "Change the scope or types of tasks that you complete at work",
  VAR5.3 = paste0(
    "Introduce new work tasks that you think better suit your ",
    "skills or interests"
  ),
  VAR5.4 = "Choose to take on additional tasks at work",
  VAR5.5 = "Give preference to work tasks that suit your skills or interests",
  VAR5.6 = "Think about how your job gives your life purpose",
  VAR5.7 = paste0(
    "Remind yourself about the significance your work has for the ",
    "success of the organisation"
  ),
  VAR5.8 = paste0(
    "Remind yourself of the importance of your work for the ",
    "broader community"
  ),
  VAR5.9 =
    "Think about the ways in which your work positively impacts your life",
  VAR5.10 = "Reflect on the role your job has for your overall well-being",
  VAR5.11 = "Make an effort to get to know people well at work",
  VAR5.12 = paste0(
    "Organise special events in the workplace (e.g., celebrating ",
    "a co-worker's birthday)"
  ),
  VAR5.13 = "Organise or attend work related social functions",
  VAR5.14 = "Choose to mentor new employees (officially or unofficially)",
  VAR5.15 = paste0(
    "Make friends with people at work who have similar skills or ",
    "interests"
  )
)
# 2.3.2.2 Store the Spanish items from Letona-Ibañez et al. (2019)
variable_registry[["VAR5"]]$item_wording_es <- c(
  VAR5.1 = "Incorporar nuevos enfoques para mejorar tu trabajo",
  VAR5.2 =
    "Cambiar el alcance o tipo de tareas que llevas a cabo en tu trabajo",
  VAR5.3 = paste0(
    "Incorporar en tu trabajo nuevas tareas que crees que se ",
    "ajustan mejor a tus habilidades o intereses"
  ),
  VAR5.4 = "Tomar la decisión de asumir tareas adicionales en el trabajo",
  VAR5.5 =
    "Dar prioridad a tareas que se ajustan a tus habilidades o intereses",
  VAR5.6 = "Reflexionar sobre cómo el trabajo da sentido a tu vida",
  VAR5.7 = paste0(
    "Recordarte a ti mismo/a el valor que tiene tu trabajo para ",
    "el éxito de la organización"
  ),
  VAR5.8 = paste0(
    "Recordarte a ti mismo/a la importancia de tu trabajo para la ",
    "comunidad"
  ),
  VAR5.9 = paste0(
    "Identificar las maneras en que tu trabajo influye ",
    "positivamente en tu vida"
  ),
  VAR5.10 = "Valorar el papel que tiene tu trabajo en tu bienestar general",
  VAR5.11 = "Esforzarte por conocer bien a las personas en el trabajo",
  VAR5.12 = paste0(
    "Organizar actividades sociales en el trabajo (por ejemplo, ",
    "celebrar el cumpleaños de un compañero/a)"
  ),
  VAR5.13 = paste0(
    "Organizar o asistir a eventos sociales directamente ",
    "relacionados con el trabajo"
  ),
  VAR5.14 = paste0(
    "Tomar la decisión de actuar como mentor de las nuevas ",
    "incorporaciones (ya sea de manera oficial o no)"
  ),
  VAR5.15 = paste0(
    "Entablar amistad con las personas del trabajo que tengan ",
    "habilidades o intereses similares a los tuyos"
  )
)

# 2.3.3 Register the WAMI wording in both languages
# 2.3.3.1 Store the English items from Steger et al. (2012)
variable_registry[["VAR6"]]$item_wording_en <- c(
  VAR6.1 = "I have found a meaningful career.",
  VAR6.2 = "I view my work as contributing to my personal growth",
  VAR6.3 = "My work really makes no difference to the world.",
  VAR6.4 = "I understand how my work contributes to my life’s meaning",
  VAR6.5 = "I have a good sense of what makes my job meaningful.",
  VAR6.6 = "I know my work makes a positive difference in the world.",
  VAR6.7 = "My work helps me better understand myself.",
  VAR6.8 = "I have discovered work that has a satisfying purpose.",
  VAR6.9 = "My work helps me make sense of the world around me.",
  VAR6.10 = "The work I do serves a greater purpose."
)
# 2.3.3.2 Store the Spanish items attributed to Carrasco et al. (2026)
# The source cited for this wording is Supplementary Material 1.
variable_registry[["VAR6"]]$item_wording_es <- c(
  VAR6.1 = "He encontrado una profesión que me llena",
  VAR6.2 = "Considero que mi trabajo contribuye a mi desarrollo personal",
  VAR6.3 = "En realidad, mi trabajo no marca una diferencia para la sociedad",
  VAR6.4 =
    "Me doy cuenta de cómo mi trabajo contribuye a dar sentido a mi vida",
  VAR6.5 = paste0(
    "Tengo una idea bastante clara de qué es lo que hace que mi ",
    "trabajo tenga sentido para mi"
  ),
  VAR6.6 = "Sé que mi trabajo aporta algo positivo a la sociedad",
  VAR6.7 = "Mi trabajo me ayuda a conocerme mejor",
  VAR6.8 = "He descubierto que el trabajo puede producir satisfacción",
  VAR6.9 = "Mi trabajo me ayuda a dar sentido al mundo que me rodea",
  VAR6.10 = "Mi trabajo sirve a un propósito mayor"
)

# 2.3.4 Register the UWES-9 wording from Schaufeli and Bakker (2004)
# 2.3.4.1 Store the English items in source order
variable_registry[["VAR7"]]$item_wording_en <- c(
  VAR7.1 = "At my work, I feel bursting with energy",
  VAR7.2 = "At my job, I feel strong and vigorous",
  VAR7.3 = "I am enthusiastic about my job",
  VAR7.4 = "My job inspires me",
  VAR7.5 = "When I get up in the morning, I feel like going to work",
  VAR7.6 = "I feel happy when I am working intensely",
  VAR7.7 = "I am proud on the work that I do",
  VAR7.8 = "I am immersed in my work",
  VAR7.9 = "I get carried away when I’m working"
)
# 2.3.4.2 Align the Spanish items with the same identifiers
variable_registry[["VAR7"]]$item_wording_es <- c(
  VAR7.1 = "En mi trabajo me siento lleno de energía",
  VAR7.2 = "Soy fuerte y vigoroso en mi trabajo",
  VAR7.3 = "Estoy entusiasmado con mi trabajo",
  VAR7.4 = "Mi trabajo me inspira",
  VAR7.5 = "Cuando me levanto por las mañanas tengo ganas de ir a trabajar",
  VAR7.6 = "Soy feliz cuando estoy absorto en mi trabajo",
  VAR7.7 = "Estoy orgulloso del trabajo que hago",
  VAR7.8 = "Estoy inmerso en mi trabajo",
  VAR7.9 = "Me “dejo llevar” por mi trabajo"
)

# 2.3.5 Flag WAMI item 3 as reverse-keyed in both languages
# This flag leaves responses unchanged. Step 10 reverses a scoring copy.
wami_items <- names(variable_registry[["VAR6"]]$item_wording_en)
wami_reverse <- stats::setNames(wami_items == "VAR6.3", wami_items)
variable_registry[["VAR6"]]$reverse_keyed_en <- wami_reverse
variable_registry[["VAR6"]]$reverse_keyed_es <- wami_reverse

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 2.4 Align analysis names with the imported columns
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 2.4.1 Combine the block mappings into one named vector
variable_labels <- do.call(
  c,
  unname(lapply(variable_registry, function(entry) {
    entry$variable_labels
  }))
)

# 2.4.2 Require the complete, unique source schema and restore column order
stopifnot(
  !anyDuplicated(names(raw_imported_data)),
  setequal(names(raw_imported_data), names(variable_labels))
)
variable_labels <- variable_labels[names(raw_imported_data)]

# 2.4.3 Assign analysis headers to a copy of the imported data
data <- raw_imported_data
names(data) <- unname(variable_labels)

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 2.5 Build the bilingual codebook and attach English labels
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 2.5.1 Assemble one entry per registered variable
codebook <- do.call(
  rbind,
  lapply(variable_registry, function(block) {
    variables <- names(block$variable_labels)
    # 2.5.1.1 Use response codes when a block has no explicit range
    allowed <- block$allowed_values %||% unname(block$value_labels)
    # 2.5.1.2 Mark unavailable metadata as missing
    data.frame(
      source_variable = variables,
      analysis_variable = unname(block$variable_labels),
      variable_label_en = if (is.null(block$instrument_name))
        unname(block$variable_labels) else
        paste0(
          block$instrument_name,
          " (",
          block$instrument_abbreviation,
          "), item ",
          sub("^.*\\.", "", variables)
        ),
      instrument_name = block$instrument_name %||% NA_character_,
      instrument_abbreviation = block$instrument_abbreviation %||%
        NA_character_,
      allowed_values = if (is.null(allowed))
        NA_character_ else
        paste(allowed, collapse = "; "),
      value_labels = if (is.null(block$value_labels))
        NA_character_ else
        paste(
          paste0(unname(block$value_labels), " = ", names(block$value_labels)),
          collapse = "; "
        ),
      item_wording_en = unname(
        (block$item_wording_en %||% NA_character_)[variables]
      ),
      item_wording_es = unname(
        (block$item_wording_es %||% NA_character_)[variables]
      ),
      reverse_keyed_en = unname(
        (block$reverse_keyed_en %||% NA)[variables]
      ),
      reverse_keyed_es = unname(
        (block$reverse_keyed_es %||% NA)[variables]
      )
    )
  })
)

# 2.5.2 Align codebook rows with the imported data
codebook <- codebook[match(names(variable_labels), codebook$source_variable), ]
rownames(codebook) <- NULL

# 2.5.3 Document the JCQ item correspondence for items 12 and 13
codebook$item_order_note <- NA_character_
codebook$item_order_note[codebook$source_variable == "VAR5.12"] <-
  "Spanish item 12 corresponds to original English item 13."
codebook$item_order_note[codebook$source_variable == "VAR5.13"] <-
  "Spanish item 13 corresponds to original English item 12."

# 2.5.4 Attach each English label to its analysis column
for (i in seq_len(nrow(codebook))) {
  attr(data[[codebook$analysis_variable[i]]], "label") <-
    codebook$variable_label_en[i]
}

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 2.6 Export the labeled dataset, codebook and registry
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 2.6.1 Save CSV and Excel copies alongside the RDS with attributes
readr::write_csv(
  data,
  file.path(output_dir_02, "1.Step02_Analysis_Dataset.csv"),
  na = "NA"
)
saveRDS(data, file.path(output_dir_02, "2.Step02_Analysis_Dataset.rds"))
writexl::write_xlsx(
  list(Data = data),
  file.path(output_dir_02, "3.Step02_Analysis_Dataset.xlsx")
)

# 2.6.2 Export codebook rows in the order of the data columns
readr::write_csv(
  codebook,
  file.path(output_dir_02, "4.Step02_Codebook.csv"),
  na = "NA"
)
writexl::write_xlsx(
  list(Codebook = codebook),
  file.path(output_dir_02, "5.Step02_Codebook.xlsx")
)

# 2.6.3 Archive the registry, name mapping and instrument metadata
saveRDS(
  list(
    variable_registry = variable_registry,
    variable_labels = variable_labels,
    instrument_names = instrument_names,
    instrument_abbreviations = instrument_abbreviations
  ),
  file.path(output_dir_02, "6.Step02_Variable_Registry.rds")
)
