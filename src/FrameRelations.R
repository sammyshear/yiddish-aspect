here::i_am("src/FrameRelations.R")
library(tibble)
library(xml2)

source(here::here("src/prep/WordAnnotations.R"), local = TRUE)

read_frame_relations <- function(path = here::here("data/frRelation.xml")) {
  document <- read_xml(path)
  xml_ns_strip(document)
  edges <- xml_find_all(document, "./frameRelationType/frameRelation")
  relations <- tibble(
    relation = vapply(edges, function(edge) {
      xml_attr(xml_parent(edge), "name")
    }, character(1)),
    super_id = xml_attr(edges, "supID"),
    sub_id = xml_attr(edges, "subID"),
    super_name = xml_attr(edges, "superFrameName"),
    sub_name = xml_attr(edges, "subFrameName")
  )
  if (!nrow(relations) || anyNA(relations)) {
    stop("No complete FrameNet relations found in ", path)
  }
  distinct(relations)
}

inheritance_family_ids <- function(relations, ancestor_name) {
  frames <- unique(rbind(
    data.frame(id = relations$super_id, name = relations$super_name),
    data.frame(id = relations$sub_id, name = relations$sub_name)
  ))
  ancestor <- frames$id[frames$name == ancestor_name]
  if (length(ancestor) != 1L) {
    stop("Expected one frame with the name ", ancestor_name, " in the relation file.")
  }

  # Traverse the full release, including frames absent from the Shiny catalog.
  inheritance <- relations[relations$relation == "Inheritance", ]
  children <- split(inheritance$sub_id, inheritance$super_id)
  family <- ancestor
  frontier <- ancestor
  while (length(frontier)) {
    frontier <- setdiff(unlist(children[frontier], use.names = FALSE), family)
    family <- c(family, frontier)
  }
  family
}

annotated_frame_relations <- function(families = character(), root = here::here()) {
  relations <- read_frame_relations(file.path(root, "data/frRelation.xml"))
  words <- load_annotated_words(root)$words |>
    filter(status == "Complete")
  words$causative_link <- words$frame_id %in%
    relations$super_id[relations$relation == "Causative_of"]
  words$inchoative_link <- words$frame_id %in%
    relations$super_id[relations$relation == "Inchoative_of"]

  for (name in unique(families)) {
    ids <- inheritance_family_ids(relations, name)
    words[[paste0("family_", name)]] <- words$frame_id %in% ids
  }
  words
}
