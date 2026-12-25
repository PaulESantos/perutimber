#' List of plant species names according to the Catalogue of the timber forest
#' species of the Amazon and the Peruvian Yunga
#'
#' `tab_perutimber` contains taxonomic records belonging to all timber forest
#' species of the Amazon and the Peruvian Yunga (1,343 rows representing
#' 1,337 unique accepted names).
#'
#' @name tab_perutimber
#' @docType data
#' @format A `data.frame` with 1,343 rows and 12 columns:
#'   \describe{
#'   \item{id_cat}{A character vector. Fixed species identifier of the input taxon in the Catalogue of the timber forest species of the Amazon and the Peruvian Yunga (CTSAPY).}
#'   \item{input_genus}{A character vector. Input genus of the corresponding species name listed in CTSAPY.}
#'   \item{input_epitheton}{A character vector. Specific epithet of the corresponding species name listed in CTSAPY.}
#'   \item{rank}{A character vector. Taxonomic rank (`"species"`, `"subspecies"`, `"variety"`).}
#'   \item{input_subspecies_epitheton}{A character vector. Infraspecific epithet when rank is below species.}
#'   \item{taxonomic_status}{A character vector. Taxonomic status (`"Accepted"`, `"Synonym"`, `"No opinion"`) according to TNRS.}
#'   \item{accepted_name}{A character vector. Accepted plant taxon name according to TNRS.}
#'   \item{accepted_family}{A character vector. Family name of `accepted_name`.}
#'   \item{accepted_name_author}{A character vector. Authorship of `accepted_name`.}
#'   \item{tnrs_name_id}{A character vector. Identifier from TNRS output.}
#'   \item{accepted_name_url}{A character vector. URL with taxon information.}
#'   \item{source}{A character vector. Source database reported by TNRS.}
#'   }
#'
#' @references
#' Vásquez Martínez, R., & Rojas Gonzáles, R. D. P. (2022). Catálogo de las
#' especies forestales maderables de la Amazonía y la Yunga Peruana. Revista
#' Forestal del Perú, 37(3, Número Especial), 5-138.
#' Boyle, B. L., Matasci, N., Mozzherin, D., Rees, T., Barbosa, G. C.,
#' Kumar Sajja, R., & Enquist, B. J. (2021). Taxonomic Name Resolution Service,
#' version 5.0. Botanical Information and Ecology Network.
#' https://tnrs.biendata.org/ (accessed Mar 21, 2023).
#'
#' @keywords datasets
#' @examples
#' data(tab_perutimber)
#' str(tab_perutimber)
"tab_perutimber"

#' Species names in `tab_perutimber` separated by taxonomic component
#'
#' `perutimber_sps_class` stores all species from `tab_perutimber` parsed into
#' uppercase components (genus, epithet, author, infraspecific ranks) and their
#' row identifier (`id`).
#'
#' @name perutimber_sps_class
#' @docType data
#' @format A character matrix with 1,343 rows and 10 columns:
#'   `species`, `genus`, `epithet`, `author`, `subspecies`, `variety`,
#'   `subvariety`, `forma`, `subforma`, and `id`.
#' @keywords datasets
#' @examples
#' data(perutimber_sps_class)
#' head(perutimber_sps_class)
"perutimber_sps_class"

#' Row positions of the first 3 letters of genus names in `tab_perutimber`
#'
#' `tab_perutimber_position` reports the starting row position of each genus
#' and its first three letters (`triphthong`) in `tab_perutimber`. It is
#' retained for backward compatibility; internal matching now uses a
#' hash-based genus index built from `perutimber_sps_class`.
#'
#' @name tab_perutimber_position
#' @docType data
#' @format A `data.frame` with 399 rows and 3 columns:
#' \describe{
#'   \item{position}{An integer vector. Starting row position of the genus in `tab_perutimber`.}
#'   \item{triphthong}{A character vector. First three letters of the genus name.}
#'   \item{genus}{A character vector. Corresponding uppercase genus name.}
#' }
#'
#' @keywords datasets
#' @examples
#' data(tab_perutimber_position)
#' str(tab_perutimber_position)
"tab_perutimber_position"

#' Plant species metadata from the Catalogue of the timber forest species of the
#' Amazon and the Peruvian Yunga
#'
#' `perutimber_data` contains unique accepted taxon records and ecological/use
#' information from the Catalogue of the timber forest species of the Amazon
#' and the Peruvian Yunga, matching `unique(tab_perutimber$accepted_name)`
#' one-to-one.
#'
#' @name perutimber_data
#' @docType data
#' @format A `data.frame` with 1,337 rows and 10 columns:
#'   \describe{
#'   \item{accepted_name}{A character vector. Unique accepted plant taxon name according to TNRS.}
#'   \item{accepted_name_author}{A character vector. Authorship of `accepted_name`.}
#'   \item{accepted_family}{A character vector. Family name of `accepted_name`.}
#'   \item{common_name}{A character vector. Common names recorded for the species.}
#'   \item{accepted_name_rank}{A character vector. Taxonomic rank (`"species"`, `"subspecies"`, `"variety"`).}
#'   \item{habit}{A character vector. Growth habit.}
#'   \item{plant_height_m}{A character vector. Plant height range in meters.}
#'   \item{regions}{A character vector. Peruvian departments where the species is recorded.}
#'   \item{elevation_m}{A character vector. Elevation range in meters.}
#'   \item{uses}{A character vector. Reported timber or forestry uses.}
#'   }
#'
#' @keywords datasets
#' @examples
#' data(perutimber_data)
#' str(perutimber_data)
"perutimber_data"

