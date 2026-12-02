library(httr2)
library(dplyr)
library(purrr)

# Generic query against the LINDAS SPARQL endpoint (the Swiss federal government's Linked Data Service)
query_lindas <- function(query, endpoint = "https://lindas.admin.ch/query") {
  resp <- request(endpoint) |>
    req_headers(Accept = "application/sparql-results+json") |>
    req_body_form(query = query) |>
    req_perform()

  bindings <- resp_body_json(resp, simplifyVector = FALSE)$results$bindings

  if (length(bindings) == 0) return(tibble())

  bindings %>%
    map_dfr(~ as_tibble(map(.x, "value")))
}

# Get coverage ratios for every operator per community in order to calculate weighted average later
get_elcom_coverage <- function(year, endpoint = "https://lindas.admin.ch/query") {
  qry <- sprintf('PREFIX schema: <http://schema.org/>
PREFIX xsd: <http://www.w3.org/2001/XMLSchema#>
PREFIX elcom: <https://energy.ld.admin.ch/elcom/electricityprice/>
SELECT DISTINCT
 ?netzbetreiber ?netzbetreiberStrasse ?netzbetreiberPlz ?netzbetreiberOrt
 ?gemeindeNummer ?gemeindeName ?postleitzahl ?kanton
 ?coverageRatio
FROM <https://lindas.admin.ch/elcom/electricityprice>
FROM <https://lindas.admin.ch/territorial>
FROM <https://lindas.admin.ch/fso/register>
WHERE {
 ?offer a schema:Offer ;
 schema:temporalCoverage "%d"^^xsd:gYear ;
 schema:offeredBy ?operator ;
 schema:areaServed ?municipality .
 OPTIONAL { ?offer elcom:coverageRatio ?coverageRatio }
 ?operator a schema:Organization ;
 schema:name ?netzbetreiber ;
 schema:address ?address .
 ?address schema:postalCode ?netzbetreiberPlz ;
 schema:addressLocality ?netzbetreiberOrt .
 OPTIONAL { ?address schema:streetAddress ?netzbetreiberStrasse }
 
 {
 SELECT ?municipality ?gemeindeName ?gemeindeNummer ?kanton
 (IF(MIN(?plz) = MAX(?plz), MIN(?plz), CONCAT(MIN(?plz), " - ", MAX(?plz))) AS ?postleitzahl)
                 WHERE {
 ?municipality schema:name ?gemeindeName ;
 schema:identifier ?gemeindeNummer ;
 schema:postalCode ?plz ;
 schema:containedInPlace ?canton .
 ?canton a <https://schema.ld.admin.ch/Canton> ;
 schema:alternateName ?kanton .
 }
 GROUP BY ?municipality ?gemeindeName ?gemeindeNummer ?kanton
 }
 
}
ORDER BY ?netzbetreiber ?gemeindeNummer', year)
  
  raw <- query_lindas(qry, endpoint = endpoint)
  if (nrow(raw) > 0) {
    raw <- raw %>% 
      transmute(netzbetreiber = netzbetreiber, 
                gemeindeNummer = as.numeric(gemeindeNummer),
                coverageRatio = as.numeric(coverageRatio)) %>%
      rename("gemeinde_nummer" = "gemeindeNummer")
  }
  return(raw)
}


# ElCom electricity tariffs (price per municipality/operator/category) for a given year,
# fetched directly from the LINDAS cube instead of a manually downloaded CSV file.
# https://energy.ld.admin.ch/elcom/electricityprice
get_elcom_tariffs <- function(year, product = "standard", category = "H4", endpoint = "https://lindas.admin.ch/query") {
  qry <- sprintf('
PREFIX cube: <https://cube.link/>
PREFIX elcom: <https://energy.ld.admin.ch/elcom/electricityprice/dimension/>
PREFIX schema: <http://schema.org/>
PREFIX xsd: <http://www.w3.org/2001/XMLSchema#>

SELECT ?municipality_nr ?operator_id ?operator_name ?category_name ?total ?energy ?gridusage ?charge ?aidfee ?fixcosts
FROM <https://lindas.admin.ch/elcom/electricityprice>
WHERE {
  <https://energy.ld.admin.ch/elcom/electricityprice> cube:observationSet/cube:observation ?obs .

  BIND(<https://energy.ld.admin.ch/elcom/electricityprice/category/%s> AS ?category)

  ?obs a cube:Observation ;
    elcom:period "%d"^^xsd:gYear ;
    elcom:municipality ?municipality ;
    elcom:category ?category ;
    elcom:operator ?operator ;
    elcom:product <https://energy.ld.admin.ch/elcom/electricityprice/product/%s> ;
    elcom:total ?total ;
    elcom:energy ?energy ;
    elcom:gridusage ?gridusage ;
    elcom:charge ?charge ;
    elcom:aidfee ?aidfee ;
    elcom:fixcosts ?fixcosts .

  ?category schema:name ?category_name .
  ?operator schema:name ?operator_name .

  BIND(STRAFTER(STR(?municipality), "/municipality/") AS ?municipality_nr)
  BIND(STRAFTER(STR(?operator), "/operator/") AS ?operator_id)
}', category, year, product)

  raw <- query_lindas(qry, endpoint = endpoint)
  
  if (nrow(raw) > 0) {
    raw <- raw %>%
      transmute(
        gemeinde_nummer  = as.numeric(municipality_nr),
        netzbetreiber_id = operator_id,
        netzbetreiber    = operator_name,
        kategorie_name   = category_name,
        energie          = as.numeric(energy),
        abgaben          = as.numeric(charge),
        netznutzung      = as.numeric(gridusage),
        netzzuschlag     = as.numeric(aidfee),
        fixcosts         = as.numeric(fixcosts),
        total            = as.numeric(total)
      )
    coverage <- get_elcom_coverage(year)
    coverage[is.na(coverage$coverageRatio),]$coverageRatio <- 1
    if (nrow(coverage) > 0) {
      raw <- raw %>% left_join(coverage, by = c("netzbetreiber", "gemeinde_nummer")) 
    }
    raw[is.na(raw$coverageRatio),]$coverageRatio <- 1
  } 
  return(raw)
}
