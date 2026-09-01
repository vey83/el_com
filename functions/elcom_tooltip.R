TEXT_FR <- paste0("<th>Fournisseur</th>",
                  "<th>Total</th>",
                  "<th>Énergie</th>",
                  "<th>Taxes</th>",
                  "<th>Utilisation du réseau</th>",
                  "<th>Supplément de réseau</th>")
TEXT_DE <- paste0("<th>Netzbetreiber</th>",
                  "<th>Total</th>",
                  "<th>Energie</th>",
                  "<th>Abgaben</th>",
                  "<th>Netznutzung</th>",
                  "<th>Netzzuschlag</th>")
TEXT_IT <- paste0("<th>Gestori di rete</th>",
                  "<th>Totale</th>",
                  "<th>Energia</th>",
                  "<th>Tributi</th>",
                  "<th>Utilizzazione della rete</th>",
                  "<th>Supplemento rete</th>")

# Function to create tooltips and save whole dataset
get_elcom_tariffs_tooltip <- function(elec, mediane, lang) {
  #Tooltip
  elec_h4 <- elec %>%
    filter(kategorie_name == "H4")

  weighted_totals <- elec_h4 %>%
    filter(coverageRatio >= 0.25) %>%
    group_by(gemeinde_nummer) %>%
    summarise(total_weighted = sum(total * coverageRatio, na.rm = TRUE) / sum(coverageRatio, na.rm = TRUE),
              .groups = "drop")

  elec_tooltip <- elec_h4 %>%
    group_by(gemeinde_nummer) %>%
    mutate(
      tooltip = paste0(
        "<table style='width:100%;'>",
        "<thead>",
        "<tr style='background-color:#f0f0f0;'>",
        switch(lang, "fr" = TEXT_FR, "de" = TEXT_DE, "it" = TEXT_IT, TEXT_FR),
        "</tr>",
        "</thead>",
        "<tbody>",
        paste(
          str_c(
            "<tr><td>", netzbetreiber, "</td>",
            "<td style='background-color:", sapply(total, get_color, mediane = mediane), 
            ";color:", ifelse(sapply(total, get_color, mediane = mediane) == "#436b88", "white", "black"), 
            ";text-align:right;'>", total, "</td>",
            "<td style='text-align:right;'>", energie, "</td>",
            "<td style='text-align:right;'>", abgaben, "</td>",
            "<td style='text-align:right;'>", netznutzung, "</td>",
            "<td style='text-align:right;'>", netzzuschlag, "</td></tr>"
          ),
          collapse = ""
        ),
        "</tbody>",
        "</table>"
      )
    ) %>%
    slice(1) %>%
    ungroup() %>%
    left_join(weighted_totals, by = "gemeinde_nummer") %>%
    mutate(total = total_weighted) %>%
    select(gemeinde_nummer, gemeinde_f, gemeinde_d, gemeinde_i, total, tooltip)
  
  
  
  ## shrink the file size
  elec_tooltip$tooltip <- gsub("[<]","$",elec_tooltip$tooltip)
  elec_tooltip$tooltip <- gsub("[>]","£",elec_tooltip$tooltip)
  elec_tooltip$tooltip <- gsub(";","@",elec_tooltip$tooltip)
  elec_tooltip$tooltip <- gsub(")","¢",elec_tooltip$tooltip)
  elec_tooltip$tooltip <- gsub(",","§",elec_tooltip$tooltip)
  elec_tooltip$tooltip <- gsub("c\\(|\\)$","",elec_tooltip$tooltip)
  elec_tooltip$tooltip <- gsub("\"","",elec_tooltip$tooltip)
  
  ## save
  write.csv(elec_tooltip,paste0("output/2026_elec_tooltip_", lang, ".csv"))
  return(elec_tooltip)
}

## Function to assign colour in map according to median val
get_color <- function(value, mediane) {
  if (is.na(value)) {
    return("#cccccc")  # default gray when the value is missing
  } else if (value >= mediane * 1.15) {
    return("#d13728")  # more than 15% above
  } else if (value > mediane * 1.05) {
    return("#ee923c")  # 5% to 15% above
  } else if (value >= mediane * 0.95 && value <= mediane * 1.05) {
    return("#e6cc84")  # within 95% to 105% of the median
  } else if (value > mediane * 0.85) {
    return("#b0dac2")  # 5% to 15% below
  } else {
    return("#436b88")  # more than 15% below
  }
}
