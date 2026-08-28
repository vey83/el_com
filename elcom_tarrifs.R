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

get_elcom_tarrifs_tooltip <- function(elec, mediane, lang) {
  #Tooltip
  elec_tooltip <- elec %>%
    filter(kategorie_name == "H4") %>%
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
