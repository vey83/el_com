#Tooltip
elec_tooltip_it <- elec %>%
  group_by(gemeinde_name) %>%
  mutate(
    tooltip = paste0(
      "<table style='width:100%;'>",
      "<thead>",
      "<tr style='background-color:#f0f0f0;'>",
      "<th>Gestori di rete</th>",
      "<th>Totale</th>",
      "<th>Energia</th>",
      "<th>Tributi</th>",
      "<th>Utilizzazione della rete</th>",
      "<th>Supplemento rete</th>",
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
  select(gemeinde_nummer, gemeinde_i, total, tooltip)



##alléger la taille du fichier

elec_tooltip_it$tooltip <- gsub("[<]","$",elec_tooltip_it$tooltip)
elec_tooltip_it$tooltip <- gsub("[>]","£",elec_tooltip_it$tooltip)
elec_tooltip_it$tooltip <- gsub(";","@",elec_tooltip_it$tooltip)
elec_tooltip_it$tooltip <- gsub(")","¢",elec_tooltip_it$tooltip)
elec_tooltip_it$tooltip <- gsub(",","§",elec_tooltip_it$tooltip)
elec_tooltip_it$tooltip <- gsub("c\\(|\\)$","",elec_tooltip_it$tooltip)
elec_tooltip_it$tooltip <- gsub("\"","",elec_tooltip_it$tooltip)


##sauvegarder
write.csv(elec_tooltip_it,"output/2026_it_elec_tooltip.csv")
