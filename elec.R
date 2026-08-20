#Tooltip
elec_tooltip <- elec %>%
  group_by(gemeinde_name) %>%
  mutate(
    tooltip = paste0(
      "<table style='width:100%;'>",
      "<thead>",
      "<tr style='background-color:#f0f0f0;'>",
      "<th>Fournisseur</th>",
      "<th>Total</th>",
      "<th>Énergie</th>",
      "<th>Taxes</th>",
      "<th>Utilisation du réseau</th>",
      "<th>Supplément de réseau</th>",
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
  select(gemeinde_nummer, gemeinde_f, total, tooltip)



##alléger la taille du fichier

elec_tooltip$tooltip <- gsub("[<]","$",elec_tooltip$tooltip)
elec_tooltip$tooltip <- gsub("[>]","£",elec_tooltip$tooltip)
elec_tooltip$tooltip <- gsub(";","@",elec_tooltip$tooltip)
elec_tooltip$tooltip <- gsub(")","¢",elec_tooltip$tooltip)
elec_tooltip$tooltip <- gsub(",","§",elec_tooltip$tooltip)
elec_tooltip$tooltip <- gsub("c\\(|\\)$","",elec_tooltip$tooltip)
elec_tooltip$tooltip <- gsub("\"","",elec_tooltip$tooltip)


##sauvegarder
write.csv(elec_tooltip,"output/2026_elec_tooltip.csv")
