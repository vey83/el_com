
#Tooltip
elect_tooltip_de <- elec %>%
  group_by(gemeinde_name) %>%
  mutate(
    tooltip = paste0(
      "<table style='width:100%;'>",
      "<thead>",
      "<tr style='background-color:#f0f0f0;'>",
      "<th>Netzbetreiber</th>",
      "<th>Total</th>",
      "<th>Energie</th>",
      "<th>Abgaben</th>",
      "<th>Netznutzung</th>",
      "<th>Netzzuschlag</th>",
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
  select(gemeinde_nummer, gemeinde_d, total, tooltip)



##alléger la taille du fichier

elect_tooltip_de$tooltip <- gsub("[<]","$",elect_tooltip_de$tooltip)
elect_tooltip_de$tooltip <- gsub("[>]","£",elect_tooltip_de$tooltip)
elect_tooltip_de$tooltip <- gsub(";","@",elect_tooltip_de$tooltip)
elect_tooltip_de$tooltip <- gsub(")","¢",elect_tooltip_de$tooltip)
elect_tooltip_de$tooltip <- gsub(",","§",elect_tooltip_de$tooltip)
elect_tooltip_de$tooltip <- gsub("c\\(|\\)$","",elect_tooltip_de$tooltip)
elect_tooltip_de$tooltip <- gsub("\"","",elect_tooltip_de$tooltip)


##sauvegarder
write.csv(elect_tooltip_de,"output/2026_de_elec_tooltip.csv")
