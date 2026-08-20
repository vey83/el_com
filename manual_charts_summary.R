# Exemple de départ : IDs sans guillemets
ids_raw <- "phowg,BMPCN,7PXAe,aZyI0,sTasJ,Zgsf2,vWAsM,ktjoh,
            9Aeti,EobW3,dSW1R,Q1WlR,3XZue,Leuzj,xPgTy,GbCJb,
            xl5ne,2l3M0,4DteS,3JCwG,VKPN8,9elZe,6jDlt,kRXPd,
            kcg8E,CRG6b,cMnfo,KykHf,xX9LK,ndEUz,m18Bo"

# Transformation en vecteur de caractères avec guillemets
manual_chart_ids <- strsplit(ids_raw, ",|\n")[[1]] |>   # sépare par virgule ou retour ligne
  trimws() |>                                           # enlève les espaces vides
  (\(x) x[x != ""])() |>                               # enlève les éventuelles cases vides
  as.character()








###


manual_chart_summary <- data.frame("",
                            "",
                            "",
                            "",
                            "",
                            "",
                            "",
                            "")

manual_chart_summary <- data.frame(matrix(ncol = length(manual_chart_summary), nrow = 0))

colnames(manual_chart_summary) <- c("Typ","Vorlage","Titel","Sprache","ID","Link","Iframe","Script")


#°retrive_test <- dw_retrieve_chart_metadata("rOTIf")

#retrive_test$content$title


for (chart_id in manual_chart_ids) {
  
  # Récupérer les métadonnées du graphique
  metadata_chart <- DatawRappr::dw_retrieve_chart_metadata(chart_id)
  
  # Créer une nouvelle entrée de métadonnées
  new_entry <- data.frame(
    "Typ" = "Uebersicht",
    "Vorlage" = "alle",
    "Titel" = metadata_chart$content$title,
    "Sprache" = metadata_chart$content$language,
    "ID" = metadata_chart$id,
    "Link" = metadata_chart$content$publicUrl,
    "Iframe" = metadata_chart$content$metadata$publish$`embed-codes`$`embed-method-responsive`,
    "Script" = metadata_chart$content$metadata$publish$`embed-codes`$`embed-method-web-component`
  )
  
  # Ajouter la nouvelle entrée au tableau récapitulatif
  manual_chart_summary <- rbind(manual_chart_summary, new_entry)
}

writexl::write_xlsx(manual_chart_summary, "el_com_chart_summary.xlsx")
