diag_sysselsattningsgrad_tidsserie <- function(region = "20", # Enbart ett i taget.
                                               diag_stapel = TRUE,
                                               diag_linje = TRUE,
                                               visa_logga_i_diagram = TRUE,                        # TRUE om logga ska visas i diagrammet, FALSE om logga inte ska visas i diagrammet
                                               logga_sokvag = NA,                                 # sökväg till logga som ska visas i diagrammet
                                               output_mapp = "G:/Samhällsanalys/API/Fran_R/utskrift/",                                  # mapp där diagram ska sparas, NA = sparas ingen fil
                                               skriv_diagrambildfil = FALSE,                           # TRUE om diagram ska skrivas till fil, FALSE om diagram inte ska skrivas till fil
                                               ar_jmf = 1993,
                                               returnera_data_rmarkdown = FALSE,
                                               demo = FALSE             # sätts till TRUE om man bara vill se ett exempel på diagrammet i webbläsaren och inget annat
) {


  # =======================================================================================================================
  # Två diagram:
  #  - sysselsättningsgrad som ett linjediagram över tid och ett stapeldiagram där sysselsättningsgrad
  #  - Stapeldiagram där man kan jämföra sysselsättningsgraden för senaste år med ett valfritt år
  #
  # Skapat av Jon 2026-12-08. Uppdaterat med senaste versionen av PXweb
  # =======================================================================================================================

  if (!require("pacman")) install.packages("pacman")
  p_load(tidyverse,
         glue)

  gg_list <- list()

  # Källor till data:  https://www.statistikdatabasen.scb.se/pxweb/sv/ssd/START__AM__AM0207__AM0207B/RAMSForvInt03/
  #										 https://www.statistikdatabasen.scb.se/pxweb/sv/ssd/START__AM__AM0207__AM0207J/RAMSForvInt04/
  #										 https://www.statistikdatabasen.scb.se/pxweb/sv/ssd/START__AM__AM0207__AM0207Z/RamsForvInt04N/

  # Rams - 1993-
  rams_df <- pxweb2r::pxweb2_get_data(
    table = c("TAB4334","TAB5117","TAB4356"),
    query = list(
      Region = region,
      InrikesUtrikes = c("inrikes födda", "utrikes födda"),
      Kon = "*",
      ContentsCode = "*",
      Tid = "*"
    )) |>
    rename(regionkod = region_kod,
           födelseregion =`inrikes/utrikes född`,
           sysselsättningsgrad = value) |>
      select(-table_id,-tabellinnehåll) |>
    mutate(ålder = "20–64 år")

  # Bas slutgiltig - Från och med år 2020
  # Källa till data: https://www.statistikdatabasen.scb.se/pxweb/sv/ssd/START__AM__AM0210__AM0210D/ArRegArbStatus/

  bas_df <- pxweb2r::pxweb2_get_data(
    table = "TAB3200",
    query = list(
      Region = region,
      Kon = "*",
      Alder = "20–64 år",
      Fodelseregion = c("inrikes född", "utrikes född"),
      ContentsCode = "sysselsättningsgrad",
      Tid = "*"
    )) |>
    mutate(kön = ifelse(kön == "totalt","kvinnor och män",kön),
           födelseregion = case_when(
             födelseregion == "inrikes född" ~ "inrikes födda",
             födelseregion == "utrikes född" ~ "utrikes födda",
             TRUE ~ födelseregion
           )) |>
    rename(regionkod = region_kod,
           sysselsättningsgrad = value) |>
    select(-tabellinnehåll)

  # Slår ihop RAMS och BAS. RAMS fram till dess att BAS blir tillgänglig (vilket är 2020). De överlappar ett par år.
  sysselsattningsgrad_tidsserie_slutgilgit_df <- rbind(rams_df %>% filter(!(år%in%unique(bas_df$år))), bas_df) |>
    mutate(ålder = str_replace_all(ålder, "^20-64 år$", "20–64 år")) |>
      select(-regionkod)

  # Sista år för slutgiltig data. Används för att lägga till i caption när sista år är preliminärt
  max_ar_slutgiltig <- max(sysselsattningsgrad_tidsserie_slutgilgit_df$år)

  # Källa till data: https://www.statistikdatabasen.scb.se/pxweb/sv/ssd/START__AM__AM0210__AM0210A/ArbStatusAr/
    # Arbetsmarknadsstatus efter region, kön, ålder och födelseregion. Preliminär statistik. År 2020-2025
    bas_preliminär_df <- pxweb2r::pxweb2_get_data(
      table = "TAB5655",
      query = list(
        Region = region,
        Kon = "*",
        Alder = "20–64 år",
        Fodelseregion =c("inrikes född", "utrikes född"),
        ContentsCode = "sysselsättningsgrad",
        Tid = "*"
      )) |>
      mutate(kön = ifelse(kön == "totalt","kvinnor och män",kön),
                      födelseregion = case_when(
                        födelseregion == "inrikes född" ~ "inrikes födda",
                        födelseregion == "utrikes född" ~ "utrikes födda",
                        TRUE ~ födelseregion
                      )) |>
        rename(sysselsättningsgrad = value) |>
              select(-region_kod,-tabellinnehåll)

    # Som ovan men för preliminär data. Väljs enbart om det finns prelimär data för senare år än det finns slutgiltig data för.
    max_ar_preliminär <- max(bas_preliminär_df$år)

    # Anpassar caption
    if(max_ar_slutgiltig<max_ar_preliminär){
      diagram_capt <- "Källa: SCB, RAMS och BAS.\nBearbetning: Samhällsanalys, Region Dalarna.\nDiagramförklaring: Ny källa för data fr.o.m. 2020. Jämförelser bör därför göras med viss försiktighet.\nData för senaste år är preliminär."
    } else{
      diagram_capt <- "Källa: SCB, RAMS och BAS.\nBearbetning: Samhällsanalys, Region Dalarna.\nDiagramförklaring: Ny källa för data fr.o.m. 2020. Jämförelser bör därför göras med viss försiktighet."

    }

  # Slår ihop dataset. Preliminär data läggs bara till om det finns data för senare år än slutgiltig data.
  sysselsattningsgrad_tidsserie_df <- rbind(sysselsattningsgrad_tidsserie_slutgilgit_df, bas_preliminär_df %>% filter(!(år%in%unique(sysselsattningsgrad_tidsserie_slutgilgit_df$år)))) |>
    mutate(ålder = str_replace_all(ålder, "^20-64 år$", "20–64 år"),
           region = rdverktyg::skapa_kortnamn_lan(region),
           kombo = paste0(födelseregion," ",kön))

  if(diag_stapel){

    if(returnera_data_rmarkdown == TRUE){
      assign("sysselsattningsgrad_tidsserie_jmf_2017_df", sysselsattningsgrad_tidsserie_df %>% filter(år %in% c(ar_jmf,max(år)),kön == "kvinnor och män"), envir = .GlobalEnv)
    }

    diagramtitel <- paste0("Sysselsättningsgrad ",unique(sysselsattningsgrad_tidsserie_df$ålder), " i ",unique(sysselsattningsgrad_tidsserie_df$region))
    diagramfilnamn <- paste0("sysselsattningsgrad_jmf_",ar_jmf,"_",unique(sysselsattningsgrad_tidsserie_df$region),".png")

    # Skapar stapeldiagram där vi jämför ett valt år och sista år
    gg_obj <- rddiagram::SkapaStapelDiagram(skickad_df =sysselsattningsgrad_tidsserie_df %>%
                                   filter(år %in% c(ar_jmf,max(år)),
                                          kön == "kvinnor och män"),
                                 skickad_x_var = "år",
                                 skickad_y_var = "sysselsättningsgrad",
                                 skickad_x_grupp = "födelseregion",
                                 # manual_x_axis_text_vjust=0.9,
                                 manual_color = rddiagram::diagramfarger("rus_sex"),
                                 diagram_titel = diagramtitel,
                                 diagram_capt =  diagram_capt,
                                 manual_y_axis_title = "procent",
                                 manual_x_axis_text_hjust = 1,
                                 manual_x_axis_text_vjust = 1,
                                 y_axis_100proc = TRUE,
                                 x_axis_lutning = 0,
                                 #legend_kolumner = 2,
                                 output_mapp = output_mapp,
                                 filnamn_diagram = diagramfilnamn,
                                 lagg_pa_logga = visa_logga_i_diagram,
                                 skriv_till_diagramfil = skriv_diagrambildfil)


    gg_list <- c(gg_list, list(gg_obj))
    names(gg_list)[[length(gg_list)]] <- diagramfilnamn %>% str_remove(".png")
  }


  if(diag_linje){

    if(returnera_data_rmarkdown == TRUE){
      assign("sysselsattningsgrad_tidsserie_df", sysselsattningsgrad_tidsserie_df %>% filter(kön!="kvinnor och män"), envir = .GlobalEnv)
    }

    diagramtitel <- paste0("Sysselsättningsgrad ",unique(sysselsattningsgrad_tidsserie_df$ålder), " i ",unique(sysselsattningsgrad_tidsserie_df$region))
    diagramfilnamn <- paste0("sysselsattningsgrad_tidsserie_",unique(sysselsattningsgrad_tidsserie_df$region),".png")

    # Skapar linjediagram frå första till sista år.
    gg_obj <- rddiagram::SkapaLinjeDiagram(skickad_df =sysselsattningsgrad_tidsserie_df %>%
                                  filter(kön!="kvinnor och män"),
                                skickad_x_var = "år",
                                skickad_y_var = "sysselsättningsgrad",
                                skickad_x_grupp = "kombo",
                                manual_color = rddiagram::diagramfarger("rus_sex"),
                                diagram_titel = diagramtitel,
                                diagram_capt =  diagram_capt,
                                manual_y_axis_title = "procent",
                                y_axis_100proc = TRUE,
                                x_axis_lutning = 45,
                                legend_kolumner = 2,
                                output_mapp = output_mapp,
                                filnamn_diagram = diagramfilnamn,
                                lagg_pa_logga = visa_logga_i_diagram,
                                skriv_till_diagramfil = skriv_diagrambildfil)


    gg_list <- c(gg_list, list(gg_obj))
    names(gg_list)[[length(gg_list)]] <- diagramfilnamn %>% str_remove(".png")
  }

  return(gg_list)

}
