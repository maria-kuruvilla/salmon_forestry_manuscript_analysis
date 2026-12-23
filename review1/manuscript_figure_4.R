# plot figures with new pink model with sigma vector and (april 21) changing the axis title
#to cumulative disturbed area


library(here);library(dplyr); library(stringr)
library(ggplot2)
library(tidyverse)
library(bayesplot)
library(patchwork)
library(hues)
library(GGally)
library(latex2exp)
library(ggrepel)
library(latex2exp)
library(ggpubr)
library(bayestestR)
library(ggrepel)


ch20rsc <- read.csv(here('salmon_forestry_data_analysis','data','chum_SR_20_hat_yr_w_ersst_npgo.csv'))


#two rivers with duplicated names:
ch20rsc$River=ifelse(ch20rsc$WATERSHED_CDE=='950-169400-00000-00000-0000-0000-000-000-000-000-000-000','SALMON RIVER 2',ch20rsc$River)
ch20rsc$River=ifelse(ch20rsc$WATERSHED_CDE=="915-486500-05300-00000-0000-0000-000-000-000-000-000-000",'LAGOON CREEK 2',ch20rsc$River)


ch20rsc=ch20rsc[order(factor(ch20rsc$River),ch20rsc$BroodYear),]

ch20rsc$River_n <- as.numeric(factor(ch20rsc$River))

#normalize ECA 2 - square root transformation (ie. sqrt(x))
ch20rsc$sqrt.ECA=sqrt(ch20rsc$ECA_age_proxy_forested_only)
ch20rsc$sqrt.ECA.std=(ch20rsc$sqrt.ECA-mean(ch20rsc$sqrt.ECA))/sd(ch20rsc$sqrt.ECA)

#normalize CPD 2 - square root transformation (ie. sqrt(x))
ch20rsc$sqrt.CPD=sqrt(ch20rsc$disturbedarea_prct_cs)
ch20rsc$sqrt.CPD.std=(ch20rsc$sqrt.CPD-mean(ch20rsc$sqrt.CPD))/sd(ch20rsc$sqrt.CPD)

ch20rsc$winter_npgo.std=(ch20rsc$winter_npgo-mean(ch20rsc$winter_npgo))/sd(ch20rsc$winter_npgo)
ch20rsc$sst.std=(ch20rsc$spring_ersst-mean(ch20rsc$spring_ersst))/sd(ch20rsc$spring_ersst)

cu = distinct(ch20rsc,.keep_all = T)

cu_n = as.numeric(factor(cu$CU))

ch20rsc$CU_n <- cu_n

# make CU_NAME values Title case instead of all caps
ch20rsc$CU_name <- str_to_title(ch20rsc$CU_NAME)

# change "East Hg" to"East Haida Gwaii"
ch20rsc$CU_name <- ifelse(ch20rsc$CU_name == "East Hg", "East Haida Gwaii", ch20rsc$CU_name)


pk10r_e <- read.csv(here('salmon_forestry_data_analysis','data',"pke_SR_10_hat_yr_w_ersst_npgo.csv"))

#odd year pinks
pk10r_o <- read.csv(here('salmon_forestry_data_analysis','data',"pko_SR_10_hat_yr_w_ersst_npgo.csv"))

options(mc.cores=8)

# Pink salmon - even/odd croodlines #####
pk10r_o$River=ifelse(pk10r_o$WATERSHED_CDE=='950-169400-00000-00000-0000-0000-000-000-000-000-000-000','SALMON RIVER 2',pk10r_o$River)
pk10r_o$River=ifelse(pk10r_o$WATERSHED_CDE=='915-765500-18600-00000-0000-0000-000-000-000-000-000-000','HEAD CREEK 2',pk10r_o$River)
pk10r_o$River=ifelse(pk10r_o$WATERSHED_CDE=='915-488000-41400-00000-0000-0000-000-000-000-000-000-000','WINDY cAY CREEK 2',pk10r_o$River)
pk10r_o$River=ifelse(pk10r_o$WATERSHED_CDE=="915-486500-05300-00000-0000-0000-000-000-000-000-000-000",'LAGOON CREEK 2',pk10r_o$River)
pk10r_o=pk10r_o[order(factor(pk10r_o$River),pk10r_o$BroodYear),]
rownames(pk10r_o)=seq(1:nrow(pk10r_o))

pk10r_e$River=ifelse(pk10r_e$WATERSHED_CDE=='950-169400-00000-00000-0000-0000-000-000-000-000-000-000','SALMON RIVER 2',pk10r_e$River)
pk10r_e$River=ifelse(pk10r_e$WATERSHED_CDE=='915-765500-18600-00000-0000-0000-000-000-000-000-000-000','HEAD CREEK 2',pk10r_e$River)
pk10r_e$River=ifelse(pk10r_e$WATERSHED_CDE=='915-488000-41400-00000-0000-0000-000-000-000-000-000-000','WINDY cAY CREEK 2',pk10r_e$River)
pk10r_e$River=ifelse(pk10r_e$WATERSHED_CDE=="915-486500-05300-00000-0000-0000-000-000-000-000-000-000",'LAGOON CREEK 2',pk10r_e$River)
pk10r_e$River=ifelse(pk10r_e$WATERSHED_CDE=="915-765500-14100-00000-0000-0000-000-000-000-000-000-000",'WEST CREEK 2',pk10r_e$River)

pk10r_e=pk10r_e[order(factor(pk10r_e$River),pk10r_e$BroodYear),]
rownames(pk10r_e)=seq(1:nrow(pk10r_e))


#normalize ECA 2 - square root transformation (ie. sqrt(x))
pk10r_o$sqrt.ECA=sqrt(pk10r_o$ECA_age_proxy_forested_only)
pk10r_o$sqrt.ECA.std=(pk10r_o$sqrt.ECA-mean(pk10r_o$sqrt.ECA))/sd(pk10r_o$sqrt.ECA)

#normalize CPD 2 - square root transformation (ie. sqrt(x))
pk10r_o$sqrt.CPD=sqrt(pk10r_o$disturbedarea_prct_cs)
pk10r_o$sqrt.CPD.std=(pk10r_o$sqrt.CPD-mean(pk10r_o$sqrt.CPD))/sd(pk10r_o$sqrt.CPD)

#normalize ECA 2 - square root transformation (ie. sqrt(x))
pk10r_e$sqrt.ECA=sqrt(pk10r_e$ECA_age_proxy_forested_only)
pk10r_e$sqrt.ECA.std=(pk10r_e$sqrt.ECA-mean(pk10r_e$sqrt.ECA))/sd(pk10r_e$sqrt.ECA)

#normalize CPD 2 - square root transformation (ie. sqrt(x))
pk10r_e$sqrt.CPD=sqrt(pk10r_e$disturbedarea_prct_cs)
pk10r_e$sqrt.CPD.std=(pk10r_e$sqrt.CPD-mean(pk10r_e$sqrt.CPD))/sd(pk10r_e$sqrt.CPD)


#standardize npgo
pk10r_o$winter_npgo.std=(pk10r_o$winter_npgo-mean(pk10r_o$winter_npgo))/sd(pk10r_o$winter_npgo)
pk10r_e$winter_npgo.std=(pk10r_e$winter_npgo-mean(pk10r_e$winter_npgo))/sd(pk10r_e$winter_npgo)

# pk10r_o$sst.std = (pk10r_o$spring_lighthouse_temperature-mean(pk10r_o$spring_lighthouse_temperature))/sd(pk10r_o$spring_lighthouse_temperature)
# pk10r_e$sst.std = (pk10r_e$spring_lighthouse_temperature-mean(pk10r_e$spring_lighthouse_temperature))/sd(pk10r_e$spring_lighthouse_temperature)

pk10r_o$sst.std = (pk10r_o$spring_ersst-mean(pk10r_o$spring_ersst))/sd(pk10r_o$spring_ersst)
pk10r_e$sst.std = (pk10r_e$spring_ersst-mean(pk10r_e$spring_ersst))/sd(pk10r_e$spring_ersst)


pk10r_o$escapement.t_1=pk10r_e$Spawners[match(paste(pk10r_o$WATERSHED_CDE,pk10r_o$BroodYear-1),paste(pk10r_e$WATERSHED_CDE,pk10r_e$BroodYear))]
pk10r_e$escapement.t_1=pk10r_o$Spawners[match(paste(pk10r_e$WATERSHED_CDE,pk10r_e$BroodYear-1),paste(pk10r_o$WATERSHED_CDE,pk10r_o$BroodYear))]

pk10r_o$Broodline='Odd'
pk10r_e$Broodline='Even'

L_o=pk10r_o%>%group_by(River)%>%summarize(l=n(),by=min(BroodYear),tmin=(min(BroodYear)-min(pk10r_o$BroodYear))/2+1,tmax=(max(BroodYear)-min(pk10r_o$BroodYear))/2)
L_e=pk10r_e%>%group_by(River)%>%summarize(l=n(),by=min(BroodYear),tmin=(min(BroodYear)-min(pk10r_e$BroodYear))/2+1,tmax=(max(BroodYear)-min(pk10r_e$BroodYear))/2)
L_o$River2=paste(L_o$River,'Odd',sep='_')
L_e$River2=paste(L_e$River,'Even',sep='_')
L_all=rbind(L_e,L_o)
L_all=L_all[order(factor(L_all$River2)),]

pk10r_o$ii=as.numeric(factor(pk10r_o$BroodYear))
pk10r_e$ii=as.numeric(factor(pk10r_e$BroodYear))

pk10r=rbind(pk10r_e,pk10r_o)
pk10r$River2=paste(pk10r$River,pk10r$Broodline,sep='_')
pk10r=pk10r[order(factor(pk10r$River2),pk10r$BroodYear),]

#extract max S for priors on capacity & eq. recruitment
smax_prior=pk10r%>%group_by(River2) %>%summarize(m.s=max(Spawners),m.r=max(Recruits))

#ragged start and end points for each SR series
# N_s=rag_n(pk10r$River2)

#cus by stock
cu1=distinct(pk10r,CU,.keep_all = T)
cu2=distinct(pk10r,River,.keep_all = T)
cu3=distinct(pk10r,River2,.keep_all = T)

pk10r$River_n <- as.numeric(factor(pk10r$River))
pk10r$River_n2 <- as.numeric(factor(pk10r$River2))
pk10r$CU_name <- pk10r$CU_NAME

max_eca_pink_df <- pk10r %>% 
  select(River2, River, River_n, CU, ECA_age_proxy_forested_only) %>%
  group_by(River) %>%
  summarize(River = first(River),
            River_n = first(River_n),
            CU = first(CU),
            eca_max = 100*max(ECA_age_proxy_forested_only, na.rm =TRUE)) %>% 
  mutate(eca_level = case_when(eca_max < 12 ~ 'low',
                               eca_max >= 12 & eca_max < 24 ~ 'medium',
                               eca_max >= 24 ~ 'high'))

max_cpd_pink_df <- pk10r %>%
  select(River2, River, River_n,  CU, disturbedarea_prct_cs) %>%
  group_by(River) %>% 
  summarize(River = first(River),
            River_n = first(River_n),
            CU = first(CU),
            cpd_max = max(disturbedarea_prct_cs, na.rm = TRUE))



plot_forestry_effect_manuscript <- function(posterior = bh_chm_eca, 
                                            effect = "eca", 
                                            species = "chum", 
                                            model = "BH model with NPGO", 
                                            xlim = c(-2, 2), 
                                            by_cu = FALSE, 
                                            global_only = FALSE){
  x_name = "Standardized coefficients"
  
  if(effect == "eca"){
    
    y_name = "Posterior density of\nECA effect"
    # color_var = "eca_level"
    # color_name = "Max ECA level\nin River (%)"
    # scale_color = scale_color_manual(name = "Max ECA level\nin River (%)",
    #                                  values = c('low' = '#35978f', 'medium' = 'gray', 'high' = '#cf812d'))
    # 
    
    
  } else if(effect == "cpd"){
    # x_name = "Standardized coefficients of CPD"
    y_name = "Posterior density of\ncumulative disturbance effect"
    # color_var = "cpd_max"
    # color_name = "Max CPD\nin River (%)"
    # scale_color = scale_color_gradient2(name = 'Max CPD\nin River (%)',
    #                                     low = '#35978f', mid = 'gray', high = '#cf812d', midpoint = 50)
    
  }
  if(by_cu){
    posterior_df <- posterior %>%
      select(starts_with('b_for_cu')) %>%
      pivot_longer(cols = everything(), 
                   names_to = 'CU', 
                   names_prefix = 'b_for_cu',
                   values_to = effect) %>%
      mutate(CU_n = as.numeric(str_extract(CU, '\\d+'))) %>% 
      select(-CU) %>%
      left_join(ch20rsc %>% select(CU, CU_n, CU_name) %>% distinct(), by = 'CU_n') 
    
    scale_color = scale_color_iwanthue(name = 'CU', hmin = 0, hmax = 360, cmin = 0, cmax = 80,
                                       lmin = 10, lmax = 95)
    color_var = "CU_name"
    
    #which CU has minimum and maximum median effect
    min_cu <- posterior_df %>% 
      group_by(CU_n, CU_name) %>% 
      summarize(median_effect = median(!!sym(effect)),
                CU_name = first(CU_name)) %>% 
      ungroup() %>%
      filter(median_effect == min(median_effect))
    
    max_cu <- posterior_df %>%
      group_by(CU_n, CU_name) %>% 
      summarize(median_effect = median(!!sym(effect)),
                CU_name = first(CU_name)) %>% 
      ungroup() %>%
      filter(median_effect == max(median_effect))
    
    #color by CU and lacel the CU which has minimum and maximum median effect
    plot1 <- ggplot() +
      stat_density(data= posterior_df, aes(!!sym(effect), color = !!sym(color_var), group = CU_n),
                   geom = 'line', position = 'identity', 
                   alpha = 0.05, linewidth = 1.5) +
      geom_vline(xintercept = 0, color = 'slategray', linewidth = 0.8) +
      labs(title = model, x = x_name, y = y_name) +
      xlim(xlim[1], xlim[2]) +
      scale_color +
      geom_density(aes(posterior$b_for), color = 'black', linewidth = 1.2, alpha = 0.2)+
      # geom_text(data = min_cu, aes(x = median_effect, y = 1, lacel = CU_name, color = !!sym(color_var)), size = 4)+
      # geom_text(data = max_cu, aes(x = median_effect, y = 1, lacel = CU_name, color = !!sym(color_var)), size = 4)+
      # #vline at the median value of the posterior
      geom_vline(xintercept = median(posterior$b_for), color = 'black', linetype = 'dashed')+
      theme_classic()+
      theme(legend.position = "right",
            legend.key.width = unit(0.5, "cm"),
            legend.key.height = unit(0.8, "lines"),
            #1 column for legend
            legend.cox = "vertical",
            legend.text = element_text(size = 7),
            legend.spacing.y = unit(0.001, "cm"),
            axis.title.x = element_text(size = 8),
            axis.title.y = element_text(size = 8),
            axis.text.x = element_text(size = 8),
            axis.text.y = element_text(size = 8),
            # plot.title = element_text(size = 10, hjust = 0.5)
            plot.title = element_text(size = 10, hjust = 0, vjust = -0.1)
      )+
      guides(color = guide_legend(override.aes = list(alpha = 1), ncol =1))
    
  } else {
    
    
    posterior_df <- posterior %>%
      select(starts_with('b_for_rv')) %>%
      pivot_longer(cols = everything(), 
                   names_to = 'River', 
                   names_prefix = 'b_for_rv',
                   values_to = effect) %>%
      mutate(River_n = as.numeric(str_extract(River, '\\d+')))# %>% 
    # select(-River) 
    
    #color by river
    plot1 <- ggplot() +
      stat_density(data= posterior_df, aes(!!sym(effect), 
                                           group = River), 
                   color = "#ADcCA5",
                   geom = 'line', position = 'identity', 
                   alpha = 0.05, linewidth = 1) + 
      geom_vline(xintercept = 0, color = 'slategray', linewidth = 0.8) +
      labs(title = model, x = x_name, y = y_name) +
      xlim(xlim[1], xlim[2]) +
      # scale_color +
      geom_density(aes(posterior$b_for), color = 'black', linewidth = 1.2, alpha = 0.2)+
      #vline at the median value of the posterior
      geom_vline(xintercept = median(posterior$b_for), color = 'black', linetype = 'dashed')+
      theme_classic()+
      theme(legend.position = 'right',
            axis.title.x = element_text(size = 8),
            axis.title.y = element_text(size = 8),
            axis.text.x = element_text(size = 8),
            axis.text.y = element_text(size = 8),
            legend.text = element_text(size = 7),
            legend.spacing.y = unit(0.001, "cm"),
            legend.key.width = unit(0.5, "cm"),
            legend.key.height = unit(0.8, "lines"),
            # plot.title = element_text(size = 10, hjust = 0.5)
            plot.title = element_text(size = 10, hjust = 0, vjust = -0.1)
      )+
      guides(color = guide_legend(override.aes = list(alpha = 1, linewidth = 1.6), ncol = 1))
    
    if(global_only){
      
      
      plot1 <- ggplot() +
        geom_vline(xintercept = 0, color = 'slategray', linewidth = 0.8) +
        labs(title = model, x = x_name, y = y_name) +
        xlim(xlim[1], xlim[2]) +
        # scale_color +
        geom_density(aes(posterior$b_for), color = 'black', 
                     linewidth = 1.2, alpha = 0.1)+
        geom_text(x = median(posterior$b_for), y = 1, 
                  lacel = paste("Median:", round(median(posterior$b_for), 2)),
                  color = 'black', size = 4, hjust = 0.5)+
        #vline at the median value of the posterior
        geom_vline(xintercept = median(posterior$b_for), color = 'black', linetype = 'dashed')+
        theme_classic()+
        theme(legend.position = c(0.8,0.5),
              axis.title.x = element_text(size = 8),
              axis.title.y = element_text(size = 8),
              axis.text.x = element_text(size = 8),
              axis.text.y = element_text(size = 8),
              legend.text = element_text(size = 7),
              legend.spacing.y = unit(0.001, "cm"),
              legend.key.width = unit(0.5, "cm"),
              legend.key.height = unit(0.8, "lines"),
              # plot.title = element_text(size = 10, hjust = 0.5)
              plot.title = element_text(size = 10, hjust = 0, vjust = -0.1)
        )+
        guides(color = guide_legend(override.aes = list(alpha = 1, linewidth = 1.6), ncol = 1))
      
    } else{
      
      
      posterior_df <- posterior %>%
        select(starts_with('b_for_rv')) %>%
        pivot_longer(cols = everything(), 
                     names_to = 'River', 
                     names_prefix = 'b_for_rv',
                     values_to = effect) %>%
        mutate(River_n = as.numeric(str_extract(River, '\\d+'))) #%>% 
      # select(-River) 
      
      #color by river
      plot1 <- ggplot() +
        stat_density(data= posterior_df, aes(!!sym(effect), 
                                             group = River, 
                                             color = 'River'),
                     geom = 'line', position = 'identity', 
                     alpha = 0.05, linewidth = 1) +
        geom_vline(xintercept = 0, color = 'slategray', linewidth = 0.8) +
        labs(title = model, x = x_name, y = y_name) +
        xlim(xlim[1], xlim[2]) +
        # scale_color +
        stat_density(aes(posterior$b_for, color = 'Coastwide'), geom = 'line', position = 'identity', 
                     linewidth = 1.2, alpha = 1)+
        #vline at the median value of the posterior
        geom_vline(xintercept = median(posterior$b_for), color = 'black', linetype = 'dashed')+
        scale_color_manual(values = c('River' = '#ADcCA5', 'Coastwide' = 'black'))+
        theme_classic()+
        theme(legend.position = c(0.8,0.5),
              axis.title.x = element_text(size = 8),
              axis.title.y = element_text(size = 8),
              axis.text.x = element_text(size = 8),
              axis.text.y = element_text(size = 8),
              legend.text = element_text(size = 7),
              legend.spacing.y = unit(0.001, "cm"),
              legend.key.width = unit(0.5, "cm"),
              legend.key.height = unit(0.8, "lines"),
              # plot.title = element_text(size = 10, hjust = 0.5)
              plot.title = element_text(size = 10, hjust = 0, vjust = -0.1)
        )+
        guides(color = guide_legend(override.aes = list(alpha = 1, linewidth = 1.6), ncol = 1))
      
    }
    
  }
  
  return(plot1)
}


plot_productivity_decline_manuscript_new <- function(posterior = bh_chm_eca_sst, 
                                                 effect = "eca", species = "chum", 
                                                 average_cda_2022 = average_cda_2022,
                                                 max_eca_2022 = max_eca_2022,
                                                 model = "BH model with NPGO, LH SST", 
                                                 by_river = FALSE, hd = FALSE){
  
  
  if(species == "chum"){
    df <- ch20rsc 
    df$sst.std <- (ch20rsc$spring_ersst-mean(ch20rsc$spring_ersst))/sd(ch20rsc$spring_ersst)
    
  } else if(species == "pink"){
    df <- pk10r
    df$sst.std <- (pk10r$spring_ersst-mean(pk10r$spring_ersst))/sd(pk10r$spring_ersst)
  }
  
  if(effect == "eca"){
    forestry <- seq(0,1,length.out=100)
    
    b <- posterior %>% select(ends_with("b_for"))
    
    # forestry_sqrt <- sqrt(forestry)
    
    # forestry_sqrt_std = (forestry_sqrt-mean(forestry_sqrt))/sd(forestry_sqrt)
    
    forestry_diff <- sqrt(forestry)/sd(df$sqrt.ECA)
    
  }else if(effect == "cpd"){
    
    forestry <- seq(0,100,length.out=100)
    
    b <- posterior %>% select(ends_with("b_for"))
    
    # forestry_sqrt <- sqrt(forestry)
    
    # forestry_sqrt_std = (forestry_sqrt-mean(forestry_sqrt))/sd(forestry_sqrt)
    
    forestry_diff <- sqrt(forestry)/sd(df$sqrt.CPD)
    
  }else if(effect == "sst"){
    forestry <- seq(10,15,length.out=100)
    b <- posterior %>% select(ends_with("b_sst"))
    
    # forestry_sqrt_std = (forestry-mean(forestry))/sd(forestry)
    
    forestry_diff <- forestry/sd(df$spring_ersst)
    
  }else if(effect == "npgo"){
    forestry <- seq(-3,3,length.out=100)
    b <- posterior %>% select(ends_with("b_npgo"))
    
    # forestry_sqrt_std = (forestry-mean(forestry))/sd(forestry)
    
    forestry_diff <- forestry/sd(df$winter_npgo)
    
  }
  
  
  
  # no_forestry <- min(forestry_sqrt_std)
  
  # ch_chm_eca_sst=read.csv(here('stan models','outs','posterior',ch_chm_eca_sst),check.names=F)
  
  
  
  global_prediction <- apply(exp(as.matrix(b[,1])%*%
                                   (forestry_diff))*100 - 100,2,median)
  
  global_025 <- apply(exp(as.matrix(b[,1])%*%
                            (forestry_diff))*100 - 100,2,quantile,c(0.025), 
                      row.names = c("q025"))
  
  global_975 <- apply(exp(as.matrix(b[,1])%*%
                            (forestry_diff))*100 - 100,2,quantile,c(0.975),
                      row.names = c("q975"))
  global_750 <- apply(exp(as.matrix(b[,1])%*%
                            (forestry_diff))*100 - 100,2,quantile,c(0.75),
                      row.names = c("q750"))
  
  global_250 <- apply(exp(as.matrix(b[,1])%*%
                            (forestry_diff))*100 - 100,2,quantile,c(0.25),
                      row.names = c("q250"))
  
  global_900 <- apply(exp(as.matrix(b[,1])%*%
                            (forestry_diff))*100 - 100,2,quantile,c(0.9),
                      row.names = c("q900"))
  
  global_100 <- apply(exp(as.matrix(b[,1])%*%
                            (forestry_diff))*100 - 100,2,quantile,c(0.1),
                      row.names = c("q100"))
  
  # calculate high density credible intervals
  
  hd_df <- apply(exp(as.matrix(b[,1])%*%
                       (forestry_diff))*100 - 100,2,hdi, 
                 ci = c(0.5,0.8,0.95))
  
  # extract hd intervals from hd_df
  
  for(i in 1:100){
    hd_50_lower <- hd_df[[i]]$CI_low[1]
    hd_50_upper <- hd_df[[i]]$CI_high[1]
    
    hd_80_lower <- hd_df[[i]]$CI_low[2]
    hd_80_upper <- hd_df[[i]]$CI_high[2]
    
    hd_95_lower <- hd_df[[i]]$CI_low[3]
    hd_95_upper <- hd_df[[i]]$CI_high[3]
    
    if(i == 1){
      hd_intervals <- data.frame(hd_50_lower = hd_50_lower,
                                 hd_50_upper = hd_50_upper,
                                 hd_80_lower = hd_80_lower,
                                 hd_80_upper = hd_80_upper,
                                 hd_95_lower = hd_95_lower,
                                 hd_95_upper = hd_95_upper)
    } else {
      hd_intervals <- rbind(hd_intervals, data.frame(hd_50_lower = hd_50_lower,
                                                     hd_50_upper = hd_50_upper,
                                                     hd_80_lower = hd_80_lower,
                                                     hd_80_upper = hd_80_upper,
                                                     hd_95_lower = hd_95_lower,
                                                     hd_95_upper = hd_95_upper))
    }
  }
  
  
  
  
  
  
  global_df <- data.frame(forestry = forestry,
                          productivity_median = global_prediction,
                          q025 = global_025,
                          q975 = global_975,
                          q750 = global_750,
                          q250 = global_250,
                          q900 = global_900,
                          q100 = global_100
                          ) %>% 
    cbind(hd_intervals)
  
  full_productivity <- NULL
  
  if(hd == TRUE){
    ymin_95 = "hd_95_lower"
    ymax_95 = "hd_95_upper"
    ymin_80 = "hd_80_lower"
    ymax_80 = "hd_80_upper"
    ymin_50 = "hd_50_lower"
    ymax_50 = "hd_50_upper"
    
  } else{
    ymin_95 = "q025"
    ymax_95 = "q975"
    ymin_80 = "q100"
    ymax_80 = "q900"
    ymin_50 = "q250"
    ymax_50 = "q750"
    
  }
  
   if(effect == "cpd"){
      p1 <- ggplot(full_productivity) +
        # geom_line(aes(x = forestry, y = productivity_median, group = River,
        #               color = "watershed level\nforestry effect"),alpha=0.5) +
        
        geom_ribbon(data = global_df, aes(x = forestry, ymin = !!sym(ymin_95), ymax = !!sym(ymax_95),
                                          alpha = "95% credible\ninterval",
                                          fill = "95% credible\ninterval"))+
        
        geom_ribbon(data = global_df, aes(x = forestry, ymin = !!sym(ymin_80), ymax = !!sym(ymax_80),
                                          alpha = "80% credible\ninterval",
                                          fill = "80% credible\ninterval"))+
        
        geom_ribbon(data = global_df, aes(x = forestry, ymin = !!sym(ymin_50), ymax = !!sym(ymax_50),
                                          alpha = "50% credible\ninterval",
                                          fill = "50% credible\ninterval"))+
        geom_line(data = global_df, 
                  aes(x = forestry, y = productivity_median, color = "Median coastwide\nchange"), linewidth = 1) +
        geom_segment(aes(x = unique(average_cda_2022$average_cda_2022),
                         xend = unique(average_cda_2022$average_cda_2022),
                         y = -75,
                         yend = global_df$productivity_median[which.min(abs(forestry - average_cda_2022$average_cda_2022))],
                         color = "gray"),
                     linetype = "dashed", linewidth = 0.8) +
        # add horizontal line
        geom_segment(aes(x = 0,
                         xend = average_cda_2022$average_cda_2022,
                         y = global_df$productivity_median[which.min(abs(forestry - average_cda_2022$average_cda_2022))],
                         yend = global_df$productivity_median[which.min(abs(forestry - average_cda_2022$average_cda_2022))],
                         color = "gray"),
                     linetype = "dashed", linewidth = 0.8) +
        annotate("text",x = average_cda_2022$average_cda_2022,
                 y = global_df$productivity_median[which.min(abs(forestry - average_cda_2022$average_cda_2022))],
                 label = paste0("2022 CDA: ",round(average_cda_2022$average_cda_2022,1),"%\n",
                                "Median change: ",round(global_df$productivity_median[which.min(abs(forestry - average_cda_2022$average_cda_2022))],1),"%"),
                 vjust = -0.5, color = "black", size = 3, hjust = 0
        )+
        
        scale_color_manual("",values = c("Median coastwide\nchange" = "black")) +
        scale_fill_manual("",values  = c("95% credible\ninterval" = "#A0A99A",
                                         "80% credible\ninterval" =  "#8DAB86",
                                         "50% credible\ninterval" = "#3E7D62"
        )) +
        scale_alpha_manual("",values  = c("95% credible\ninterval" = 0.35,
                                          "80% credible\ninterval" = 0.65,
                                          "50% credible\ninterval" = 0.85
                                          
        )) +
        ylim(-100,50) +
        scale_x_continuous(n.breaks = 5) +
        labs(title = model,
             x = ifelse(effect == "eca", "Equivalent clearcut area", "Cumulative disturbance (%)"),
             y = "Median change\n in recruitment (%)") +
        theme_classic() +
        theme(legend.position = "none",
              legend.title = element_blank(),
              legend.key.size = unit(0.2, "cm"),
              legend.key.width = unit(1, "cm"),
              axis.title.x = element_text(size = 8),
              axis.title.y = element_text(size = 8),
              axis.text.x = element_text(size = 8),
              axis.text.y = element_text(size = 8),
              plot.title = element_text(size = 10, hjust = 0.5))+
        guides(color = guide_legend(override.aes = list(alpha = 1, linewidth = 1.5)),
               
        )
    } else if(effect == "eca"){
      
      p1 <- ggplot(full_productivity) +
        # geom_line(aes(x = forestry, y = productivity_median, group = River,
        #               color = "watershed level\nforestry effect"),alpha=0.5) +
        
        geom_ribbon(data = global_df, aes(x = forestry, ymin = !!sym(ymin_95), ymax = !!sym(ymax_95),
                                          alpha = "95% credible\ninterval",
                                          fill = "95% credible\ninterval"))+
        
        geom_ribbon(data = global_df, aes(x = forestry, ymin = !!sym(ymin_80), ymax = !!sym(ymax_80),
                                          alpha = "80% credible\ninterval",
                                          fill = "80% credible\ninterval"))+
        
        geom_ribbon(data = global_df, aes(x = forestry, ymin = !!sym(ymin_50), ymax = !!sym(ymax_50),
                                          alpha = "50% credible\ninterval",
                                          fill = "50% credible\ninterval"))+
        geom_line(data = global_df, 
                  aes(x = forestry, y = productivity_median, color = "Median coastwide\nchange"), linewidth = 1) +
        geom_segment(aes(x = unique(max_eca_2022$max_average_eca_2022),
                         xend = unique(max_eca_2022$max_average_eca_2022),
                         y = -75,
                         yend = global_df$productivity_median[which.min(abs(forestry - max_eca_2022$max_average_eca_2022))],
                         color = "gray"),
                     linetype = "dashed", linewidth = 0.8) +
        # add horizontal line
        geom_segment(aes(x = 0,
                         xend = max_eca_2022$max_average_eca_2022,
                         y = global_df$productivity_median[which.min(abs(forestry - max_eca_2022$max_average_eca_2022))],
                         yend = global_df$productivity_median[which.min(abs(forestry - max_eca_2022$max_average_eca_2022))],
                         color = "gray"),
                     linetype = "dashed", linewidth = 0.8) +
        annotate("text",x = max_eca_2022$max_average_eca_2022,
                 y = global_df$productivity_median[which.min(abs(forestry - max_eca_2022$max_average_eca_2022))],
                 label = paste0("Maximum ECA: ",round(max_eca_2022$max_average_eca_2022*100,1),"%\n",
                                "Median change: ",round(global_df$productivity_median[which.min(abs(forestry - max_eca_2022$max_average_eca_2022))],1),"%"),
                 vjust = -0.5, color = "black", size = 3, hjust = 0
        )+
        
        scale_color_manual("",values = c("Median coastwide\nchange" = "black")) +
        scale_fill_manual("",values  = c("95% credible\ninterval" = "#A0A99A",
                                         "80% credible\ninterval" =  "#8DAB86",
                                         "50% credible\ninterval" = "#3E7D62"
        )) +
        scale_alpha_manual("",values  = c("95% credible\ninterval" = 0.35,
                                          "80% credible\ninterval" = 0.65,
                                          "50% credible\ninterval" = 0.85
                                          
        )) +
        ylim(-100,50) +
        scale_x_continuous(n.breaks = 5) +
        labs(title = model,
             x = ifelse(effect == "eca", "Equivalent clearcut area", "Cumulative disturbance (%)"),
             y = "Median change\n in recruitment (%)") +
        theme_classic() +
        theme(legend.position = "none",
              legend.title = element_blank(),
              legend.key.size = unit(0.2, "cm"),
              legend.key.width = unit(1, "cm"),
              axis.title.x = element_text(size = 8),
              axis.title.y = element_text(size = 8),
              axis.text.x = element_text(size = 8),
              axis.text.y = element_text(size = 8),
              plot.title = element_text(size = 10, hjust = 0.5))+
        guides(color = guide_legend(override.aes = list(alpha = 1, linewidth = 1.5)),
               
        )
  }
  
  
  return(p1)
  
}

plot_sst_effect_manuscript <- function(posterior = bh_chm_eca_sst, effect = "sst", species = "chum", 
                                       model = "BH model with NPGO", 
                                       color_by = "none", xlim = c(-1, 1)) {
  
  if(species == "chum"){
    df <- ch20rsc
    posterior_rv <- posterior %>% 
      dplyr::select(starts_with('b_sst_rv')) %>%
      pivot_longer(cols = everything(), 
                   names_to = 'River', 
                   names_prefix = 'b_sst_rv',
                   values_to = 'sst_effect') %>%
      mutate(River_n = as.numeric(str_extract(River, '\\d+'))) %>% 
      dplyr::select(-River) %>%
      left_join(df %>% dplyr::select(River_n, CU, CU_name, X_LONG, Y_LAT) %>% 
                  distinct(), by = 'River_n')
    
  } else if(species == "pink"){
    df <- pk10r
    posterior_rv <- posterior %>% 
      dplyr::select(starts_with('b_sst_rv')) %>%
      pivot_longer(cols = everything(), 
                   names_to = 'River', 
                   names_prefix = 'b_sst_rv',
                   values_to = 'sst_effect') %>%
      mutate(River_n = as.numeric(str_extract(River, '\\d+'))) %>% 
      dplyr::select(-River) %>%
      left_join(df %>% dplyr::select(River_n, X_LONG, Y_LAT) %>% 
                  distinct(), by = 'River_n')
  }
  
  
  
  # if(color_by == "CU_name"){
  #   color_var = "CU_name"
  #   color_name = "CU"
  #   scale_color = scale_color_iwanthue(name = 'Conservation Unit', hmin = 0, hmax = 360, cmin = 0, cmax = 80,
  #                                      lmin = 10, lmax = 95)
  #   
  #   
  # } else if(color_by == "Y_LAT"){
  #   color_var = "Y_LAT"
  #   color_name = "Latitude"
  #   scale_color = scale_color_viridis_c(name = 'Latitude', direction = -1)
  #   
  #   
  # } else if(color_by == "CU"){
  #   
  #   color_var = "CU"
  #   color_name = "CU"
  #   scale_color = scale_color_iwanthue(name = 'Conservation Unit', hmin = 0, hmax = 360, cmin = 0, cmax = 80,
  #                                      lmin = 10, lmax = 95)
  #   
  # } else if(color_by == "none"){
  #   scale_color = scale_color_manual()
  # }
  
  if(species == "chum"){
    p1 <- ggplot()+
      stat_density(data= posterior_rv, aes(sst_effect, 
                                           # color = !!sym(color_by), 
                                           group = River_n),
                   color = "#C78c63",
                   geom = 'line', position = 'identity', 
                   alpha = 0.03, linewidth = 1) +
      geom_vline(xintercept = 0, color = 'slategray', linewidth = 0.8) +
      labs(title = model, 
           x = 'Standardized coefficients', y = 'Posterior density of\nSST effect') +
      xlim(xlim[1], xlim[2]) +
      geom_density(aes(posterior$b_sst), color = 'black', linewidth = 1.2, alpha = 0.2)+
      # scale_color_iwanthue(name = 'CU', hmin = 0, hmax = 360, cmin = 0, cmax = 80,
      #                      lmin = 10, lmax = 95) +
      # scale_color +
      geom_vline(xintercept = median(posterior$b_sst), color = 'black', linetype = 'dashed') + 
      theme_classic()+
      theme(legend.position = "right",
            legend.key.width = unit(0.5, "cm"),
            legend.key.height = unit(0.5, "lines"),
            legend.text = element_text(size = 7),
            legend.spacing.y = unit(0.002, "cm"),
            axis.title.x = element_text(size = 8),
            axis.title.y = element_text(size = 8),
            axis.text.x = element_text(size = 8),
            axis.text.y = element_text(size = 8),
            # plot.title = element_text(size = 10, hjust = 0.5)
            plot.title = element_text(size = 10, hjust = 0, vjust = -0.1)
      )+
      
      guides(color = guide_legend(override.aes = list(alpha = 1, linewidth = 2), ncol = 1))
  } else if(species == "pink"){
    p1 <- ggplot()+
      stat_density(data= posterior_rv, aes(sst_effect, group = River_n),
                   geom = 'line', position = 'identity', color = "#C78c63",
                   alpha = 0.03, linewidth = 1) +
      geom_vline(xintercept = 0, color = 'slategray', linewidth = 0.8) +
      labs(title = model, 
           x = 'Standardized coefficients', y = 'Posterior density of\nSST effect') +
      xlim(xlim[1], xlim[2]) +
      geom_density(aes(posterior$b_sst), color = 'black', linewidth = 1.2, alpha = 0.2)+
      # scale_color_iwanthue(name = 'CU', hmin = 0, hmax = 360, cmin = 0, cmax = 80,
      #                      lmin = 10, lmax = 95) +
      geom_vline(xintercept = median(posterior$b_sst), color = 'black', linetype = 'dashed') + 
      theme_classic()+
      theme(legend.position = "right",
            legend.key.width = unit(0.5, "cm"),
            legend.key.height = unit(0.5, "lines"),
            legend.text = element_text(size = 7),
            legend.spacing.y = unit(0.002, "cm"),
            axis.title.x = element_text(size = 8),
            axis.title.y = element_text(size = 8),
            axis.text.x = element_text(size = 8),
            axis.text.y = element_text(size = 8),
            # plot.title = element_text(size = 10, hjust = 0.5)
            plot.title = element_text(size = 10, hjust = 0, vjust = -0.1)
      )+
      guides(color = guide_legend(override.aes = list(alpha = 1, linewidth = 2), ncol = 1))
  }
  
  return(p1)
  
}


plot_npgo_effect_manuscript <- function(posterior = bh_chm_eca_npgo, 
                                        effect = "npgo", species = "chum", 
                                        model = "BH model with NPGO", 
                                        xlim = c(-0.5,0.5)) {
  
  
  
  if(species == "chum"){
    df <- ch20rsc
    posterior_rv <- posterior %>% 
      select(starts_with('b_npgo_rv')) %>%
      pivot_longer(cols = everything(), 
                   names_to = 'River', 
                   names_prefix = 'b_npgo_rv',
                   values_to = 'npgo_effect') %>%
      mutate(River_n = as.numeric(str_extract(River, '\\d+'))) %>% 
      select(-River) %>%
      left_join(df %>% select(River_n, CU_name, X_LONG, Y_LAT) %>% distinct(), by = 'River_n')
  } else if(species == "pink"){
    df <- pk10r
    posterior_rv <- posterior %>% 
      select(starts_with('b_npgo_rv')) %>%
      pivot_longer(cols = everything(), 
                   names_to = 'River', 
                   names_prefix = 'b_npgo_rv',
                   values_to = 'npgo_effect') %>%
      mutate(River_n = as.numeric(str_extract(River, '\\d+'))) %>% 
      select(-River) %>%
      left_join(df %>% select(River_n, X_LONG, Y_LAT) %>% distinct(), by = 'River_n')
  }
  
  
  
  if(species == "chum"){
    p1 <- ggplot()+
      stat_density(data= posterior_rv, aes(npgo_effect, 
                                           # color = CU_name, 
                                           group = River_n),
                   color = "#829Dc6",
                   geom = 'line', position = 'identity', 
                   alpha = 0.03, linewidth = 1) +
      geom_vline(xintercept = 0, color = 'slategray', linewidth = 0.8) +
      labs(title = model, 
           x = 'Standardized coefficients', y = 'Posterior density of\nNPGO effect') +
      xlim(xlim[1], xlim[2]) +
      geom_density(aes(posterior$b_npgo), color = 'black', linewidth = 1.2, alpha = 0.2)+
      scale_color_iwanthue(name = 'Conservation Unit', hmin = 0, hmax = 360, cmin = 0, cmax = 80,
                           lmin = 10, lmax = 95) +
      geom_vline(xintercept = median(posterior$b_npgo), color = 'black', linetype = 'dashed') + 
      theme_classic()+
      theme(legend.position = "right",
            legend.key.width = unit(0.5, "cm"),
            legend.key.height = unit(0.5, "lines"),
            legend.text = element_text(size = 7),
            legend.spacing.y = unit(0.002, "cm"),
            axis.title.x = element_text(size = 8),
            axis.title.y = element_text(size = 8),
            axis.text.x = element_text(size = 8),
            axis.text.y = element_text(size = 8),
            # plot.title = element_text(size = 10, hjust = 0.5)
            plot.title = element_text(size = 10, hjust = 0, vjust = -0.1)
      )+
      guides(color = guide_legend(override.aes = list(alpha = 1, linewidth = 2), ncol = 1))
    
    
  } else if(species == "pink"){
    p1 <- ggplot()+
      stat_density(data= posterior_rv, aes(npgo_effect, group = River_n),
                   geom = 'line', position = 'identity', color ="#829Dc6",
                   alpha = 0.03, linewidth = 1) +
      geom_vline(xintercept = 0, color = 'slategray', linewidth = 0.8) +
      labs(title = model, 
           x = 'Standardized coefficients', y = 'Posterior density of\nNPGO effect') +
      xlim(xlim[1], xlim[2]) +
      geom_density(aes(posterior$b_npgo), color = 'black', linewidth = 1.2, alpha = 0.2)+
      # scale_color_iwanthue(name = 'CU', hmin = 0, hmax = 360, cmin = 0, cmax = 80,
      #                      lmin = 10, lmax = 95) +
      geom_vline(xintercept = median(posterior$b_npgo), color = 'black', linetype = 'dashed') + 
      theme_classic()+
      theme(legend.position = "right",
            legend.key.width = unit(0.5, "cm"),
            legend.key.height = unit(0.5, "lines"),
            legend.text = element_text(size = 7),
            legend.spacing.y = unit(0.002, "cm"),
            axis.title.x = element_text(size = 8),
            axis.title.y = element_text(size = 8),
            axis.text.x = element_text(size = 8),
            axis.text.y = element_text(size = 8),
            # plot.title = element_text(size = 10, hjust = 0.5)
            plot.title = element_text(size = 10, hjust = 0, vjust = -0.1)
      )+
      guides(color = guide_legend(override.aes = list(alpha = 1, linewidth = 2), ncol = 1))
  }
  
  
  
  return(p1)
  
}



ric_chm_eca_ocean_covariates_logR_long_chain=read.csv(here('salmon_forestry_data_analysis','stan models','outs','posterior',
                                                'ric_chm_eca_ocean_covariates_logR_long_chain.csv'),check.names=F)
ric_chm_cpd_ocean_covariates_logR_long_chain=read.csv(here('salmon_forestry_data_analysis','stan models','outs','posterior',
                                                'ric_chm_cpd_ocean_covariates_logR_long_chain.csv'),check.names=F)



ric_pk_eca_ersst_long_chain = read.csv(here('salmon_forestry_data_analysis','stan models',
                                 'outs',
                                 'posterior',
                                 'ric_pk_eca_st_noac_ocean_covariates_logR_long_chain_sigma_vector.csv'),check.names=F)

ric_pk_cpd_ersst_long_chain = read.csv(here('salmon_forestry_data_analysis','stan models',
                                 'outs',
                                 'posterior',
                                 'ric_pk_cpd_st_noac_ocean_covariates_logR_long_chain_sigma_vector.csv'),check.names=F)




#new plot for manuscript without plot numbers, with decline in recruitment, with same y axis for % change



plot_chum_A <- plot_forestry_effect_manuscript(posterior = ric_chm_cpd_ocean_covariates_logR_long_chain, 
                                               effect = "cpd", species = "chum", 
                                               model = "Cumulative disturbed area", xlim = c(-0.5, 0.5))+
  theme(legend.position = c(0.8,0.9),
        legend.title = element_blank(),
        legend.text = element_text(size = 8))+
  labs(y = "Posterior density")+
  theme(axis.title.x = element_text(size = 10),
        axis.title.y = element_text(size = 10))

#add legend for credible intervals for one figure
plot_chum_B <- plot_forestry_effect_manuscript(posterior = ric_chm_eca_ocean_covariates_logR_long_chain, 
                                               effect = "eca", species = "chum", 
                                               model = "Equivalent clearcut area", xlim = c(-0.5, 0.5))+
  theme(legend.position = "none")+
  labs(y = "Posterior density")+
  theme(axis.title.x = element_text(size = 10),
        axis.title.y = element_text(size = 10))

plot_chum_C <- plot_sst_effect_manuscript(posterior = ric_chm_cpd_ocean_covariates_logR_long_chain, 
                                          effect = "sst", species = "chum", 
                                          model = "Sea-surface temperature", 
                                          xlim = c(-0.5, 0.5))+
  theme(legend.position = "none")+
  labs(y = "Posterior density")+
  theme(axis.title.x = element_text(size = 10),
        axis.title.y = element_text(size = 10))

plot_chum_D <- plot_npgo_effect_manuscript(posterior = ric_chm_cpd_ocean_covariates_logR_long_chain, 
                                           effect = "npgo", species = "chum", 
                                           model = "North Pacific Gyre Oscillation", 
                                           xlim = c(-0.5, 0.5))+
  theme(legend.position = "none")+
  labs(y = "Posterior density")+
  theme(axis.title.x = element_text(size = 10),
        axis.title.y = element_text(size = 10))


plot_chum_E <- plot_productivity_decline_manuscript_new(posterior = ric_chm_cpd_ocean_covariates_logR_long_chain,
                                                    effect = "cpd", model = "", hd = FALSE)+
  ylim(c(-75,75))+
  scale_x_continuous(labels = scales::percent_format(accuracy = 1, scale = 1))+
  labs(y = "Change in productivity (%)",
       x = "Cumulative disturbed area")+
  theme(legend.position = c(0.95,0.99),
        legend.direction = "vertical",
        legend.key.size = unit(0.001, "cm"),
        legend.key.width = unit(0.5, "cm"),
        legend.key.height = unit(0.3, "cm"),
        legend.spacing = unit(0.00, "cm"),
        legend.justification = c("right", "top"),
        legend.box.background = element_rect(color = "transparent", fill = "transparent"),
        legend.box.margin = margin(0,0,0,0),
        #make it horizontal
        legend.box = "horizontal",
        legend.text = element_text(size = 7))+
  theme(axis.title.x = element_text(size = 10),
        axis.title.y = element_text(size = 10))
# guides(fill=guide_legend(nrow=1, byrow=TRUE))

plot_chum_F <- plot_productivity_decline_manuscript_new(posterior = ric_chm_eca_ocean_covariates_logR_long_chain,
                                                    effect = "eca", model = "", hd = FALSE)+
  ylim(c(-75,75))+
  #change x axis to go from 1 to 100 instead of 0 to 1
  scale_x_continuous(labels = scales::percent_format(accuracy = 1))+
  labs(y = "Change in productivity (%)")+
  theme(axis.title.x = element_text(size = 10),
        axis.title.y = element_text(size = 10))
# 
# 
# plot_chum_G <- plot_productivity_decline_manuscript(posterior = ric_chm_cpd_ocean_covariates_logR,
#                                                     effect = "sst", model = "Sea-surface temperature")+
#   ylim(c(-75,75))+
#   labs(y = "Median change in recruitment (%)")
# 
# plot_chum_H <- plot_productivity_decline_manuscript(posterior = ric_chm_cpd_ocean_covariates_logR,
#                                                     effect = "npgo", model = "North Pacific Gyre Oscillation")+
#   ylim(c(-75,75))+
#   labs(y = "Median change in recruitment (%)")



# plot_chum <- (plot_chum_a1 / plot_chum_a2 / plot_chum_a3 / plot_chum_a4)+ plot_layout(axes = 'collect') | 
#   ((plot_chum_c1  + plot_chum_c2 ) + plot_layout(axes = 'collect'))/(
#     (plot_chum_c3  + plot_chum_c4 ) + plot_layout(axes = 'collect')) 




plot_chum2 <- ((plot_chum_A / plot_chum_B / plot_chum_C / plot_chum_D)+ plot_layout(axes = 'collect') | 
                 ((plot_chum_E  / plot_chum_F ) ) ) + plot_layout(widths = c(1.7,1))
# plot_chum[[1]] <- plot_chum[[1]] + plot_layout(tag_level = 'new') 
# 

plot_chum2


# Pink 

plot_pink_G <- plot_forestry_effect_manuscript(posterior = ric_pk_cpd_ersst_long_chain, 
                                               effect = "cpd", species = "pink", 
                                               # model = "Ricker model with CPD", xlim = c(-1, 1))
                                               model = "Cumulative disturbed area", xlim = c(-0.5, 0.5))+
  theme(legend.position = "none")+
  labs(y = "Posterior density")+
  theme(axis.title.x = element_text(size = 10),
        axis.title.y = element_text(size = 10))

plot_pink_H <- plot_forestry_effect_manuscript(posterior = ric_pk_eca_ersst_long_chain,
                                               effect = "eca", species = "pink", 
                                               # model = "Ricker model with ECA", xlim = c(-1, 1))
                                               model = "Equivalent clearcut area", xlim = c(-0.5, 0.5))+
  theme(legend.position = "none")+
  labs(y = "Posterior density")+
  theme(axis.title.x = element_text(size = 10),
        axis.title.y = element_text(size = 10))

plot_pink_I <- plot_sst_effect_manuscript(posterior = ric_pk_cpd_ersst_long_chain,
                                          effect = "sst", species = "pink", 
                                          # model = "Ricker model with CPD", 
                                          model = "Sea-surface temperature",
                                          # xlim = c(-1, 1))
                                          xlim = c(-0.5, 0.5))+
  labs(y = "Posterior density")+
  theme(axis.title.x = element_text(size = 10),
        axis.title.y = element_text(size = 10))


plot_pink_J <- plot_npgo_effect_manuscript(posterior = ric_pk_cpd_ersst_long_chain,
                                           effect = "npgo", species = "pink", 
                                           # model = "Ricker model with CPD",
                                           model = "North Pacific Gyre Oscillation",
                                           # xlim = c(-1, 1))
                                           xlim = c(-0.5, 0.5))+
  labs(y = "Posterior density")+
  theme(axis.title.x = element_text(size = 10),
        axis.title.y = element_text(size = 10))


plot_pink_K <- plot_productivity_decline_manuscript_new(posterior = ric_pk_cpd_ersst_long_chain,  
                                                    species = "pink",
                                                    effect = "cpd", 
                                                    # model = "Ricker model with CPD")
                                                    model = "", hd = FALSE)+
  ylim(c(-75,75))+
  scale_x_continuous(labels = scales::percent_format(accuracy = 1, scale = 1))+
  labs(y = "Change in productivity (%)",
       x = "Cumulative disturbed area")+
  theme(axis.title.x = element_text(size = 10),
        axis.title.y = element_text(size = 10))

plot_pink_L <- plot_productivity_decline_manuscript_new(posterior = ric_pk_eca_ersst_long_chain,
                                                    species = "pink",
                                                    effect = "eca", 
                                                    # model = "Ricker model with ECA")
                                                    model = "", hd = FALSE)+
  scale_x_continuous(labels = scales::percent_format(accuracy = 1))+
  ylim(c(-75,75))+
  labs(y = "Change in productivity (%)")+
  theme(axis.title.x = element_text(size = 10),
        axis.title.y = element_text(size = 10))



plot_pink2 <- ((plot_pink_G / plot_pink_H / plot_pink_I / plot_pink_J)+ plot_layout(axes = 'collect') |
                 ((plot_pink_K  / plot_pink_L ))) + plot_layout(widths = c(1.7,1))

plot_pink2

plot_pink_chum_w_title2 <- ((wrap_elements(panel = plot_chum2 + plot_annotation(tag_levels = list(c('A','B','C','D','I','J')), 
                                                                                title = "Chum salmon")& 
                                             theme(plot.tag.position = c(0.05, 1),
                                                   plot.tag = element_text(size = 10, hjust = 0, vjust = 0, face = "bold")))) / (wrap_elements(panel = plot_pink2+  
                                                                                                                                                 plot_annotation(tag_levels = list(c('E','F','G','H','K','L')),
                                                                                                                                                                 # tag_suffix = ')',
                                                                                                                                                                 title = "Pink salmon")& 
                                                                                                                                                 theme(plot.tag.position = c(0.05, 1),
                                                                                                                                                       plot.tag = element_text(size = 10, hjust = 0, vjust = 0, face = "bold"))))) 
plot_pink_chum_w_title2

##save

# ggsave(here('output_figures_tables','manuscript_fig4_may2026_chum_pink_ricker_new_axis.png'),
#        plot = plot_pink_chum_w_title2,
#        width = 8,
#        height = 12,
#        units = 'in',
#        dpi = 500)


ggsave(here('output_figures_tables','manuscript_fig4_sep2026_chum_pink_ricker.pdf'),
       plot = plot_pink_chum_w_title2,
       width = 8,
       height = 12,
       units = 'in',
       dpi = 300)

ggsave(here('output_figures_tables','manuscript_fig4_sep2026_chum_pink_ricker.png'),
       plot = plot_pink_chum_w_title2,
       width = 8,
       height = 12,
       units = 'in', bg = "white",
       dpi = 300)


# add dashed lines for the average CDA across all rivers for 2022, and 2012
# add dashed lines for the average max ECA across all rivers

# chum

df <- ch20rsc

average_cda_2012 <- df %>% 
  group_by(River_n) %>% 
  summarize(max_cda = max(disturbedarea_prct_cs)) %>% 
  summarize(average_cda_2012 = mean(max_cda))

max_average_eca_2012 <- df %>% 
  group_by(River_n) %>% 
  summarize(max_eca = max(ECA_age_proxy_forested_only)) %>% 
  summarize(max_average_eca = mean(max_eca))
# pink

df_pink <- pk10r

average_cda_2012_pink <- df_pink %>% 
  group_by(River_n) %>% 
  summarize(max_cda = max(disturbedarea_prct_cs)) %>% 
  summarize(average_cda_2012 = mean(max_cda))

max_average_eca_pink_2012 <- df_pink %>%
  group_by(River_n) %>% 
  summarize(max_eca = max(ECA_age_proxy_forested_only)) %>% 
  summarize(max_average_eca = mean(max_eca))


recruitment_decline_df <- function(posterior, effect, species, covariate_value){
  
  if(species == "chum"){
    df <- ch20rsc 
    
  } else if(species == "pink"){
    df <- pk10r
  }
  
  recruitment_df <- NULL
  
  b <- posterior %>% select(ends_with("b_for"))
  
  if(effect == "eca"){
    # covariate_std = (sqrt(covariate_value)-mean(df$sqrt.ECA))/sd(df$sqrt.ECA)
    # 
    # forestry_eca <- seq(0,1, length.out = 100)
    # 
    # forestry_sqrt <- sqrt(forestry_eca)
    # 
    # forestry_sqrt_std = (forestry_sqrt-mean(forestry_sqrt))/sd(forestry_sqrt)
    # 
    # no_forestry <- min(forestry_sqrt_std)
    # no_forestry = (min((sqrt(df$disturbedarea_prct_cs)-mean(sqrt(df$disturbedarea_prct_cs)))/sd(sqrt(df$disturbedarea_prct_cs))))
    # 
    forestry_diff <- sqrt(covariate_value)/sd(df$sqrt.ECA)
    
    recruitment = (exp(as.matrix(b[,1])%*%
                         (forestry_diff)))*100 - 100
    
    
  } else if(effect == "cpd"){
    # covariate_std = (sqrt(covariate_value)-mean(df$sqrt.CPD))/sd(df$sqrt.CPD)
    # 
    # forestry_cpd <- seq(0,100, length.out = 100)
    # 
    # #to calculate no forestry in the standardized scale
    # forestry_sqrt <- sqrt(forestry_cpd)
    # 
    # forestry_sqrt_std = (forestry_sqrt-mean(forestry_sqrt))/sd(forestry_sqrt)
    # 
    # no_forestry <- min(forestry_sqrt_std)
    
    forestry_diff <- sqrt(covariate_value)/sd(df$sqrt.CPD)
    
    recruitment = (exp(as.matrix(b[,1])%*%
                                 (forestry_diff)))*100 - 100
  }
  
  
  recruitment_df = data.frame(species = species,
                              effect = effect,
                              covariate_value = covariate_value,
                              recruitment_median = round(median(recruitment),2),
                              recruitment_025 = quantile(recruitment, 0.025),
                              recruitment_975 = quantile(recruitment, 0.975)
  )
  
  return(recruitment_df)
}



#calculate recruitment decline for current_average_cpd and max_average_eca




forestry_data_timeseries <- read.csv(here("forestry_data_compilation", "inputs",
                                          "forestry_data", 
                                          "forestry_data_timeseries.csv"))

lookup_og <- read.csv(here("forestry_data_compilation", "inputs","salmon_datasets_plotting", "salmon_watersheds_lookup.csv"))


forestry_data_timeseries_2022 <- forestry_data_timeseries %>% 
  group_by(group,LINEAR_FEATURE_ID) %>% 
  filter(year == max(year)) %>%
  select(haarea_prct_cs, year, ECA_age_proxy_forested_only) %>% 
  rename(haarea_prct_cs_2022 = haarea_prct_cs, year_2022 = year,
         ECA_age_proxy_forested_only_2022 = ECA_age_proxy_forested_only)



forestry_data_timeseries_max_eca <- forestry_data_timeseries %>% 
  group_by(group,LINEAR_FEATURE_ID) %>% 
  select(year, ECA_age_proxy_forested_only) %>% 
  filter(ECA_age_proxy_forested_only == max(ECA_age_proxy_forested_only)) %>%
  # if there are multiple years with same max eca, then use the latest year
  filter(year == max(year)) %>%
  rename(max_eca_year = year,
         ECA_age_proxy_forested_only_max = ECA_age_proxy_forested_only)

ch20rsc_2022 <- ch20rsc %>% 
  left_join(lookup_og %>% 
              filter(Species == "CM") %>% 
              select(LINEAR_FEATURE_ID, GFE_ID), by = c("GFE_ID")) %>%
  left_join(forestry_data_timeseries_2022, by = c("LINEAR_FEATURE_ID")) %>% 
  left_join(forestry_data_timeseries_max_eca, by = c("LINEAR_FEATURE_ID")) 


pk10r_2022 <- pk10r %>%
  left_join(lookup_og %>% 
              filter(Species == "PKO" | Species == "PKE") %>% 
              select(LINEAR_FEATURE_ID, GFE_ID) %>% distinct(), by = c("GFE_ID")) %>%
  left_join(forestry_data_timeseries_2022, by = c("LINEAR_FEATURE_ID")) %>% 
  left_join(forestry_data_timeseries_max_eca %>% distinct(), by = c("LINEAR_FEATURE_ID")) 

average_cda_2022 <- ch20rsc_2022 %>% 
  group_by(River_n) %>% 
  summarize(max_cda_2022 = max(haarea_prct_cs_2022)) %>% 
  summarize(average_cda_2022 = mean(max_cda_2022))

max_eca_2022 <- ch20rsc_2022 %>% 
  group_by(River_n) %>% 
  summarize(max_eca_2022 = max(ECA_age_proxy_forested_only_max)) %>% 
  summarize(max_average_eca_2022 = mean(max_eca_2022))

average_cda_2022_pink <- pk10r_2022 %>% 
  group_by(River_n) %>% 
  summarize(max_cda_2022 = max(haarea_prct_cs_2022)) %>% 
  summarize(average_cda_2022 = mean(max_cda_2022))

max_eca_2022_pink <- pk10r_2022 %>% 
  group_by(River_n) %>% 
  summarize(max_eca_2022 = max(ECA_age_proxy_forested_only_max)) %>% 
  summarize(max_average_eca_2022 = mean(max_eca_2022))

chum_recruitment_decline_cda <- recruitment_decline_df(ric_chm_cpd_ocean_covariates_logR_long_chain,
                                                       effect = "cpd",
                                                       species = "chum",
                                                       covariate_value = average_cda_2022$average_cda_2022)




plot_chum_E <- plot_productivity_decline_manuscript_new(posterior = ric_chm_cpd_ocean_covariates_logR_long_chain, 
                                                        effect = "cpd", species = "chum",
                                                        average_cda_2022 = average_cda_2022,
                                                        max_eca_2022 = max_eca_2022,
                                                        model = "", hd = FALSE)+
  
  
  ylim(c(-75,75))+
  scale_x_continuous(labels = scales::percent_format(accuracy = 1, scale = 1))+
  labs(y = "Change in productivity (%)",
       x = "Cumulative disturbed area")+
  theme(legend.position = c(0.95,0.99),
        legend.direction = "vertical",
        legend.key.size = unit(0.001, "cm"),
        legend.key.width = unit(0.5, "cm"),
        legend.key.height = unit(0.3, "cm"),
        legend.spacing = unit(0.00, "cm"),
        legend.justification = c("right", "top"),
        legend.box.background = element_rect(color = "transparent", fill = "transparent"),
        legend.box.margin = margin(0,0,0,0),
        #make it horizontal
        legend.box = "horizontal",
        legend.text = element_text(size = 7))+
  theme(axis.title.x = element_text(size = 10),
        axis.title.y = element_text(size = 10))


# add maximum ECA lines

plot_chum_F <-  plot_productivity_decline_manuscript_new(posterior = ric_chm_eca_ocean_covariates_logR_long_chain,
                                                         effect = "eca", species = "chum",
                                                         average_cda_2022 = average_cda_2022,
                                                         max_eca_2022 = max_eca_2022,
                                                         model = "", hd = FALSE)+
  ylim(c(-75,75))+
  #change x axis to go from 1 to 100 instead of 0 to 1
  scale_x_continuous(labels = scales::percent_format(accuracy = 1))+
  labs(y = "Change in productivity (%)")+
  theme(axis.title.x = element_text(size = 10),
        axis.title.y = element_text(size = 10))


plot_pink_K <- plot_productivity_decline_manuscript_new(posterior = ric_pk_cpd_ersst_long_chain,  
                                                        species = "pink",
                                                        average_cda_2022 = average_cda_2022_pink,
                                                        max_eca_2022 = max_eca_2022_pink,
                                                        effect = "cpd", 
                                                        # model = "Ricker model with CPD")
                                                        model = "", hd = FALSE)+
  ylim(c(-75,75))+
  scale_x_continuous(labels = scales::percent_format(accuracy = 1, scale = 1))+
  labs(y = "Change in productivity (%)",
       x = "Cumulative disturbed area")+
  theme(axis.title.x = element_text(size = 10),
        axis.title.y = element_text(size = 10))

plot_pink_L <- plot_productivity_decline_manuscript_new(posterior = ric_pk_eca_ersst_long_chain,
                                                        species = "pink",
                                                        average_cda_2022 = average_cda_2022_pink,
                                                        max_eca_2022 = max_eca_2022_pink,
                                                        effect = "eca", 
                                                        # model = "Ricker model with ECA")
                                                        model = "", hd = FALSE)+
  scale_x_continuous(labels = scales::percent_format(accuracy = 1))+
  ylim(c(-75,75))+
  labs(y = "Change in productivity (%)")+
  theme(axis.title.x = element_text(size = 10),
        axis.title.y = element_text(size = 10))

plot_chum2 <- ((plot_chum_A / plot_chum_B / plot_chum_C / plot_chum_D)+ plot_layout(axes = 'collect') | 
                 ((plot_chum_E  / plot_chum_F ) ) ) + plot_layout(widths = c(1.7,1))
# plot_chum[[1]] <- plot_chum[[1]] + plot_layout(tag_level = 'new') 
# 

plot_chum2

plot_pink2 <- ((plot_pink_G / plot_pink_H / plot_pink_I / plot_pink_J)+ plot_layout(axes = 'collect') |
                 ((plot_pink_K  / plot_pink_L ))) + plot_layout(widths = c(1.7,1))

plot_pink2

plot_pink_chum_w_title2 <- ((wrap_elements(panel = plot_chum2 + plot_annotation(tag_levels = list(c('A','B','C','D','I','J')), 
                                                                                title = "Chum salmon")& 
                                             theme(plot.tag.position = c(0.05, 1),
                                                   plot.tag = element_text(size = 10, hjust = 0, vjust = 0, face = "bold")))) / (wrap_elements(panel = plot_pink2+  
                                                                                                                                                 plot_annotation(tag_levels = list(c('E','F','G','H','K','L')),
                                                                                                                                                                 # tag_suffix = ')',
                                                                                                                                                                 title = "Pink salmon")& 
                                                                                                                                                 theme(plot.tag.position = c(0.05, 1),
                                                                                                                                                       plot.tag = element_text(size = 10, hjust = 0, vjust = 0, face = "bold"))))) 
plot_pink_chum_w_title2

ggsave(here('output_figures_tables','manuscript_fig4_oct2026_chum_pink_ricker.pdf'),
       plot = plot_pink_chum_w_title2,
       width = 8,
       height = 12,
       units = 'in',
       dpi = 300)

ggsave(here('output_figures_tables','manuscript_fig4_oct2026_chum_pink_ricker.png'),
       plot = plot_pink_chum_w_title2,
       width = 8,
       height = 12,
       units = 'in', bg = "white",
       dpi = 300)

# use all watersheds within the CU to calculate CDA

forestry_data_timeseries_2022_all_cu_watersheds <- forestry_data_timeseries_2022 %>% 
  left_join(lookup_og %>% 
              filter(Species == "CM") %>% 
              select(LINEAR_FEATURE_ID, GFE_ID, CU), by = c("LINEAR_FEATURE_ID")) %>%
  filter(CU %in% unique(ch20rsc$CU))


forestry_data_timeseries_max_eca_all_cu_watersheds <- forestry_data_timeseries_max_eca %>% 
  left_join(lookup_og %>% 
              filter(Species == "CM") %>% 
              select(LINEAR_FEATURE_ID, GFE_ID, CU), by = c("LINEAR_FEATURE_ID")) %>%
  filter(CU %in% unique(ch20rsc$CU))


average_cda_2022_all <- forestry_data_timeseries_2022_all_cu_watersheds %>% 
  ungroup() %>% 
  summarize(average_cda_2022 = mean(haarea_prct_cs_2022, na.rm = TRUE)) 

max_eca_2022_all <- forestry_data_timeseries_max_eca_all_cu_watersheds %>% 
  ungroup() %>%
  summarize(max_average_eca_2022 = mean(ECA_age_proxy_forested_only_max))

plot_chum_E <- plot_productivity_decline_manuscript_new(posterior = ric_chm_cpd_ocean_covariates_logR_long_chain, 
                                                        effect = "cpd", species = "chum",
                                                        average_cda_2022 = average_cda_2022_all,
                                                        max_eca_2022 = max_eca_2022_all,
                                                        model = "", hd = FALSE)+
  
  
  ylim(c(-75,75))+
  scale_x_continuous(labels = scales::percent_format(accuracy = 1, scale = 1))+
  labs(y = "Change in productivity (%)",
       x = "Cumulative disturbed area")+
  theme(legend.position = c(0.95,0.99),
        legend.direction = "vertical",
        legend.key.size = unit(0.001, "cm"),
        legend.key.width = unit(0.5, "cm"),
        legend.key.height = unit(0.3, "cm"),
        legend.spacing = unit(0.00, "cm"),
        legend.justification = c("right", "top"),
        legend.box.background = element_rect(color = "transparent", fill = "transparent"),
        legend.box.margin = margin(0,0,0,0),
        #make it horizontal
        legend.box = "horizontal",
        legend.text = element_text(size = 7))+
  theme(axis.title.x = element_text(size = 10),
        axis.title.y = element_text(size = 10))


plot_chum_F <-  plot_productivity_decline_manuscript_new(posterior = ric_chm_eca_ocean_covariates_logR_long_chain,
                                                         effect = "eca", species = "chum",
                                                         average_cda_2022 = average_cda_2022,
                                                         max_eca_2022 = max_eca_2022_all,
                                                         model = "", hd = FALSE)+
  ylim(c(-75,75))+
  #change x axis to go from 1 to 100 instead of 0 to 1
  scale_x_continuous(labels = scales::percent_format(accuracy = 1))+
  labs(y = "Change in productivity (%)")+
  theme(axis.title.x = element_text(size = 10),
        axis.title.y = element_text(size = 10))



forestry_data_timeseries_2022_all_cu_watersheds_pink <- forestry_data_timeseries_2022 %>% 
  left_join(lookup_og %>% 
              filter(Species == "PKE" | Species == "PKO") %>% 
              select(LINEAR_FEATURE_ID, GFE_ID, CU), by = c("LINEAR_FEATURE_ID")) %>%
  filter(CU %in% unique(pk10r$CU))


forestry_data_timeseries_max_eca_all_cu_watersheds_pink <- forestry_data_timeseries_max_eca %>% 
  left_join(lookup_og %>% 
              filter(Species == "PKE" | Species == "PKO") %>% 
              select(LINEAR_FEATURE_ID, GFE_ID, CU), by = c("LINEAR_FEATURE_ID")) %>%
  filter(CU %in% unique(pk10r$CU))


average_cda_2022_all_pink <- forestry_data_timeseries_2022_all_cu_watersheds_pink %>% 
  ungroup() %>% 
  summarize(average_cda_2022 = mean(haarea_prct_cs_2022, na.rm = TRUE)) 

max_eca_2022_all_pink <- forestry_data_timeseries_max_eca_all_cu_watersheds_pink %>% 
  ungroup() %>%
  summarize(max_average_eca_2022 = mean(ECA_age_proxy_forested_only_max))


plot_pink_K <- plot_productivity_decline_manuscript_new(posterior = ric_pk_cpd_ersst_long_chain,  
                                                        species = "pink",
                                                        average_cda_2022 = average_cda_2022_all_pink,
                                                        max_eca_2022 = max_eca_2022_all_pink,
                                                        effect = "cpd", 
                                                        # model = "Ricker model with CPD")
                                                        model = "", hd = FALSE)+
  ylim(c(-75,75))+
  scale_x_continuous(labels = scales::percent_format(accuracy = 1, scale = 1))+
  labs(y = "Change in productivity (%)",
       x = "Cumulative disturbed area")+
  theme(axis.title.x = element_text(size = 10),
        axis.title.y = element_text(size = 10))

plot_pink_L <- plot_productivity_decline_manuscript_new(posterior = ric_pk_eca_ersst_long_chain,
                                                        species = "pink",
                                                        average_cda_2022 = average_cda_2022_all_pink,
                                                        max_eca_2022 = max_eca_2022_all_pink,
                                                        effect = "eca", 
                                                        # model = "Ricker model with ECA")
                                                        model = "", hd = FALSE)+
  scale_x_continuous(labels = scales::percent_format(accuracy = 1))+
  ylim(c(-75,75))+
  labs(y = "Change in productivity (%)")+
  theme(axis.title.x = element_text(size = 10),
        axis.title.y = element_text(size = 10))



plot_chum2 <- ((plot_chum_A / plot_chum_B / plot_chum_C / plot_chum_D)+ plot_layout(axes = 'collect') | 
                 ((plot_chum_E  / plot_chum_F ) ) ) + plot_layout(widths = c(1.7,1))
# plot_chum[[1]] <- plot_chum[[1]] + plot_layout(tag_level = 'new') 
# 

plot_chum2

plot_pink2 <- ((plot_pink_G / plot_pink_H / plot_pink_I / plot_pink_J)+ plot_layout(axes = 'collect') |
                 ((plot_pink_K  / plot_pink_L ))) + plot_layout(widths = c(1.7,1))

plot_pink2

plot_pink_chum_w_title2 <- ((wrap_elements(panel = plot_chum2 + plot_annotation(tag_levels = list(c('A','B','C','D','I','J')), 
                                                                                title = "Chum salmon")& 
                                             theme(plot.tag.position = c(0.05, 1),
                                                   plot.tag = element_text(size = 10, hjust = 0, vjust = 0, face = "bold")))) / (wrap_elements(panel = plot_pink2+  
                                                                                                                                                 plot_annotation(tag_levels = list(c('E','F','G','H','K','L')),
                                                                                                                                                                 # tag_suffix = ')',
                                                                                                                                                                 title = "Pink salmon")& 
                                                                                                                                                 theme(plot.tag.position = c(0.05, 1),
                                                                                                                                                       plot.tag = element_text(size = 10, hjust = 0, vjust = 0, face = "bold"))))) 
plot_pink_chum_w_title2

ggsave(here('output_figures_tables','manuscript_fig4_oct2026_chum_pink_ricker_all_watersheds_cu.pdf'),
       plot = plot_pink_chum_w_title2,
       width = 8,
       height = 12,
       units = 'in',
       dpi = 300)

ggsave(here('output_figures_tables','manuscript_fig4_oct2026_chum_pink_ricker_all_watersheds_cu.png'),
       plot = plot_pink_chum_w_title2,
       width = 8,
       height = 12,
       units = 'in', bg = "white",
       dpi = 300)



