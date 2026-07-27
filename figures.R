


library(haven)
library(dplyr)
library(ggplot2)
library(ggthemes)
library(ggpubr)
library(srvyr)
library(scales)


setwd("C:/Users/braul/OneDrive - Duke University/Papers/intergenmob_ind_proder")




# Main Figures  ---------------------------------------------------------------

# Figure 1

medb <- read_dta("data/marg_effectsm1.dta")
  

medb <- medb |> mutate(p05 = if_else(pval<.05,1,0),
                       reg = if_else(feature=="2.region" |
                                     feature=="3.region" |
                                     feature=="4.region" |
                                    feature=="5.region",1,0))


    
     
     
     medb |> filter(model=="indparent") |>  filter(reg==0) |> 
       ggplot(aes(reorder(factor(feature),-order), ymin=min, ymax=max, dydx, 
                  shape = factor(p05), col=factor(orderfacets))) +
       geom_pointrange() + geom_hline(yintercept = 0, col="tomato", linetype=2) +
       facet_grid(. ~ reorder(destination, orderfacets), scales = "free_y")  + coord_flip() +
       guides(shape="none") + theme_light() + labs(x="", y="Marginal Effect",
                                                   subtitle="At Least One Indigenous Parent") + scale_color_grey() +
       guides(col="none") 
     
     
  # Figure 2
    
     medb |> filter(model=="no_indparent") |>  filter(reg==0) |> 
       ggplot(aes(reorder(factor(feature),-order), ymin=min, ymax=max, dydx, 
                  shape = factor(p05), col=factor(orderfacets))) +
       geom_pointrange() + geom_hline(yintercept = 0, col="tomato", linetype=2) +
       facet_grid(. ~ reorder(destination, orderfacets), scales = "free_y")  + coord_flip() +
       guides(shape="none") + theme_light() + labs(x="", y="Marginal Effect",
                                                   subtitle="No Indigenous Parent") + scale_color_grey() +
       guides(col="none") 
     
     
     
     
     
     
     
     
     
     
     
     

# Appendix Figures --------------------------------------------------------

     
     
     db <- read_dta("data/marg_effectsrc1.dta")
     
     
     
     
     # Figure A1 
     
     
     db <- db |> mutate(p05 = if_else(pval<.05,1,0),
                        reg = if_else(feature=="2.region" |
                                        feature=="3.region" |
                                        feature=="4.region" |
                                        feature=="5.region",1,0))
     
     
     
     
     
     db |> filter(model=="indparent") |>  filter(reg==0) |> 
       ggplot(aes(reorder(factor(feature),-order), ymin=min, ymax=max, dydx, 
                  shape = factor(p05), col=factor(orderfacets))) +
       geom_pointrange() + geom_hline(yintercept = 0, col="tomato", linetype=2) +
       facet_grid(. ~ reorder(destination, orderfacets), scales = "free_y")  + coord_flip() +
       guides(shape="none") + theme_light() + labs(x="", y="Marginal Effect",
                                                   subtitle="At Least One Parent Speaker") + scale_color_grey() +
       guides(col="none") 
     
     
     # Figure A2
     
     db2 <- read_dta("data/marg_effectsrc2.dta")
     
     
     db2 <- db2 |> mutate(p05 = if_else(pval<.05,1,0),
                          reg = if_else(feature=="2.region" |
                                          feature=="3.region" |
                                          feature=="4.region" |
                                          feature=="5.region",1,0))
     
     
     
     
     
     db2 |> filter(model=="nonindparent") |>  filter(reg==0) |> 
       ggplot(aes(reorder(factor(feature),-order), ymin=min, ymax=max, dydx, 
                  shape = factor(p05), col=factor(orderfacets))) +
       geom_pointrange() + geom_hline(yintercept = 0, col="tomato", linetype=2) +
       facet_grid(. ~ reorder(destination, orderfacets), scales = "free_y")  + coord_flip() +
       guides(shape="none") + theme_light() + labs(x="", y="Marginal Effect",
                                                   subtitle="No Parent Speakers") + scale_color_grey() +
       guides(col="none")      
     
     ## Figure A3 
      
     medb |> filter(model=="ses_changes1" & order<=4) |> 
       ggplot(aes(reorder(factor(feature),-order), ymin=min, ymax=max, dydx, 
                  shape = factor(p05), col=factor(orderfacets))) +
       geom_pointrange() + geom_hline(yintercept = 0, col="tomato", linetype=2) +
       facet_grid(. ~ reorder(destination, orderfacets), scales = "free_y")  + coord_flip() +
       guides(shape="none") + theme_light() + labs(x="", y="Marginal Effect",
                                                   subtitle="At Least One Indigenous Parent") + scale_color_grey() +
       guides(col="none") 
     
     ## Figure A4
     
     medb |> filter(model=="ses_changes2" & order<=4) |> 
       ggplot(aes(reorder(factor(feature),-order), ymin=min, ymax=max, dydx, 
                  shape = factor(p05), col=factor(orderfacets))) +
       geom_pointrange() + geom_hline(yintercept = 0, col="tomato", linetype=2) +
       facet_grid(. ~ reorder(destination, orderfacets), scales = "free_y")  + coord_flip() +
       guides(shape="none") + theme_light() + labs(x="", y="Marginal Effect",
                                                   subtitle="No Indigenous Parent") + scale_color_grey() +
       guides(col="none") 
     
     
    
     
        