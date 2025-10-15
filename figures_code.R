library(ggplot2)
library(data.table)
library(tidyverse)
library(maps)

region_map <- fread('region_country_mapping.csv')

pjnz_list <- list.files('C:/Users/mwalters/Imperial College London/HIV Inference Group - WP - Documents/Data/Spectrum files/2025 final shared/', full.names = T, recursive = T)
pjnz_list <- setdiff(pjnz_list,
                    c('C:/Users/mwalters/Imperial College London/HIV Inference Group - WP - Documents/Data/Spectrum files/2025 final shared/ESA/Malawi_280525_FINAL_pop1.xlsx',
                      'C:/Users/mwalters/Imperial College London/HIV Inference Group - WP - Documents/Data/Spectrum files/2025 final shared/raw-download-archive_UNAIDS-OneDrive_2025-07-05.zip',
                      'C:/Users/mwalters/Imperial College London/HIV Inference Group - WP - Documents/Data/Spectrum files/2025 final shared/ESA/Zambia_National_FINAL_21May2025_pop1.xlsx',
                      pjnz_list[grepl('.xlsx', pjnz_list)],
                      pjnz_list[grepl('.XLSX', pjnz_list)]))
not_shared <- list.files('C:/Users/mwalters/Imperial College London/HIV Inference Group - WP - Documents/Data/Spectrum files/2025 final restricted/', full.names = T, recursive = T)
not_shared <- setdiff(not_shared,
                      c(not_shared[grepl('.zip', not_shared)],
                        not_shared[grepl('.xlsx', not_shared)],
                        not_shared[grepl('.XLSX', not_shared)]))
pjnz_list <- c(pjnz_list, not_shared)
# pjnz_list <- c(pjnz_list[grepl('/WCA/', pjnz_list)],
#                pjnz_list[grepl('/ESA/', pjnz_list)])

extract_needed <- function(pjnz){
  dp <- eppasm::read_dp(pjnz)
  pmtct_need <- SpectrumUtils::dp.output.pmtct.need(dp, direction = 'long') %>% data.table()
  pmtct_received <- SpectrumUtils::dp.output.pmtct(dp, direction = 'long') %>% data.table()
  paed_infections <- SpectrumUtils::dp.output.incident.hiv(dp, direction = 'long') %>% data.table()
  paed_infections <- paed_infections[Sex == 'Male+Female' & Age < 15,.(Value = sum(Value)), by = c('Year')]
  paed_prev <- SpectrumUtils::dp.output.hivpop(dp, direction = 'long') %>% data.table()
  paed_prev <- paed_prev[Age < 15,.(Value = sum(Value)), by = c('Year')]
  paed_trt <- SpectrumUtils::dp.output.artpop(dp, direction = 'long') %>% data.table()
  paed_trt <- paed_trt[Sex == 'Male+Female' & Age < 15,.(Value = sum(Value)), by = c('Year')]
  paed_deaths.art <- SpectrumUtils::dp.output.deaths.art(dp, direction = 'long') %>% data.table()
  paed_deaths.hiv <- SpectrumUtils::dp.output.deaths.hiv(dp, direction = 'long') %>% data.table()
  paed_deaths.hiv[,Sex := 'Male+Female']
  paed_deaths <- rbind(paed_deaths.art, paed_deaths.hiv)
  paed_deaths[,Age := as.integer(Age)]
  paed_deaths <- paed_deaths[Sex == 'Male+Female' & Age < 15,.(Value = sum(Value)), by = c('Year')]
  paed_pop <- SpectrumUtils::dp.output.bigpop(dp, direction = 'long') %>% data.table()
  paed_pop <- paed_pop[Age < 15,.(Value = sum(Value)), by = c('Year')]
  births <- SpectrumUtils::dp.output.births(dp, direction = 'long') %>% data.table()
  inf <- SpectrumUtils::dp.output.incident.hiv(dp, direction = 'long') %>% filter(Sex == 'Female' & Age %in% 15:49) %>% data.table()
  inf <- inf[,.(Value = sum(Value)), by = c('Year')]
  women1549_pop <- SpectrumUtils::dp.output.bigpop(dp, direction = 'long') %>% data.table()
  women1549_pop <- women1549_pop[Age %in% 15:49 & Sex == 'Female',.(Value = sum(Value)), by = c('Year')]
  women1549_hiv <- SpectrumUtils::dp.output.hivpop(dp, direction = 'long') %>% filter(Sex == 'Female' & Age %in% 15:49) %>% data.table()
  women1549_hiv <- women1549_hiv[,.(Value = sum(Value)), by = c('Year')]
  women1549_pop <- merge(women1549_pop, women1549_hiv, by = 'Year')
  women1549_pop <-   women1549_pop[,.(Year, Value = Value.x - Value.y)]
  #inc_rate <- merge(inf, women1549_pop, by = 'Year')
 # inc_rate <- inc_rate[,.(Year, Value = Value.x / Value.y)]


  public <- ifelse(grepl('Non public', pjnz), 'private', 'public')

  dt <- rbind(pmtct_need[,var := 'pmtct_need'],
              pmtct_received[,var := 'on_pmtct'],
              paed_infections[,var := 'paed_inf'],
              paed_prev[,var := 'paed_clhiv'],
              paed_trt[,var := 'paed_onart'],
              paed_deaths[,var := 'paed_deaths'],
              paed_pop[,var := 'paed_pop'],
              births[,var := 'total_births'],
              inf[,var := 'mat_inf'],
              women1549_pop[,var := 'women1549_pop'])
  dt[,country := eppasm::read_country(pjnz)]
  dt[,privacy := public]
  print(eppasm::read_country(pjnz))
  return(dt)
}

dt <- rbindlist(lapply(pjnz_list, extract_needed), fill = T)
save = copy(dt)
dt <- unique(dt[,Value := sum(Value), by = c('Year', 'country', 'var')])
dt[is.na(country), country := 'Tuvalu']
dt[country == "Lao People's Democratic Republic", country := 'Laos']
dt[country == "Libyan Arab Jamahiriya" , country := 'Libya']
dt[country == "Republic of Moldova"     , country := 'Moldova']
dt[country == "Syrian Arab Republic"   , country := 'Syria']
dt[country == 'TFYR Macedonia', country := 'North Macedonia']
dt[country == "United Republic of Tanzania" , country := 'Tanzania']
dt[country == "S\xe3o Tom\xe9 and Pr\xedncipe", country := 'Sao Tome and Principe']
dt[country == "Côte d'Ivoire", country := 'Ivory Coast']
dt[country == 'Democratic Republic of the Congo', country := 'Republic of Congo']

dt <- merge(dt, region_map, by.x = 'country', by.y = 'E_Count', all.x = T)
dt[country == 'Saint Kitts and Nevis', Region := 'Latin America and the Caribbean']
dt[country == 'Dominica', Region := 'Latin America and the Caribbean']
save <- copy(dt)
dt <- dt[,.(value = sum(Value)), by  = c('Year', 'var', 'Region')]
dt <- dt[Year %in% 1990:2024]

ggplot(dt, aes(Year, value, color = Region)) + geom_line() + facet_wrap(~var, scales = 'free')

pmtct_cov <- dt[var %in% c('on_pmtct', 'pmtct_need')]
pmtct_cov <- dcast(pmtct_cov, Year + Region ~ var, value.var = 'value')
pmtct_cov[,pmtct_cov := on_pmtct / pmtct_need]
pmtct_cov <- data.table::data.table(reshape2::melt(pmtct_cov, id.vars = c('Year', 'Region')))
setnames(pmtct_cov, 'variable', 'var')

art_cov <- dt[var %in% c('paed_onart', 'paed_clhiv')]
art_cov <- dcast(art_cov, Year + Region ~ var, value.var = 'value')
art_cov[,art_cov := paed_onart / paed_clhiv]
art_cov <- data.table::data.table(reshape2::melt(art_cov, id.vars = c('Year', 'Region')))
setnames(art_cov, 'variable', 'var')

dt <- rbind(dt,
            pmtct_cov[var == 'pmtct_cov',],
            art_cov[var == 'art_cov',])
dt <- dt[var %in% c('pmtct_cov', 'art_cov', 'pmtct_need', 'paed_inf', 'paed_clhiv', 'paed_deaths')]
name_map <- data.table(var = c('pmtct_need', 'pmtct_cov', 'paed_inf', 'paed_clhiv', 'art_cov', 'paed_deaths'),
                       var.name = c('Pregnant women living with HIV (#)\n2024', 'ART coverage among pregnant women (%)\n2024',
                                    'New paediatric HIV infections (#)\n2024', 'Children living with HIV (#)\n2024', 'Paediatric ART coverage (%)\n2024',
                                    'Paediatric HIV-related deaths (#)\n2024'))
dt$var <- factor(dt$var, levels = c('pmtct_need', 'pmtct_cov', 'paed_inf', 'paed_clhiv', 'art_cov', 'paed_deaths'))
dt <- merge(dt, name_map)
dt$var.name <- factor(dt$var.name, levels = name_map$var.name)
dt$Region <- factor(dt$Region, levels = c("Eastern and southern Africa", "Western and central Africa",
                                          "Asia and the Pacific", "Latin America and the Caribbean" ,
                                          "Eastern Europe and central Asia" ,  "Middle East and North Africa" ,
                                          "Western and central Europe and North America"))


ggplot() + geom_bar(data = dt[Year == 2024], aes(Region, value), stat = 'identity') +
  facet_wrap(~var.name, scales = 'free')  + theme_bw(base_size = 14) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  scale_x_discrete(labels = function(x) str_wrap(x, width = 20))

pwlhiv <- ggplot() + geom_bar(data = dt[Year == 2024 & var == 'pmtct_need'],
                              aes(Region, value), stat = 'identity') +
  facet_wrap(~var.name, scales = 'free')  + theme_bw(base_size = 14) +
  theme(axis.text.x = element_blank(),
        axis.ticks.x = element_blank()) +
  scale_x_discrete(labels = function(x) str_wrap(x, width = 20)) +
  labs(x = NULL, y = NULL) +
  scale_y_continuous(labels = scales::comma)
pwlhiv

pmtct_cov <- ggplot() + geom_bar(data = dt[Year == 2024 & var == 'pmtct_cov'],
                              aes(Region, value * 100), stat = 'identity') +
  facet_wrap(~var.name, scales = 'free')  + theme_bw(base_size = 14) +
  theme(axis.text.x = element_blank(),
        axis.ticks.x = element_blank()) +
  scale_x_discrete(labels = function(x) str_wrap(x, width = 20)) +
  labs(x = NULL, y = NULL) +
  scale_y_continuous(labels = scales::comma)
pmtct_cov

paed_inf <- ggplot() + geom_bar(data = dt[Year == 2024 & var == "paed_inf" ],
                              aes(Region, value), stat = 'identity') +
  facet_wrap(~var.name, scales = 'free')  + theme_bw(base_size = 14) +
  theme(axis.text.x = element_blank(),
        axis.ticks.x = element_blank()) +
  scale_x_discrete(labels = function(x) str_wrap(x, width = 20)) +
  labs(x = NULL, y = NULL) +
  scale_y_continuous(labels = scales::comma)
paed_inf

paed_prev <- ggplot() + geom_bar(data = dt[Year == 2024 & var == "paed_clhiv" ],
                                aes(Region, value), stat = 'identity') +
  facet_wrap(~var.name, scales = 'free')  + theme_bw(base_size = 14) +
  theme(axis.text.x = element_blank(),
        axis.ticks.x = element_blank()) +
  scale_x_discrete(labels = function(x) str_wrap(x, width = 20)) +
  labs(x = NULL, y = NULL) +
  scale_y_continuous(labels = scales::comma)
paed_prev

art_cov <- ggplot() + geom_bar(data = dt[Year == 2024 & var == "art_cov" ],
                                 aes(Region, value * 100), stat = 'identity') +
  facet_wrap(~var.name, scales = 'free')  + theme_bw(base_size = 14) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  scale_x_discrete(labels = function(x) str_wrap(x, width = 20)) +
  labs(x = NULL, y = NULL) +
  scale_y_continuous(labels = scales::comma)
art_cov

paed_deaths <- ggplot() + geom_bar(data = dt[Year == 2024 & var == "paed_deaths"],
                               aes(Region, value), stat = 'identity') +
  facet_wrap(~var.name, scales = 'free')  + theme_bw(base_size = 14) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  scale_x_discrete(labels = function(x) str_wrap(x, width = 20)) +
  labs(x = NULL, y = NULL) +
  scale_y_continuous(labels = scales::comma)
paed_deaths

dt[var %in% c('art_cov', 'pmtct_cov'), value := value * 100]
axis_correct <- data.table(var.name = 'Paediatric ART coverage (%)\n2024', Region = 'Asia and the Pacific', value = 100)
axis_correct$var.name <- factor(axis_correct$var.name, levels = c('Pregnant women living with HIV (#)\n2024', 'ART coverage among pregnant women (%)\n2024',
                                                                  'New paediatric HIV infections (#)\n2024', 'Children living with HIV (#)\n2024', 'Paediatric ART coverage (%)\n2024',
                                                                  'Paediatric HIV-related deaths (#)\n2024'))
full_plot <- ggplot() + geom_bar(data = dt[Year == 2024],
                                 aes(Region, value), stat = 'identity', fill = '#156082') +
  facet_wrap(~var.name, scales = 'free_y', nrow = 3, ncol = 2)  + theme_bw(base_size = 11) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  scale_x_discrete(labels = function(x) str_wrap(x, width = 20)) +
  labs(x = NULL, y = NULL) +
  scale_y_continuous(labels = scales::comma) +
  geom_point(data = axis_correct,
             aes(Region, value), color = NA)
full_plot

png('./figures/burden_plots.png', width = 7.5, height = 9, units = 'in', res = 900)
full_plot
dev.off()



###################################
##EMTCT
####################################
evt <- fread('./evt.csv')
#evt[loc %in% c('Botswana', 'Namibia'), loc := paste0(loc, '*')]

library(ggrepel)
png('./figures/eliminated_hiv_vt.png', res = 900, width = 10, height = 6, units = 'in')
ggplot(evt, aes(as.character(year), prev)) + geom_text_repel(aes(label = loc), ylim = c(0, NA)) +
  geom_point() +
  labs(x = 'Validated the elimination of vertical HIV transmission',
       y = 'HIV prevalence (%)\nAdults 15-49 years old',
       caption = '*Certified as on the Path to Elimination') +
  scale_y_continuous(limits = c(0, NA)) +
  theme_bw(base_size = 14)
dev.off()


inf_public <- save[var == 'paed_inf' & Year == 2024 & Region %in% c('Western and central Africa', 'Eastern and southern Africa')]
select_country <- inf_public[order(Value, decreasing = T),][1:20,country]
prog <- save[Year == 2024 & var %in% c('paed_inf', 'pmtct_need', 'total_births', 'on_pmtct') & Region %in% c('Western and central Africa', 'Eastern and southern Africa')]
prog <- dcast(prog, Year + country + privacy + Region ~ var, value.var = 'Value')
prog[,mtct_rate := paed_inf / pmtct_need]
prog[,case_rate := 1e5 * paed_inf / total_births ]
gg <- ggplot(prog[privacy == 'public' & country != 'South Africa'], aes(mtct_rate * 100, case_rate, size = paed_inf)) + geom_point() +
  geom_hline(yintercept = 50) +
  annotate('text', x = 0.5 * 100, y = 80, label = 'Elimination', size = 3.5, fontface = 'bold', hjust = 1) +
  geom_hline(yintercept = 250) +
  annotate('text', x = 0.5 * 100, y = 280, label = 'Gold', color = '#FFC000', size = 3.5, fontface = 'bold', hjust = 1) +
  geom_hline(yintercept = 500) +
  annotate('text', x = 0.5 * 100, y = 530, label = 'Silver', color = '#BFBFBF', size = 3.5, fontface = 'bold', hjust = 1) +
  geom_hline(yintercept = 750) +
  annotate('text', x = 0.5 * 100, y = 780, label = 'Bronze', color = '#B89E47', size = 3.5, fontface = 'bold', hjust = 1) +
  geom_vline(xintercept = 0.02 * 100, lty = 2) +
  annotate('text', x = (0.02 * 100) -1, y = 1470, label = 'Non-breastfeeding populations', color = 'Black',
           size = 3.5, fontface = 'bold', hjust = 1, angle = 90) +
  geom_vline(xintercept = 0.05 * 100, lty = 2) +
  annotate('text', x = (0.05 * 100) - 1, y = 1470, label = 'Breastfeeding populations', color = 'Black', size = 3.5,
           fontface = 'bold', hjust = 1, angle = 90) +
  geom_text_repel(data = prog[country %in% evt$loc & pmtct_need > 50], aes(label = country), size = 3.5) +
  labs(x = 'Final vertical transmission rate (%)', y = 'HIV case rate / 100,000 births',
       size = 'Number of paediatric HIV infections in 2024') +
  theme_bw(base_size = 12) +
  scale_x_continuous(expand = c(0, 0), limits = c(0,52))+
  scale_y_continuous(expand = c(0, 0), limits = c(0,1500))+
  annotate("rect", xmin = 0, xmax = 5, ymin = 0, ymax = 50,
           alpha = 0.2, fill = "palegreen4") +
  annotate("rect", xmin = 0, xmax = 5, ymin = 50, ymax = 250,
           alpha = 0.2, fill = '#FFC000') +
  annotate("rect", xmin = 0, xmax = 5, ymin = 250, ymax = 500,
           alpha = 0.2, fill = '#BFBFBF') +
  annotate("rect", xmin = 0, xmax = 5, ymin = 500, ymax = 750,
           alpha = 0.2, fill = '#B89E47') +
  theme(legend.position = 'bottom',
        axis.line = element_line(colour = "black"),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_blank())
gg

png('./figures/prog_african_countries.png', res = 900, width = 8, height = 6, units = 'in')
gg
dev.off()
# annotate("rect", xmin = 0, xmax = 2, ymin = 0, ymax = 50,
#          alpha = 0.2, fill = "palegreen4") +
#   annotate("rect", xmin = 2, xmax = 5, ymin = 0, ymax = 50,
#            alpha = 0.2, fill = "palegreen1") +
#   annotate("rect", xmin = 0, xmax = 2, ymin = 50, ymax = 250,
#            alpha = 0.2, fill = '#FFC000') +
#   annotate("rect", xmin = 2, xmax = 5, ymin = 50, ymax = 250,
#            alpha = 0.2, fill = "khaki2") +
#   annotate("rect", xmin = 0, xmax = 2, ymin = 250, ymax = 500,
#            alpha = 0.2, fill = '#BFBFBF') +
#   annotate("rect", xmin = 2, xmax = 5, ymin = 250, ymax = 500,
#            alpha = 0.2, fill = "lightgrey") +
#   annotate("rect", xmin = 0, xmax = 2, ymin = 500, ymax = 750,
#            alpha = 0.2, fill = '#B89E47') +
#   annotate("rect", xmin = 2, xmax = 5, ymin = 500, ymax = 750,
#            alpha = 0.1, fill = '#B89E47') +
prog <- save[Year == 2024 & var %in% c('paed_inf', 'pmtct_need', 'total_births', 'on_pmtct', 'mat_inf', 'women1549_pop') & Region %in% c('Western and central Africa', 'Eastern and southern Africa')]
prog <- dcast(prog, Year + country + privacy + Region ~ var, value.var = 'Value')
prog[,mtct_rate := paed_inf / pmtct_need]
prog[,case_rate := 1e5 * paed_inf / total_births ]
prog[,pmtct_cov := on_pmtct / pmtct_need]
prog[pmtct_cov >1, pmtct_cov := 1]
prog[,mat_inc_rate := mat_inf / women1549_pop]
gg <- ggplot(prog[privacy == 'public' & country != 'South Africa'], aes(mtct_rate * 100, case_rate, size = paed_inf, col = pmtct_cov*100)) + geom_point() +
  geom_hline(yintercept = 50) +
  annotate('text', x = 0.5 * 100, y = 80, label = 'Elimination', size = 3.5, fontface = 'bold', hjust = 1) +
  geom_hline(yintercept = 250) +
  annotate('text', x = 0.5 * 100, y = 280, label = 'Gold', color = '#FFC000', size = 3.5, fontface = 'bold', hjust = 1) +
  geom_hline(yintercept = 500) +
  annotate('text', x = 0.5 * 100, y = 530, label = 'Silver', color = '#BFBFBF', size = 3.5, fontface = 'bold', hjust = 1) +
  geom_hline(yintercept = 750) +
  annotate('text', x = 0.5 * 100, y = 780, label = 'Bronze', color = '#B89E47', size = 3.5, fontface = 'bold', hjust = 1) +
  geom_vline(xintercept = 0.02 * 100, lty = 2) +
  annotate('text', x = (0.02 * 100) -1, y = 1470, label = 'Non-breastfeeding populations', color = 'Black',
           size = 3.5, fontface = 'bold', hjust = 1, angle = 90) +
  geom_vline(xintercept = 0.05 * 100, lty = 2) +
  annotate('text', x = (0.05 * 100) - 1, y = 1470, label = 'Breastfeeding populations', color = 'Black', size = 3.5,
           fontface = 'bold', hjust = 1, angle = 90) +
  geom_text_repel(data = prog[country %in% evt$loc & pmtct_need > 50], aes(label = country), size = 3.5, col = 'black') +
  labs(x = 'Final vertical transmission rate (%)', y = 'HIV case rate / 100,000 births',
       size = 'Number of paediatric HIV infections in 2024') +
  theme_bw(base_size = 12) +
  scale_x_continuous(expand = c(0, 0), limits = c(0,52))+
  scale_y_continuous(expand = c(0, 0), limits = c(0,1500))+
  annotate("rect", xmin = 0, xmax = 5, ymin = 0, ymax = 50,
           alpha = 0.2, fill = "palegreen4") +
  annotate("rect", xmin = 0, xmax = 5, ymin = 50, ymax = 250,
           alpha = 0.2, fill = '#FFC000') +
  annotate("rect", xmin = 0, xmax = 5, ymin = 250, ymax = 500,
           alpha = 0.2, fill = '#BFBFBF') +
  annotate("rect", xmin = 0, xmax = 5, ymin = 500, ymax = 750,
           alpha = 0.2, fill = '#B89E47') +
  theme(legend.position = 'bottom',legend.box="vertical", legend.margin=margin(),
        axis.line = element_line(colour = "black"),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_blank()) +
  scale_color_gradientn(colors = c("#eff3ff", "#bdd7e7", "#6baed6",
                                  "#3182bd", "#08519c"),
                       limits = c(0, 100),
                       name = "PVT coverage (%)")
gg
png('C:/Users/mwalters/Downloads/pvt_coverage.png', res = 900, width = 9, height = 6, units = 'in')
gg
dev.off()

gg <- ggplot(prog[privacy == 'public' & country != 'South Africa'], aes(mtct_rate * 100, case_rate, size = paed_inf, col = mat_inc_rate*100)) + geom_point() +
  geom_hline(yintercept = 50) +
  annotate('text', x = 0.5 * 100, y = 80, label = 'Elimination', size = 3.5, fontface = 'bold', hjust = 1) +
  geom_hline(yintercept = 250) +
  annotate('text', x = 0.5 * 100, y = 280, label = 'Gold', color = '#FFC000', size = 3.5, fontface = 'bold', hjust = 1) +
  geom_hline(yintercept = 500) +
  annotate('text', x = 0.5 * 100, y = 530, label = 'Silver', color = '#BFBFBF', size = 3.5, fontface = 'bold', hjust = 1) +
  geom_hline(yintercept = 750) +
  annotate('text', x = 0.5 * 100, y = 780, label = 'Bronze', color = '#B89E47', size = 3.5, fontface = 'bold', hjust = 1) +
  geom_vline(xintercept = 0.02 * 100, lty = 2) +
  annotate('text', x = (0.02 * 100) -1, y = 1470, label = 'Non-breastfeeding populations', color = 'Black',
           size = 3.5, fontface = 'bold', hjust = 1, angle = 90) +
  geom_vline(xintercept = 0.05 * 100, lty = 2) +
  annotate('text', x = (0.05 * 100) - 1, y = 1470, label = 'Breastfeeding populations', color = 'Black', size = 3.5,
           fontface = 'bold', hjust = 1, angle = 90) +
  geom_text_repel(data = prog[country %in% evt$loc & pmtct_need > 50], aes(label = country), size = 3.5, col = 'black') +
  labs(x = 'Final vertical transmission rate (%)', y = 'HIV case rate / 100,000 births',
       size = 'Number of paediatric HIV infections in 2024') +
  theme_bw(base_size = 12) +
  scale_x_continuous(expand = c(0, 0), limits = c(0,52))+
  scale_y_continuous(expand = c(0, 0), limits = c(0,1500))+
  annotate("rect", xmin = 0, xmax = 5, ymin = 0, ymax = 50,
           alpha = 0.2, fill = "palegreen4") +
  annotate("rect", xmin = 0, xmax = 5, ymin = 50, ymax = 250,
           alpha = 0.2, fill = '#FFC000') +
  annotate("rect", xmin = 0, xmax = 5, ymin = 250, ymax = 500,
           alpha = 0.2, fill = '#BFBFBF') +
  annotate("rect", xmin = 0, xmax = 5, ymin = 500, ymax = 750,
           alpha = 0.2, fill = '#B89E47') +
  theme(legend.position = 'bottom',legend.box="vertical", legend.margin=margin(),
        axis.line = element_line(colour = "black"),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_blank()) +
  scale_color_gradientn(colors = c("#3182bd", "#9ecae1", "white",
                                  "#fc9272", "#d6604d"),
                       values = scales::rescale(c(0, 0.5, 0.73, 0.85, 1)),
                       limits = c(0, 1),
                       name = "HIV incidence rate among women 15-49y (%)")
gg

png('C:/Users/mwalters/Downloads/mat_inc.png', res = 900, width = 8, height = 6, units = 'in')
gg
dev.off()


pvt_dropout <- fread('C:/Users/mwalters/Downloads/pvt_dropout.csv')
pvt_dropout <- pvt_dropout[,.(value = sum(value)), by = c('year', 'loc')]
setnames(pvt_dropout, c('year', 'loc'), c('Year', 'country'))

prog <- save[Year == 2024 & var %in% c('paed_inf', 'pmtct_need', 'total_births', 'on_pmtct', 'mat_inf', 'women1549_pop') & Region %in% c('Western and central Africa', 'Eastern and southern Africa')]
prog <- dcast(prog, Year + country + privacy + Region ~ var, value.var = 'Value')
prog <- merge(prog, pvt_dropout, by = c('Year', 'country'))
prog[,mtct_rate := paed_inf / pmtct_need]
prog[,case_rate := 1e5 * paed_inf / total_births ]
prog[,pmtct_cov := on_pmtct / pmtct_need]
prog[pmtct_cov >1, pmtct_cov := 1]
prog[,mat_inc_rate := mat_inf / women1549_pop]
prog[,pvt_retained := 1 - value / on_pmtct]
gg <- ggplot(prog[privacy == 'public' & country != 'South Africa'], aes(mtct_rate * 100, case_rate, size = paed_inf, col = pmtct_cov*100)) + geom_point() +
  geom_hline(yintercept = 50) +
  annotate('text', x = 0.5 * 100, y = 80, label = 'Elimination', size = 3.5, fontface = 'bold', hjust = 1) +
  geom_hline(yintercept = 250) +
  annotate('text', x = 0.5 * 100, y = 280, label = 'Gold', color = '#FFC000', size = 3.5, fontface = 'bold', hjust = 1) +
  geom_hline(yintercept = 500) +
  annotate('text', x = 0.5 * 100, y = 530, label = 'Silver', color = '#BFBFBF', size = 3.5, fontface = 'bold', hjust = 1) +
  geom_hline(yintercept = 750) +
  annotate('text', x = 0.5 * 100, y = 780, label = 'Bronze', color = '#B89E47', size = 3.5, fontface = 'bold', hjust = 1) +
  geom_vline(xintercept = 0.02 * 100, lty = 2) +
  annotate('text', x = (0.02 * 100) -1, y = 1470, label = 'Non-breastfeeding populations', color = 'Black',
           size = 3.5, fontface = 'bold', hjust = 1, angle = 90) +
  geom_vline(xintercept = 0.05 * 100, lty = 2) +
  annotate('text', x = (0.05 * 100) - 1, y = 1470, label = 'Breastfeeding populations', color = 'Black', size = 3.5,
           fontface = 'bold', hjust = 1, angle = 90) +
  geom_text_repel(data = prog[country %in% evt$loc & pmtct_need > 50], aes(label = country), size = 3.5, col = 'black') +
  labs(x = 'Final vertical transmission rate (%)', y = 'HIV case rate / 100,000 births',
       size = 'Number of paediatric HIV infections in 2024') +
  theme_bw(base_size = 12) +
  scale_x_continuous(expand = c(0, 0), limits = c(0,52))+
  scale_y_continuous(expand = c(0, 0), limits = c(0,1500))+
  annotate("rect", xmin = 0, xmax = 5, ymin = 0, ymax = 50,
           alpha = 0.2, fill = "palegreen4") +
  annotate("rect", xmin = 0, xmax = 5, ymin = 50, ymax = 250,
           alpha = 0.2, fill = '#FFC000') +
  annotate("rect", xmin = 0, xmax = 5, ymin = 250, ymax = 500,
           alpha = 0.2, fill = '#BFBFBF') +
  annotate("rect", xmin = 0, xmax = 5, ymin = 500, ymax = 750,
           alpha = 0.2, fill = '#B89E47') +
  theme(legend.position = 'bottom',legend.box="vertical", legend.margin=margin(),
        axis.line = element_line(colour = "black"),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_blank()) +
  scale_color_gradientn(colors = c("#eff3ff", "#bdd7e7", "#6baed6",
                                   "#3182bd", "#08519c"),
                        limits = c(0, 100),
                        name = "PVT retained (%)")
gg
png('C:/Users/mwalters/Downloads/pvt_retained.png', res = 900, width = 8, height = 6, units = 'in')
gg
dev.off()

prog <- data.table(reshape2::melt(prog[,.(Year, country, paed_inf, mtct_rate, case_rate)], id.vars = c('Year', 'country', 'paed_inf')))
prog[variable == 'mtct_rate',met := 0.02]
prog[variable == 'mtct_rate',met1 := 0.05]
prog[variable == 'case_rate', met := 50]
prog[variable == 'case_rate', met1 := 250]
prog[variable == 'case_rate', met2 := 500]
prog[variable == 'case_rate', met3 := 750]
order <- unique(prog[order(paed_inf), country])
prog$country <- factor(prog$country, levels = order)

ggplot(prog, aes(country, value, size = paed_inf)) + geom_point() +
  facet_wrap(~variable, scales = 'free') +
  geom_hline(aes(yintercept = met)) +
  geom_hline(aes(yintercept = met1)) +
  geom_hline(aes(yintercept = met2)) +
  geom_hline(aes(yintercept = met3)) +
  theme_bw() +
  theme(axis.title.x=element_blank(),
        axis.text.x=element_blank(),
        axis.ticks.x=element_blank())




