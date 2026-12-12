library(tidyverse)
library(ggrepel)

#Party funding views: YouGov "Government Programs," Jan. 5-9, 2023, Q11
#  Decrease = "given less funding" + "eliminated entirely"; Increase = "given more funding"
#  d3nkl3psvxxpe9.cloudfront.net/documents/Government_Programs_joined.pdf
#Recipient race: U.S. Census Bureau, "Who Is Receiving Social Safety Net Benefits?" (2023)
#  census.gov/library/visualizations/interactive/social-safety-net-benefits.html
Program_Party_Support <- read.csv("/Users/edwardblaha/DataWrangling/Final/FinalProject/Programs_Party_Support - Sheet1.csv")
Program_Party_Support


#Mean partisan gap vs. share of recipients who are Black
#Mean_Diff = average of the decrease gap (Rep - Dem) and the increase gap (Dem - Rep)
GapBlackPlot <- ggplot(Program_Party_Support, aes(x = Black_Pct, y = Mean_Diff)) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE, color = "gray60", linetype = "dashed") +
  geom_point(size = 5, color = "#6A3D9A") +
  geom_text_repel(aes(label = Program), size = 5, point.padding = 0.4) +
  scale_x_continuous(limits = c(0, 35), labels = function(x) paste0(x, "%")) +
  scale_y_continuous(limits = c(0, 30)) +
  labs(title = "Parties Split More on Programs with More Black Recipients",
       subtitle = "Average of the partisan gaps on wanting more and wanting less funding",
       x = "Recipients who are Black",
       y = "Mean partisan gap (points)",
       caption = "Dashed line is a linear fit (r = 0.90, p = .006).\nSource: YouGov, Jan. 2023; U.S. Census Bureau, 2023") +
  theme_minimal(base_size = 16) +
  theme(plot.title = element_text(hjust = 0.5, size = 20, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5, color = "gray30"),
        plot.title.position = "plot",
        panel.grid.minor = element_blank())
GapBlackPlot
ggsave("/Users/edwardblaha/DataWrangling/Final/Graph10_GapVsPctBlack.png", GapBlackPlot, width = 11, height = 7, bg = "white")


#Significance test
#Across the seven programs: does the mean gap rise with the share of Black recipients?
cor.test(Program_Party_Support$Black_Pct, Program_Party_Support$Mean_Diff)

#The mean partisan gap rises with the Black share of recipients: r = 0.90 (t = 4.57, df = 5, p = .006)
#Smallest gaps: Social Security (6) and Medicare (8.5), about 12% Black recipients
#Largest gaps: SNAP (23, 29% Black recipients), unemployment (20.5, 20%) and TANF (20, 30%)
#Only seven programs, so the correlation rests on few points
