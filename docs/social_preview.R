library(ggplot2)
out <- commandArgs(TRUE)[1]
p <- ggplot() + scale_x_continuous(limits=c(0,1), expand=c(0,0)) + scale_y_continuous(limits=c(0,1), expand=c(0,0)) + theme_void() +
  theme(plot.margin = margin(0,0,0,0), plot.background = element_rect(fill = "#0f1b2d", colour = NA)) +
  annotate("text", x=.05, y=.80, hjust=0, label="Does skewness and kurtosis help?", colour="white", size=14, fontface="bold") +
  annotate("text", x=.05, y=.66, hjust=0, label="MVSK vs mean-variance, out of sample", colour="#9fb3c8", size=10) +
  annotate("text", x=.05, y=.47, hjust=0, label="Answer: no.", colour="#ffb454", size=14, fontface="bold") +
  annotate("text", x=.05, y=.33, hjust=0, colour="white", size=7,
           label="100 random S&P 500 universes  ·  139,700 audited fits  ·  Holm-corrected  ·  placebo-tested") +
  annotate("text", x=.05, y=.22, hjust=0, colour="white", size=7,
           label="Deeper drawdowns in 9 of 9 cells  ·  structured estimator (v19) doesn't rescue it") +
  annotate("text", x=.05, y=.08, hjust=0, colour="#9fb3c8", size=6.5, label="github.com/tonykark1/mvsk-vs-mean-variance-oos")
ggsave(out, p, width = 12.8, height = 6.4, dpi = 100)
