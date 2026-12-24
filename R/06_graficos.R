# 06_graficos.R -- Figuras del informe (PDF vectorial)
suppressMessages(library(ggplot2))
az <- "#257de0"; na <- "#f47230"; aq <- "#00b894"; tx <- "#191919"; gr <- "#666666"
coma <- function(x) sub("\\.", ",", format(x, trim = TRUE))
th <- theme_minimal(base_size = 10, base_family = "Latin Modern Sans") + theme(panel.grid.minor = element_blank(),
  panel.grid.major.x = element_blank(), panel.grid.major = element_line(colour = "#e6e6e6", linewidth = .3),
  text = element_text(colour = tx), axis.text = element_text(colour = gr), axis.title = element_text(colour = gr, size = 9),
  strip.text = element_text(hjust = 0, face = "bold", size = 9), legend.position = "top", legend.justification = "left", legend.title = element_blank())
gg <- function(f, p, w = 6.3, h = 2.9) ggsave(paste0("informe/", f, ".pdf"), p, width = w, height = h, device = cairo_pdf)
m <- read.csv("datos/procesados/tcr_mensual.csv"); m$fecha <- as.Date(m$fecha)
mu <- exp(mean(log(m$itcrm)))
ev <- data.frame(f = as.Date(c("2002-01-01","2011-11-01","2015-12-01","2019-09-01","2023-12-01")),
  t = c("Fin de la\nconvertibilidad","Inicio\ndel cepo","Salida\ndel cepo","Vuelta de\ncontroles","Devaluación\ndic-23"))
gg("fig1_itcrm", ggplot(m, aes(fecha, itcrm)) +
  geom_vline(data = ev, aes(xintercept = f), colour = "#bdbdbd", linewidth = .3) +
  geom_hline(yintercept = mu, linetype = "dashed", colour = gr, linewidth = .4) + geom_line(colour = az, linewidth = .7) +
  geom_text(data = ev, aes(f, 228, label = t), hjust = 0, nudge_x = 60, size = 2.5, colour = gr, lineheight = .9, vjust = 1, family = "Latin Modern Sans") +
  annotate("text", x = as.Date("2004-01-01"), y = mu - 6, label = paste("Media geométrica:", coma(round(mu, 1))), hjust = 0, size = 2.6, colour = gr, family = "Latin Modern Sans") +
  scale_x_date(date_breaks = "4 years", date_labels = "%Y", expand = expansion(mult = c(.01, .06))) +
  scale_y_continuous(limits = c(55, 230), breaks = seq(60, 210, 30)) + labs(x = NULL, y = "Índice (17-dic-2015 = 100)") + th)

a <- read.csv("datos/procesados/anual_arg_usa.csv")
P <- c("TCR bilateral (log)", "Productividad, diferencial (log)", "Consumo público, dif. (p.p. PBI)")
l <- data.frame(anio = rep(a$anio, 3), v = c(a$q, a$dif, a$gob), s = factor(rep(P, each = nrow(a)), P))
gg("fig2_series", ggplot(na.omit(l), aes(anio, v)) + geom_line(colour = az, linewidth = .7) + geom_point(colour = az, size = 1) +
  facet_wrap(~s, scales = "free_y") + scale_x_continuous(breaks = seq(2005, 2025, 10)) + scale_y_continuous(labels = coma) + labs(x = NULL, y = NULL) + th, w = 6.6, h = 2.2)

f <- read.csv("resultados/cointegracion_ajuste.csv")
S <- c("Observado", "Solo productividad", "Productividad + consumo público")
l <- na.omit(data.frame(anio = rep(f$anio, 3), v = c(f$q, f$ajuste_1, f$ajuste_2), s = factor(rep(S, each = nrow(f)), S)))
gg("fig3_ajuste", ggplot(l, aes(anio, v, colour = s, linetype = s)) + geom_line(linewidth = .7) +
  scale_colour_manual(values = c(tx, na, az)) + scale_linetype_manual(values = c("solid", "22", "solid")) +
  scale_y_continuous(labels = coma) + labs(x = NULL, y = "log TCR bilateral") + th, h = 2.7)

p <- read.csv("resultados/estar_perfil.csv"); p$r <- 100 * (p$ssr / ave(p$ssr, p$d, FUN = min) - 1)
p$s <- factor(paste("d =", p$d))
gg("fig4_perfil", ggplot(p, aes(theta, r, colour = s)) + geom_line(linewidth = .7) + scale_x_log10(breaks = c(.001,.01,.1,1,10), labels = c("0,001","0,01","0,1","1","10")) +
  scale_colour_manual(values = c(az, na)) + scale_y_continuous(labels = coma) +
  labs(x = expression(theta ~ "(escala logarítmica)"), y = "SCR sobre su mínimo (%)") + th, h = 2.5)

b <- read.csv("resultados/madf_bootstrap.csv"); cv <- quantile(b$wald, c(.9, .95)); o <- b$observado[1]
gg("fig5_madf", ggplot(b, aes(wald)) + geom_histogram(binwidth = 1, boundary = 0, fill = "#84b9f3", colour = "white", linewidth = .3) +
  geom_vline(xintercept = cv, linetype = "dashed", colour = gr, linewidth = .4) + geom_vline(xintercept = o, colour = na, linewidth = .9) +
  annotate("text", x = cv[1] - .3, y = 440, label = "Crítico 10%", hjust = 1, size = 2.6, colour = gr, family = "Latin Modern Sans") +
  annotate("text", x = cv[2] + .3, y = 440, label = "Crítico 5%", hjust = 0, size = 2.6, colour = gr, family = "Latin Modern Sans") +
  annotate("text", x = cv[2] + .3, y = 320, label = paste("Observado (naranja):", coma(round(o, 2))), hjust = 0, size = 2.8, family = "Latin Modern Sans") +
  labs(x = "Estadístico de Wald bajo H0", y = "Réplicas") + coord_cartesian(xlim = c(0, 40)) + th, h = 2.5)

t <- read.csv("resultados/desvios.csv")
A <- c("Promedio 2024", "Promedio 2025"); Y <- rev(c("1997","2002","2004","2010","2016"))
d <- data.frame(y = factor(rep(t$desde, 2), Y), v = c(t$y2024, t$y2025), s = rep(A, each = 5))
fmi <- data.frame(s = A, lo = c(6, 9.6), hi = c(18, 22.2))
gg("fig6_fmi", ggplot(d) + geom_rect(data = fmi, aes(xmin = lo, xmax = hi, ymin = -Inf, ymax = Inf), fill = "#cce3fd", alpha = .6) +
  geom_point(aes(v, y), colour = az, size = 2.6) + geom_text(aes(v, y, label = coma(round(v, 1))), nudge_x = 1.1, hjust = 0, size = 2.6, colour = tx, family = "Latin Modern Sans") +
  geom_text(data = fmi, aes((lo + hi) / 2, 5.65, label = "Rango FMI"), size = 2.6, colour = gr, family = "Latin Modern Sans") +
  facet_wrap(~s) + scale_x_continuous(limits = c(0, 38), breaks = c(0, 10, 20, 30)) + scale_y_discrete(expand = expansion(add = c(.5, 1))) +
  labs(x = "Apreciación del peso respecto de su media (%)", y = "Media calculada desde") + th + theme(panel.grid.major.y = element_blank()), h = 2.6)
