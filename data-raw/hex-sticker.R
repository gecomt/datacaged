# Hex-stickers do pacote datacaged, gerados com {hexSticker}
# Uso: Rscript data-raw/hex-sticker.R   (na raiz do pacote)
# install.packages(c("hexSticker", "ggplot2", "showtext", "magick", "polyclip"))
#
# Fonte dos dados: microdados CAGEDMOV (Novo CAGED) do dataset
# alexsandroprado/caged, contagem de saldomovimentacao > 0 e < 0,
# sem as declaracoes fora do prazo (FOR) e sem as exclusoes (EXC).

library(hexSticker)
library(ggplot2)
library(showtext)

escolha <- "pessoas"        # "pessoas", "ondas", "fluxo", "mosaico" ou "gaiola"
saida   <- "man/figures"
grafica <- "data-raw/hex-sticker"      # arquivos para impressao, fora do pacote
dir.create(saida, recursive = TRUE, showWarnings = FALSE)
dir.create(grafica, recursive = TRUE, showWarnings = FALSE)

font_add_google("Barlow Semi Condensed", "marca", regular.wt = 700, bold.wt = 800)
showtext_auto()

cor <- list(fundo = "#0B2239", nome = "#FFFFFF",
            admissao = "#FFCB2E", desligamento = "#2BB5A0")

# O subplot ocupa o hexagono inteiro: as coordenadas do desenho passam a ser
# as mesmas do hexSticker (centro em 1, 1; altura 2; largura sqrt(3)).
tela <- function(p) {
  p + coord_fixed(xlim = 1 + c(-1, 1) * sqrt(3) / 2, ylim = c(0, 2), expand = FALSE) +
    theme_void() + theme_transparent() + theme(legend.position = "none")
}

# Nome em duas cores: "data" termina em x e "CAGED" comeca em x.
montar <- function(p, x, y, tamanho, fundo = cor$fundo, moldura = cor$admissao,
                   cor_data = cor$admissao) {
  sticker(tela(p), package = "", s_x = 1, s_y = 1, s_width = sqrt(3), s_height = 2,
          h_fill = fundo, h_color = moldura, h_size = 1.4,
          filename = tempfile(fileext = ".png")) +
    geom_pkgname("data", x - .006, y, color = cor_data, family = "marca",
                 size = tamanho, hjust = 1) +
    geom_pkgname("CAGED", x + .006, y, color = cor$nome, family = "marca",
                 fontface = "bold", size = tamanho, hjust = 0)
}

# 1. Pessoas: cada barra e um trabalhador ---------------------------------------
# Acima do nome, admissoes; abaixo, desligamentos (refletidos), na mesma escala.
# Seis figuras = seis bimestres de 2020. A altura total e a cor seguem o valor.
# Bandeira em tons suaves, de fora para dentro: moldura amarela, filete verde (o fundo
# que aparece em volta do hexagono azul) e nome em amarelo e branco. Os bonecos mantem a paleta propria.
pessoas <- function() {
  adm <- c(1384986, 1483832, 1347665, 617644, 716330, 910176,
           1061898, 1257362, 1406746, 1571402, 1552837, 1256247)
  des <- c(1292308, 1285464, 1579981, 1519961, 1069120, 933287,
           938601, 1019237, 1093182, 1182464, 1143889, 1338365)
  adm <- colSums(matrix(adm, 2)); des <- colSums(matrix(des, 2))
  largura <- 1.27; passo <- largura / 6; w <- passo * .43; r <- w * .74
  base <- .14; escala <- .475 / max(adm, des)
  meia <- seq(0, pi, length.out = 60); volta <- seq(0, 2 * pi, length.out = 200)

  matiz <- function(v, cores)
    colorRampPalette(cores)(100)[1 + round(99 * (v - min(v)) / diff(range(v)))]
  disco <- function(raio, cor_disco)
    geom_polygon(aes(x, y), data.frame(x = 1 + raio * cos(volta), y = 1 + raio * sin(volta)),
                 fill = cor_disco)
  figura <- function(i, valor, sinal, preenche) {
    x <- 1 - largura / 2 + passo * (i - .5)
    topo <- base + valor * escala              # alto da cabeca = valor do bimestre
    ombro <- topo - 2 * r - w * .28 - w
    list(geom_polygon(aes(x, y), data.frame(
           x = c(x + w * cos(meia), x - w, x + w),
           y = 1 + sinal * c(ombro + w * sin(meia), base, base)), fill = preenche),
         geom_polygon(aes(x, y), data.frame(
           x = x + r * cos(volta), y = 1 + sinal * (topo - r + r * sin(volta))), fill = preenche))
  }
  quente <- matiz(adm, c("#F0562F", "#FF9A2E", "#FFCB2E", "#FFE38A"))
  frio   <- matiz(des, c("#23A99C", "#5CCDB8", "#BDEFDD"))
  hexagono <- function(raio, cor_hexagono) {
    a <- pi / 180 * seq(30, 330, 60)
    geom_polygon(aes(x, y), data.frame(x = 1 + raio * cos(a), y = 1 + raio * sin(a)),
                 fill = cor_hexagono)
  }
  p <- ggplot() + hexagono(.955, "#0E2A57") + disco(.80, "#123264") + disco(.56, "#173A70")
  for (i in 1:6) p <- p + figura(i, adm[i], 1, quente[i]) + figura(i, des[i], -1, frio[i])
  montar(p, x = .875, y = 1, tamanho = 6.6,
         fundo = "#2A7B55", moldura = "#E3BC45", cor_data = "#F2CB4B")
}

# 2. Ondas: o fluxo de 2020 em camadas por regiao --------------------------------
# Acima do nome, admissoes; abaixo, desligamentos, na mesma escala, jan a dez/2020.
# Do nome para fora: Sudeste, Sul, Nordeste e Norte + Centro-Oeste.
# O sol ocupa o vale de abril de 2020.
ondas <- function() {
  adm <- cbind(
    c(718867, 757780, 731098, 328052, 358573, 454385, 519903, 621626, 688677, 790818, 802791, 660323),
    c(315593, 347037, 289673, 118454, 148208, 190061, 218980, 259579, 296589, 349827, 339444, 263375),
    c(165588, 171562, 157266, 73155, 88974, 110500, 144476, 187222, 220169, 213998, 208211, 166171),
    c(184930, 194384, 169620, 89617, 108869, 142194, 166910, 179016, 190185, 205206, 192556, 158319))
  des <- cbind(
    c(692591, 663038, 858893, 794645, 552647, 495984, 483553, 527189, 563365, 612118, 590468, 702222),
    c(261698, 279654, 323060, 331915, 232478, 191341, 195045, 218472, 236567, 257709, 247956, 286882),
    c(171842, 172844, 210523, 207697, 141883, 112572, 116367, 124120, 132904, 142719, 135071, 165787),
    c(166176, 160713, 187492, 175900, 133613, 125411, 133861, 138926, 149815, 159233, 159394, 173252))
  quente <- c("#E4502E", "#F47B2A", "#FFA62E", "#FFD35C")
  frio   <- c("#0F6C7B", "#1A928F", "#45BD9F", "#A3E0BF")
  escala <- .72 / 1.58e6
  ang    <- pi / 180 * seq(30, 330, 60)
  hexa   <- list(x = 1 + cos(ang), y = 1 + sin(ang))

  camadas <- function(m, sinal) {
    m <- t(apply(m, 1, cumsum))
    mes <- seq(1, 12, length.out = 400)
    x <- 1 + (sqrt(3) + .04) * ((mes - 1) / 11 - .5)
    base <- 1 + sinal * .135 + .022 * sin((x - 1) * pi / .87)
    do.call(rbind, lapply(4:1, function(k) {       # de fora para dentro
      y <- base + sinal * escala * splinefun(1:12, m[, k], method = "natural")(mes)
      p <- polyclip::polyclip(list(x = c(x, rev(x)), y = c(y, rev(base))), hexa, "intersection")
      do.call(rbind, lapply(seq_along(p), function(j)
        data.frame(x = p[[j]]$x, y = p[[j]]$y, k = k, g = paste(k, j))))
    }))
  }
  desenhar <- function(p, d, cores) {
    for (k in 4:1) p <- p + geom_polygon(aes(x, y, group = g), d[d$k == k, ],
                                         fill = cores[k], colour = cor$fundo, linewidth = .5)
    p
  }
  volta <- seq(0, 2 * pi, length.out = 120)
  sol <- data.frame(x = .655 + .092 * cos(volta), y = 1.575 + .092 * sin(volta))
  p <- ggplot() + geom_polygon(aes(x, y), sol, fill = "#FFF3CF")
  p <- desenhar(p, camadas(adm, 1), quente)
  p <- desenhar(p, camadas(des, -1), frio)
  montar(p, x = .875, y = 1, tamanho = 6.85)
}

# 3. Fluxo: admissoes (acima) e desligamentos (abaixo), jan a dez de 2020 ------
fluxo <- function() {
  m <- data.frame(
    admissoes = c(1384986, 1483832, 1347665, 617644, 716330, 910176, 1061898, 1257362, 1406746, 1571402, 1552837, 1256247),
    desligamentos = c(1292308, 1285464, 1579981, 1519961, 1069120, 933287, 938601, 1019237, 1093182, 1182464, 1143889, 1338365)
  )
  largura <- 1.30; passo <- largura / 12; meia <- passo * .37
  escala <- .44 / max(m)                       # mesma escala nos dois sentidos
  m$x <- 1 - largura / 2 + passo * (seq_len(12) - .5)
  p <- ggplot(m) +
    geom_rect(aes(xmin = x - meia, xmax = x + meia,
                  ymin = 1.14, ymax = 1.14 + admissoes * escala), fill = cor$admissao) +
    geom_rect(aes(xmin = x - meia, xmax = x + meia,
                  ymin = 0.86 - desligamentos * escala, ymax = 0.86), fill = cor$desligamento)
  montar(p, x = .875, y = 1, tamanho = 6.85)
}

# 4. Mosaico: uma celula por UF; cor = admissoes por 100 desligamentos em 2025 --
mosaico <- function() {
  uf <- read.table(header = TRUE, text = "
  uf linha coluna excedente
  14 0   2  3.47
  16 0   4 13.88
  13 1 1.5  6.91
  15 1 2.5  6.90
  21 1 3.5 10.99
  23 1 4.5  7.90
  24 1 5.5  6.77
  12 2   1  7.76
  11 2   2  5.83
  17 2   3  5.33
  22 2   4 14.27
  25 2   5 11.97
  26 2   6 10.88
  51 3 2.5  4.96
  52 3 3.5  4.89
  29 3 4.5  9.67
  28 3 5.5 10.36
  27 3 6.5  6.61
  50 4   3  5.04
  53 4   4 11.99
  31 4   5  2.89
  32 4   6  2.53
  35 5 3.5  3.95
  33 5 4.5  6.46
  41 6   3  4.15
  42 7 3.5  3.52
  43 8   3  3.06")
  k <- .147; raio <- k / sqrt(3) * .90; ang <- pi / 180 * seq(30, 330, 60)
  h <- do.call(rbind, lapply(seq_len(nrow(uf)), function(i) data.frame(
    uf = uf$uf[i], excedente = uf$excedente[i],
    x = 1 + (uf$coluna[i] - 3.75) * k + raio * cos(ang),
    y = 1.235 - uf$linha[i] * k * sqrt(3) / 2 + raio * sin(ang))))
  p <- ggplot(h, aes(x, y, group = uf, fill = excedente)) + geom_polygon() +
    scale_fill_gradientn(colours = c("#17706F", "#2BB5A0", "#A8D65C", "#FFCB2E"))
  montar(p, x = .867, y = 1.44, tamanho = 6.9)
}

# 5. Gaiola: "caged" em ingles; os dados saem da gaiola ------------------------
gaiola <- function() {
  cx <- .84; r <- .36; base <- .78; ombro <- 1.16
  a <- seq(0, pi, length.out = 80)
  domo <- data.frame(x = cx + r * cos(a), y = ombro + r * sin(a))
  xs <- cx + r * c(-1, -.5, 0)
  grade <- data.frame(x = xs, y0 = base, y1 = ombro + sqrt(pmax(0, r^2 - (xs - cx)^2)))
  bits <- data.frame(x = c(1.00, 1.10, 1.25, 1.31, 1.44, 1.50),
                     y = c(.90, 1.04, .99, 1.18, 1.13, 1.32),
                     s = c(.035, .042, .05, .058, .065, .075))
  p <- ggplot() +
    geom_segment(data = grade, aes(x = x, xend = x, y = y0, yend = y1),
                 colour = cor$nome, linewidth = 1.5, lineend = "round") +
    geom_path(data = domo, aes(x, y), colour = cor$nome, linewidth = 1.5, lineend = "round") +
    annotate("segment", x = cx - r - .05, xend = cx + r + .05, y = base, yend = base,
             colour = cor$nome, linewidth = 2.2, lineend = "round") +
    annotate("point", x = cx, y = ombro + r + .05, shape = 21, size = 2.6,
             stroke = 1.1, colour = cor$nome) +
    geom_rect(data = bits, aes(xmin = x - s, xmax = x + s, ymin = y - s, ymax = y + s,
                               fill = factor(seq_along(x) %% 2))) +
    scale_fill_manual(values = c(cor$admissao, cor$desligamento))
  montar(p, x = .867, y = .55, tamanho = 6.9)
}

# Saidas ------------------------------------------------------------------------
s <- switch(escolha, pessoas = pessoas(), ondas = ondas(), fluxo = fluxo(), mosaico = mosaico(), gaiola = gaiola())


# Hexagono com 2" de altura (1,732" de largura), encostado nas bordas da imagem.
# "sangria" acrescenta cor alem da linha de corte (em polegadas).
impressao <- function(s, sangria = 0, corte = 1.04, largura = sqrt(3)) {
  pol   <- corte                              # 1 polegada = "corte" unidades do desenho
  raio  <- corte + sangria * pol * 2 / sqrt(3)
  ang   <- pi / 180 * seq(30, 330, 60)
  fundo <- data.frame(x = 1 + raio * cos(ang), y = 1 + raio * sin(ang))
  fator <- (25.4 / corte) / 23.98           # 23,98 mm por unidade no sticker()
  camadas <- lapply(s$layers, function(l) {
    n <- ggproto(NULL, l)                     # copia: nao altera o sticker original
    par <- l$aes_params
    for (a in intersect(c("size", "linewidth"), names(par))) par[[a]] <- par[[a]] * fator
    n$aes_params <- par
    n
  })
  larg <- largura + 2 * sangria; alt <- 2 + 2 * sangria * 2 / sqrt(3)
  if (sangria > 0) {                          # PDF usa pontos inteiros (1/72")
    larg <- ceiling(larg * 72) / 72; alt <- ceiling(alt * 72) / 72
  }
  g <- ggplot() + geom_polygon(aes(x, y), fundo, fill = s$layers[[3]]$aes_params$colour)   # cor da moldura
  g$layers <- c(g$layers, camadas)
  g <- g + theme_void() + theme_transparent() + theme(plot.margin = margin(0, 0, 0, 0)) +
    coord_fixed(xlim = 1 + c(-1, 1) * larg / 2 * pol,
                ylim = 1 + c(-1, 1) * alt / 2 * pol, expand = FALSE)
  list(g = g, larg = larg, alt = alt)
}

# Padrao tidyverse (rstudio/hex-stickers): PNG de 2521 x 2911 sem margem
dpi <- 2911 / 2
showtext_opts(dpi = dpi)                      # deve ser igual ao dpi do arquivo
a <- impressao(s)
png_grande <- file.path(saida, "datacaged.png")
ggsave(png_grande, a$g, width = a$larg, height = a$alt, dpi = dpi, bg = "transparent")
img <- magick::image_resize(magick::image_read(png_grande), "2521x2911!")
magick::image_write(img, png_grande, density = "1455")
ggsave(file.path(saida, "datacaged.svg"), a$g, device = grDevices::svg,
       width = a$larg, height = a$alt, bg = "transparent")
# svg() arredonda a pagina para pontos inteiros (124 x 144); ajusta a janela ao hexagono
svg_arq <- file.path(saida, "datacaged.svg")
x <- readLines(svg_arq)
x <- sub('width="124" height="144" viewBox="0 0 124 144"',
         'width="2521" height="2911" viewBox="0 0.4085 124 143.183"', x, fixed = TRUE)
writeLines(x, svg_arq)

# logo.png: 240 x 277, como nos pacotes do tidyverse
magick::image_write(magick::image_resize(img, "240x277!", filter = "Lanczos"),
                    file.path(saida, "logo.png"))

# Impressao: corte.png tem 1,74" x 2" sem sangria; sangria.pdf tem 1/8" de sangria
showtext_opts(dpi = 600)
a <- impressao(s, largura = 1.74)
ggsave(file.path(grafica, "datacaged-corte.png"), a$g, width = a$larg, height = a$alt,
       dpi = 600, bg = "transparent")
a <- impressao(s, sangria = 1 / 8)
ggsave(file.path(grafica, "datacaged-sangria.pdf"), a$g, device = grDevices::cairo_pdf,
       width = a$larg, height = a$alt, bg = "transparent")
