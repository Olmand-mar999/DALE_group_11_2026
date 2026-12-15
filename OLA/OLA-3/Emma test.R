# =====================================================================
# OLA 3 – udskriv de tal, der skal bruges i rapporten (data til 2026K3)
# Kør først jeres eget script HELT igennem, og kør derefter den blok herunder,
# der hører til scriptet. Send hele outputtet fra konsollen.
# =====================================================================


# =====================================================================
# A. KØR EFTER OPGAVE 1-SCRIPTET (kombinationer, R², forudsigelser)
# =====================================================================
cat("\n===== OPGAVE 1 =====\n")
cat("Første og sidste kvartal med forbrug:", format(min(faelles$Kvartal)), format(max(faelles$Kvartal)),
    " Antal kvartaler:", nrow(faelles), "\n")
cat("Kvartaler der forudsiges:", nye_kv, "\n")

cat("\n-- Top 10 indikatorer (korrelation og R2) --\n")
print(head(rangeret, 10))

cat("\n-- Kendte indikatorer og top 5 --\n")
print(Kendte_indikatorer)

cat("\n-- Bedste indikator kun med mikrospørgsmål (mindst 2 spørgsmål) --\n")
mikro <- c("F2", "F3", "F9", "F10", "F12", "F13")
er_mikro <- sapply(strsplit(rownames(rangeret), "\\+"), function(v) all(v %in% mikro) && length(v) >= 2)
idx <- which(er_mikro)[1]
cat("Placering:", idx, "\n"); print(rangeret[idx, ])

cat("\n-- Forudsigelser for top 5 og DI --\n")
print(forudsagte_vaerdier[forudsagte_vaerdier$Indikator %in% c(rownames(rangeret)[1:5], kendte[["DI"]]), ])

cat("\n-- F7 uden vendt fortegn: korrelation med realvæksten --\n")
print(cor(-faelles$F7, faelles$realvaekst))

cat("\n-- Standardafvigelse pr. spørgsmål --\n")
print(round(sort(sapply(F_total, sd), decreasing = TRUE), 1))

cat("\n-- De seneste 12 kvartalers realvækst --\n")
print(tail(faelles[, c("Kvartal", "realvaekst")], 12))

# Gem graf 3 (VI og DI) igen, så den kommer med 2026K3
ggsave("graf3.png", plot = graf3, bg = "transparent", width = 12, height = 7, dpi = 300)


# =====================================================================
# B. KØR EFTER OPGAVE 2-SCRIPTET (multipel regression og PCA)
# =====================================================================
cat("\n===== OPGAVE 2 =====\n")
cat("Antal kvartaler:", nrow(faelles), " sidste:", format(max(faelles$Kvartal)), "\n")

cat("\n-- Simple regressioner --\n")
print(enkelt)

cat("\n-- Multipel regression, alle 11 spørgsmål --\n")
cat("R2:", summary(multi)$r.squared, "  justeret R2:", summary(multi)$adj.r.squared, "\n")
cat("Tilbage efter rensning:", beholdte, "\n")
cat("Renset R2:", summary(multi_ren)$r.squared, "  justeret R2:", summary(multi_ren)$adj.r.squared, "\n")

cat("\n-- Multipel regression, DST's fem spørgsmål (renset) --\n")
b5 <- c("F2", "F3", "F4", "F5", "F9")
repeat {
  m5 <- lm(realvaekst ~ ., data = faelles[, c("realvaekst", b5)])
  p5 <- summary(m5)$coefficients[-1, "Pr(>|t|)"]
  if (all(p5 < 0.05)) break
  b5 <- setdiff(b5, names(which.max(p5)))
}
print(round(summary(m5)$coefficients, 4))
cat("R2:", summary(m5)$r.squared, "\n")

cat("\n-- Korrelationer mellem DST's fem spørgsmål --\n")
print(round(cor(faelles[, c("F2", "F3", "F4", "F5", "F9")]), 2))

cat("\n-- PCA: % af variationen i spørgsmålene pr. komponent --\n")
print(round(explvar(pcr.fit), 1))
cat("\n-- PCA: samlet % af realvæksten forklaret med 1, 2, ... komponenter --\n")
print(round(drop(R2(pcr.fit, estimate = "train", intercept = FALSE)$val) * 100, 1))

cat("\n-- Loadings på 1. og 2. komponent --\n")
print(round(unclass(loadings(pcr.fit))[, 1:2], 2))

cat("\n-- Vægte (kvadrerede loadings på 1. komponent), pct. --\n")
print(round(sort(unclass(loadings(pcr.fit))[, 1]^2, decreasing = TRUE) * 100, 1))

# Scriptet printer selv forudsigelsen for 2026K4 og den gennemsnitlige fejl før/efter 2022.
# Gem graf 4, 5 og 6 i rapporten igen:
ggsave("graf6.png", plot = graf6, bg = "transparent", width = 12, height = 7, dpi = 300)
ggsave("graf7.png", plot = graf7, bg = "transparent", width = 12, height = 7, dpi = 300)
ggsave("graf8.png", plot = graf8, bg = "transparent", width = 12, height = 7, dpi = 300)


# =====================================================================
# C. KØR EFTER OPGAVE 4-SCRIPTET (stabilitet)
# =====================================================================
# Ret gerne først titlen på graf2 i scriptet (linje 381) til:
#   title = "Den mest stabile indikator følger realvæksten gennem hele perioden 2000–2026",
cat("\n===== OPGAVE 4 =====\n")
cat("Antal delperioder:", antal_KV, "\n")
cat("Første vindue slutter:", format(faelles$Kvartal[nrow(faelles) - 1]),
    " sidste vindue slutter:", format(faelles$Kvartal[nrow(faelles) - antal_KV]), "\n")

g <- gennemsnitlig_rangering[order(gennemsnitlig_rangering$Gennemsnitlig_rang), ]
cat("\n-- Top 6 efter gennemsnitlig rang --\n")
print(head(g, 6))
cat("\n-- VI og F10 til sammenligning --\n")
print(g[g$Indikator %in% c("F4+F9+F10+F12+F13", "F10"), ])

# Gem graf 8 og 9 i rapporten igen
ggsave("graf1.png", plot = graf1, bg = "transparent", width = 12, height = 7, dpi = 300)
ggsave("graf2.png", plot = graf2, bg = "transparent", width = 12, height = 7, dpi = 300)
