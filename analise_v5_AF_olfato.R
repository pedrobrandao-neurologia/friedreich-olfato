# =====================================================================
# Olfaction in Friedreich ataxia — MultiScent-20 · Analysis script v5
# (revised manuscript ANP-2026-0504.R1)
# Cross-sectional 1:1 matched case–control study (FA n = 20; controls n = 20)
# Input: Planilha_Dados_MultiScent20_AF_Controles_DESIDENTIFICADA_v5_mFARS_corrigida.xlsx
#        (de-identified data, version 5; single sheet; one row per participant; item-by-item responses;
#         mFARS total = sum of the four domains in all patients)
# Packages: readxl, pROC, boot (base R for everything else)
# Repository: https://github.com/pedrobrandao-neurologia/friedreich-olfato (script only; no data)
#
# Note on the data file: variable names and coded values are in Portuguese and are kept
# as recorded (e.g., grupo = group, "AF" = Friedreich ataxia, "Controle" = control,
# idade = age, sexo = sex, escolaridade = education, idade_inicio = age at onset,
# duracao_sintomas = disease duration, mfars_mmss / mfars_mmii = mFARS upper / lower limb,
# mfars_estabilidade = upright stability, cardiomiopatia = cardiomyopathy,
# historico_familiar = family history, "sim" = yes). Odor columns are named after the
# correct answer in Portuguese.
#
# Note on age: idade is the age in completed years at data extraction (30 September 2026). The dates
# of testing come from the device reports and are not part of the de-identified file. By age at the
# date of testing, all 20 pairs stayed within the matching tolerance of 3 years and five pairs (2, 3,
# 6, 16 and 20) included a participant younger than 18 years: in pairs 2 and 20 the patient was
# younger than 18 at testing and 18 at data extraction. Blocks 3 and 10 repeat the analyses of minors
# with this classification, identifying these pairs by number.
#
# Changes from v4 (first submission), made in response to the reviewers:
#   - Hodges-Lehmann estimates are now the median of the Walsh averages, computed directly (see hl());
#     confidence intervals and p values are unchanged;
#   - block 2: details of the Wilcoxon signed-rank test (zero differences, Z, effect size r);
#   - block 3: guideline categories among adult patients and in pairs without minors (by age at data
#     extraction and by age at the date of testing);
#   - block 4: SDMT of the 17 matched controls (denominator of the paired comparison);
#   - blocks 6 and 7: response time and upper-limb association without the three patients
#     with optic atrophy (alternatives read aloud);
#   - block 8: the sign test across items was removed (items answered by the same participants
#     are not independent); the direction of differences is reported descriptively, and a paired
#     permutation of whole response vectors is computed for the response to reviewers only;
#   - block 9: exploratory ROC analysis with confidence intervals by bootstrap resampling of
#     intact pairs (Supplementary Results; Supplementary Figure S3);
#   - block 10: sensitivity analyses excluding the pair above the protocol age limit, each of the
#     two pairs that include a sibling, and the five pairs with a minor at the date of testing;
#   - block 12: residual and influence diagnostics and leave-one-pair-out fits of the
#     within-pair difference models (Supplementary Table S3).
#
# Each block states the table or figure of the manuscript it reproduces.
# Values are rounded half up, as in the tables.
# Run with a UTF-8 locale (default in R >= 4.2). The only random procedure is the bootstrap of
# block 9, with a fixed seed.
# =====================================================================

suppressPackageStartupMessages({ library(readxl); library(pROC); library(boot) })
options(width = 160)

# data file in the working directory, unless another path is given in AF_OLFATO_DATA
arq <- Sys.getenv("AF_OLFATO_DATA", unset = "Planilha_Dados_MultiScent20_AF_Controles_DESIDENTIFICADA_v5_mFARS_corrigida.xlsx")
d <- as.data.frame(suppressMessages(read_excel(arq, sheet = 1)))
d <- d[!is.na(d$participant_id), ]
d$pid  <- sprintf("%02d", as.integer(d$pair_id))
d$ms   <- as.numeric(d$multiscent20)
d$sdmt <- suppressWarnings(as.numeric(d$SDMT))       # "0 atrofia do nervo optico" (optic atrophy) -> NA (test not applicable)
d$atrofia_optica <- grepl("atrofia", d$SDMT, ignore.case = TRUE)
d$dysf <- as.integer(d$ms < 15)                       # below the guideline threshold = hyposmia (11–14) + anosmia (0–10) ranges
d$status <- cut(d$ms, c(-Inf, 10, 14, 20), labels = c("Anosmia (0–10)", "Hyposmia (11–14)", "Normosmia (15–20)"))

# education as a six-level ordinal variable (1 = primary ... 5 = complete higher education, 6 = postgraduate)
esc_ord <- function(s) { s <- tolower(s)
  ifelse(grepl("mestrado|pós|pos ", s), 6, ifelse(grepl("superior", s) & grepl("incompleto", s), 4,
  ifelse(grepl("superior", s), 5, ifelse(grepl("médio|medio", s) & grepl("incompleto", s), 2,
  ifelse(grepl("médio|medio", s), 3, ifelse(grepl("fundamental", s), 1, NA)))))) }
d$esc <- esc_ord(d$escolaridade)

# cardiomyopathy: "sim" without an echocardiogram ("falta exame") is treated as missing
d$cardio <- ifelse(grepl("falta exame", d$cardiomiopatia_desc, ignore.case = TRUE), NA,
                   as.integer(tolower(trimws(d$cardiomiopatia)) == "sim"))

# odor columns = between 'multiscent_categoria' and 'AnswerTime' (avoids accent/locale issues)
odores <- names(d)[(which(names(d) == "multiscent_categoria") + 1):(which(names(d) == "AnswerTime") - 1)]
stopifnot(length(odores) == 20)
for (o in odores) d[[paste0("ok_", o)]] <- as.integer(tolower(trimws(enc2utf8(as.character(d[[o]])))) == tolower(enc2utf8(o)))
stopifnot(all(rowSums(d[paste0("ok_", odores)]) == d$ms))   # items add up to the total score

A <- d[d$grupo == "AF", ];       A <- A[order(A$pid), ]
C <- d[d$grupo == "Controle", ]; C <- C[order(C$pid), ]
stopifnot(identical(A$pid, C$pid))

# ---------------------------------------------------------------- helper functions
hu  <- function(x, k = 1) sign(x) * floor(abs(x) * 10^k + 0.5 + 1e-9) / 10^k      # round half up
f   <- function(x, k = 1) formatC(hu(x, k), format = "f", digits = k)
fp  <- function(p) ifelse(p < 0.001, "< 0.001", ifelse(p < 0.10, f(p, 3), f(p, 2)))
fpe <- function(p) ifelse(p < 0.001, "p < 0.001", paste("p =", fp(p)))
mi  <- function(x, k = 1) { x <- x[!is.na(x)]; q <- quantile(x, c(.25, .75), type = 7)
  sprintf("%s (%s–%s) n=%d", f(median(x), k), f(q[1], k), f(q[2], k), length(x)) }
r_from_p <- function(p, n) abs(qnorm(p / 2)) / sqrt(n)                          # r = |Z|/√N
wilson   <- function(k, n) prop.test(k, n, correct = FALSE)$conf.int              # Wilson 95% CI
# Wilcoxon signed-rank test: normal approximation, zero differences dropped, average ranks for ties
# (with the variance correction), no continuity correction; conf.int gives the normal-approximation
# confidence interval of the paired location shift
wpar     <- function(x, y) wilcox.test(x, y, paired = TRUE, exact = FALSE, correct = FALSE, conf.int = TRUE)
# Hodges-Lehmann estimate of the paired location shift = median of the Walsh averages of the within-pair
# differences. It is computed directly because the point estimate returned by wilcox.test under the normal
# approximation is found by numerical root-finding and is not always this median (it was the value reported in
# the first submission; the two coincide for the primary outcome and for the SDMT).
hl       <- function(x, y) { dv <- (x - y)[complete.cases(x, y)]; wa <- outer(dv, dv, "+") / 2; median(wa[upper.tri(wa, diag = TRUE)]) }
spear_bw <- function(x, y) {                                                       # Spearman + Bonett-Wright 95% CI
  ok <- complete.cases(x, y); n <- sum(ok)
  ct <- suppressWarnings(cor.test(x[ok], y[ok], method = "spearman", exact = FALSE))
  r <- unname(ct$estimate); se <- sqrt((1 + r^2 / 2) / (n - 3))
  c(rho = r, lo = tanh(atanh(r) - qnorm(.975) * se), hi = tanh(atanh(r) + qnorm(.975) * se), p = ct$p.value, n = n) }
sp <- function(x, y) { s <- spear_bw(x, y); sprintf("rho = %s; p = %s (n = %d)", f(s["rho"], 2), f(s["p"], 3), s["n"]) }
fx <- function(m, lab) { ci <- confint(m); s <- summary(m)$coef
  for (k in rownames(s)) cat(sprintf("  %-20s %-15s β = %6s (95%% CI %6s to %6s)  %s\n",
                                     lab, k, f(s[k, 1], 2), f(ci[k, 1], 2), f(ci[k, 2], 2), fpe(s[k, 4]))) }

cat("\n== 1. Sample and matching (Table 1) ==\n")
cat("Age FA:", mi(A$idade), "| Controls:", mi(C$idade), "\n")
cat("Female sex FA:", sum(A$sexo == "F"), "| Controls:", sum(C$sexo == "F"), "\n")
cat("Complete higher education or above FA:", sum(A$esc >= 5), "| Controls:", sum(C$esc >= 5), "\n")
cat("Age < 18 years FA:", sum(A$idade < 18), "| Controls:", sum(C$idade < 18),
    "| pairs including a minor:", sum(A$idade < 18 | C$idade < 18), "\n")
cat(sprintf("Same sex: %d/20 | identical education: %d/20\n", sum(A$sexo == C$sexo), sum(A$esc == C$esc)))
cat("|Within-pair age difference|: median", median(abs(A$idade - C$idade)), "| maximum", max(abs(A$idade - C$idade)), "\n")
cat("Age at onset:", mi(A$idade_inicio), "| late onset (≥ 25 years):", sum(A$idade_inicio >= 25), "\n")
cat("Disease duration:", mi(A$duracao_sintomas), "\n")
cat("mFARS total:", mi(A$mfars_total), sprintf("| range %s–%s\n", f(min(A$mfars_total)), f(max(A$mfars_total))))
cat("  Bulbar:", mi(A$mfars_bulbar), "| Upper limb:", mi(A$mfars_mmss), "| Lower limb:", mi(A$mfars_mmii),
    "| Upright stability:", mi(A$mfars_estabilidade), "\n")
dif_mfars <- A$mfars_total - (A$mfars_bulbar + A$mfars_mmss + A$mfars_mmii + A$mfars_estabilidade)
mm <- abs(dif_mfars) > 0.05
cat("mFARS total ≠ sum of subscores:", if (any(mm)) paste0(A$participant_id[mm], " (", dif_mfars[mm], ")", collapse = ", ") else "none", "\n")
cat(sprintf("Cardiomyopathy: %d/%d", sum(A$cardio, na.rm = TRUE), sum(!is.na(A$cardio))),
    "| diabetes mellitus:", sum(tolower(A$`Diabetes Mellitus`) == "sim"),
    "| optic atrophy:", sum(A$atrofia_optica),
    sprintf("| family history of FA: %d/%d", sum(grepl("\\bAF\\b|ataxia", A$historico_familiar, ignore.case = TRUE, perl = TRUE)),
            sum(!is.na(A$historico_familiar) & !grepl("falta", A$historico_familiar, ignore.case = TRUE))), "\n")

cat("\n== 2. Primary outcome: MultiScent-20 (Table 2; Figure 1; Supplementary Methods) ==\n")
cat("FA:", mi(A$ms), "| Controls:", mi(C$ms), "\n")
w <- wpar(A$ms, C$ms)
cat(sprintf("Paired Wilcoxon: V = %.1f; p = %.6f; r = %s | Hodges-Lehmann = %s (95%% CI %s to %s)\n",
            w$statistic, w$p.value, f(r_from_p(w$p.value, 20), 2), f(hl(A$ms, C$ms)), f(w$conf.int[1]), f(w$conf.int[2])))
dms <- A$ms - C$ms
nz  <- sum(dms != 0)
cat(sprintf("Wilcoxon details: zero differences dropped = %d; non-zero pairs = %d; Z = %s; r = %s with N = 20 pairs (%s with N = %d non-zero pairs)\n",
            sum(dms == 0), nz, f(qnorm(w$p.value / 2), 2), f(r_from_p(w$p.value, 20), 2), f(r_from_p(w$p.value, nz), 2), nz))
cat(sprintf("Pairs: FA lower in %d, FA higher in %d, ties %d\n", sum(dms < 0), sum(dms > 0), sum(dms == 0)))
tt <- t.test(A$ms, C$ms, paired = TRUE)
cat(sprintf("Paired t-test: mean difference %s (95%% CI %s to %s); p = %.6f; Cohen's dz = %s\n",
            f(tt$estimate, 2), f(tt$conf.int[1], 2), f(tt$conf.int[2], 2), tt$p.value, f(mean(dms) / sd(dms), 2)))
mw <- wilcox.test(A$ms, C$ms, exact = FALSE, correct = FALSE)
cat(sprintf("Mann-Whitney (ignores matching): W = %.1f; p = %.6f; r = %s\n", mw$statistic, mw$p.value, f(r_from_p(mw$p.value, 40), 2)))

cat("\n== 3. Scores below the guideline threshold (score < 15) (Table 2) ==\n")
print(table(Group = d$grupo, Status = d$status))
ic <- wilson(sum(A$dysf), 20)
cat(sprintf("Below threshold FA: %d/20 (%s%%; Wilson 95%% CI %s%%–%s%%) | Controls: %d/20\n",
            sum(A$dysf), f(100 * mean(A$dysf), 0), f(100 * ic[1], 0), f(100 * ic[2], 0), sum(C$dysf)))
b <- sum(A$dysf == 1 & C$dysf == 0); c_ <- sum(A$dysf == 0 & C$dysf == 1)
cat(sprintf("Exact McNemar (discordant pairs %d vs %d): p = %s\n", b, c_, f(binom.test(b, b + c_)$p.value, 3)))
cat("Patient scores in the anosmia range (0–10):", paste(sort(A$ms[A$ms <= 10]), collapse = ", "), "\n")
ad <- A$idade >= 18                                    # adult patients
ica <- wilson(sum(A$dysf[ad]), sum(ad))
cat(sprintf("Adult patients (n = %d): below threshold %d (%s%%; Wilson 95%% CI %s%%–%s%%) | anosmia range %d | hyposmia range %d\n",
            sum(ad), sum(A$dysf[ad]), f(100 * mean(A$dysf[ad]), 0), f(100 * ica[1], 0), f(100 * ica[2], 0),
            sum(A$ms[ad] <= 10), sum(A$ms[ad] >= 11 & A$ms[ad] <= 14)))
nm <- A$idade >= 18 & C$idade >= 18                    # pairs without minors
b2 <- sum(A$dysf[nm] == 1 & C$dysf[nm] == 0); c2 <- sum(A$dysf[nm] == 0 & C$dysf[nm] == 1)
cat(sprintf("Pairs without minors (n = %d): patients below threshold %d (%s%%); controls %d; exact McNemar p = %s\n",
            sum(nm), sum(A$dysf[nm]), f(100 * mean(A$dysf[nm]), 0), sum(C$dysf[nm]), f(binom.test(b2, b2 + c2)$p.value, 3)))
# Same counts by age at the date of testing (see the note on age in the header)
menor_teste <- A$pair_id %in% c(2, 3, 6, 16, 20)       # pairs with a participant younger than 18 years at testing
adt <- A$idade >= 18 & !(A$pair_id %in% c(2, 20))      # patients aged 18 years or older at testing
icat <- wilson(sum(A$dysf[adt]), sum(adt))
cat(sprintf("By age at testing - adult patients (n = %d): below threshold %d (%s%%; Wilson 95%% CI %s%%–%s%%) | anosmia range %d | hyposmia range %d\n",
            sum(adt), sum(A$dysf[adt]), f(100 * mean(A$dysf[adt]), 0), f(100 * icat[1], 0), f(100 * icat[2], 0),
            sum(A$ms[adt] <= 10), sum(A$ms[adt] >= 11 & A$ms[adt] <= 14)))
nmt <- !menor_teste
b3 <- sum(A$dysf[nmt] == 1 & C$dysf[nmt] == 0); c3 <- sum(A$dysf[nmt] == 0 & C$dysf[nmt] == 1)
cat(sprintf("By age at testing - pairs without minors (n = %d): patients below threshold %d (%s%%); controls %d; exact McNemar p = %s\n",
            sum(nmt), sum(A$dysf[nmt]), f(100 * mean(A$dysf[nmt]), 0), sum(C$dysf[nmt]), f(binom.test(b3, b3 + c3)$p.value, 3)))

cat("\n== 4. Oral SDMT (Table 2; Supplementary Figure S1A) ==\n")
m17 <- !is.na(A$sdmt)                                  # 17 pairs in which the patient has SDMT
cat("FA:", mi(A$sdmt), "| 17 matched controls:", mi(C$sdmt[m17]), "| all 20 controls:", mi(C$sdmt), "\n")
ws <- wpar(A$sdmt, C$sdmt)
cat(sprintf("Paired Wilcoxon (%d pairs): p = %.5f | Hodges-Lehmann = %s (95%% CI %s to %s) | FA lower in %d/%d pairs\n",
            sum(complete.cases(A$sdmt, C$sdmt)), ws$p.value, f(hl(A$sdmt, C$sdmt)), f(ws$conf.int[1]), f(ws$conf.int[2]),
            sum(A$sdmt < C$sdmt, na.rm = TRUE), sum(complete.cases(A$sdmt, C$sdmt))))

cat("\n== 5. Adjustment analyses — processing speed (PAIRED models) (Figure 3; Supplementary Figure S2A) ==\n")
# SDMT and response time may be manifestations of FA itself rather than classical confounders.
# The models respect the 1:1 matching: the within-pair difference (FA − control) in MultiScent-20
# score is regressed on the within-pair difference in the covariate. The intercept (β0) estimates the
# FA − control difference when the covariate is equal within the pair. This is equivalent to a model
# with pair fixed effects.
P <- data.frame(pair = A$pair_id, dms = A$ms - C$ms, dsdmt = A$sdmt - C$sdmt,
                dlt = log(A$AnswerTime) - log(C$AnswerTime))
P17 <- P[complete.cases(P$dsdmt), ]                     # 17 pairs with SDMT (3 patients with optic atrophy)
t17 <- t.test(P17$dms)
cat(sprintf("Unadjusted, 17 pairs with SDMT: %s (95%% CI %s to %s); p = %.5f\n",
            f(t17$estimate, 2), f(t17$conf.int[1], 2), f(t17$conf.int[2], 2), t17$p.value))
cat(sprintf("ΔSDMT (FA − control): range %d to %d; FA lower in %d/%d pairs -> β0 is an extrapolation beyond the data\n",
            min(P17$dsdmt), max(P17$dsdmt), sum(P17$dsdmt < 0), nrow(P17)))
fx(lm(dms ~ dsdmt, data = P17), "+ ΔSDMT")
cat("Within-pair association ΔMultiScent × ΔSDMT:", sp(P17$dms, P17$dsdmt), "\n")
cat("Spearman MultiScent × SDMT (within the FA group):", sp(A$ms, A$sdmt), "\n")

cat("\n== 6. Test-taking metrics (time, trials) and PAIRED adjustment for response time (Table 2; Figure 3; Supplementary Figures S1B and S2B) ==\n")
# AnswerTime: total response time logged by the device, in seconds
wt <- wpar(A$AnswerTime, C$AnswerTime)
cat("Time FA:", mi(A$AnswerTime), "| Controls:", mi(C$AnswerTime),
    sprintf("| p = %s | Hodges-Lehmann = %s s (95%% CI %s to %s) | FA slower in %d/20 pairs\n",
            f(wt$p.value, 3), f(hl(A$AnswerTime, C$AnswerTime), 0), f(wt$conf.int[1], 0), f(wt$conf.int[2], 0), sum(A$AnswerTime > C$AnswerTime)))
wtr <- wpar(A$Trials, C$Trials)
cat("Trials FA:", mi(A$Trials), "| Controls:", mi(C$Trials),
    sprintf("| p = %s | Hodges-Lehmann = %s (95%% CI %s to %s)\n", f(wtr$p.value, 2), f(hl(A$Trials, C$Trials)), f(wtr$conf.int[1]), f(wtr$conf.int[2])))
cat(sprintf("Unadjusted paired mean difference, 20 pairs: %s (95%% CI %s to %s)\n", f(tt$estimate, 2), f(tt$conf.int[1], 2), f(tt$conf.int[2], 2)))
cat(sprintf("Δlog(time): range %s to %s; FA faster in %d/20 pairs -> β0 within the data\n",
            f(min(P$dlt), 2), f(max(P$dlt), 2), sum(P$dlt < 0)))
fx(lm(dms ~ dlt, data = P), "+ Δlog(time)")
cat("ΔMultiScent × Δlog(time) (within pair):", sp(P$dms, P$dlt), "\n")
cat("Time × mFARS total (FA):", sp(A$AnswerTime, A$mfars_total), "\n")
cat("MultiScent × time (FA):  ", sp(A$ms, A$AnswerTime), "\n")
# Response time without the three patients with optic atrophy (the examiner read the alternatives aloud)
oa <- A$atrofia_optica
cat("Response times of the three patients with optic atrophy (s):", paste(sort(A$AnswerTime[oa]), collapse = ", "),
    "| their ranks among the 20 patients (1 = longest):", paste(sort(rank(-A$AnswerTime)[oa]), collapse = ", "), "\n")
cat("Time × mFARS total without optic atrophy:", sp(A$AnswerTime[!oa], A$mfars_total[!oa]), "\n")
wt17 <- wpar(A$AnswerTime[!oa], C$AnswerTime[!oa])
cat(sprintf("Paired response time, 17 pairs without optic atrophy: p = %s | Hodges-Lehmann = %s s (95%% CI %s to %s) | FA slower in %d/17 pairs\n",
            f(wt17$p.value, 3), f(hl(A$AnswerTime[!oa], C$AnswerTime[!oa]), 0), f(wt17$conf.int[1], 0), f(wt17$conf.int[2], 0), sum(A$AnswerTime[!oa] > C$AnswerTime[!oa])))

# Check: pair fixed effects (same estimators as the difference models)
L <- rbind(data.frame(pair = A$pair_id, g = 1, ms = A$ms, sdmt = A$sdmt, lt = log(A$AnswerTime)),
           data.frame(pair = C$pair_id, g = 0, ms = C$ms, sdmt = C$sdmt, lt = log(C$AnswerTime)))
fe1 <- lm(ms ~ g + sdmt + factor(pair), data = L[L$pair %in% P17$pair, ])
fe2 <- lm(ms ~ g + lt + factor(pair), data = L)
cat(sprintf("Pair fixed effects — group|SDMT: %s | group|log(time): %s (identical to β0 above)\n", f(coef(fe1)["g"], 2), f(coef(fe2)["g"], 2)))

cat("\n== 6b. Models IGNORING the matching (Supplementary Table S2) ==\n")
# Reported for transparency only: they treat participants as independent observations.
# Models with SDMT include 17 patients and 20 controls (n = 37).
d$grupoAF <- as.integer(d$grupo == "AF")
fx(lm(ms ~ grupoAF, data = d[!is.na(d$sdmt), ]), "n=37 unadjusted")
fx(lm(ms ~ grupoAF + sdmt, data = d), "n=37 +SDMT")
fx(lm(ms ~ grupoAF + sdmt + idade + esc, data = d), "n=37 +SDMT+age+edu")
fx(lm(ms ~ grupoAF + log(AnswerTime), data = d), "n=40 +log(time)")

cat("\n== 7. Clinical correlates in the FA group (Table 3; Figure 4) ==\n")
vars <- c(`mFARS upper limb` = "mfars_mmss", `mFARS total` = "mfars_total",
          `mFARS upright stability` = "mfars_estabilidade", `mFARS bulbar` = "mfars_bulbar",
          `Oral SDMT` = "sdmt", `mFARS lower limb` = "mfars_mmii",
          `Disease duration` = "duracao_sintomas", `Age` = "idade", `Age at onset` = "idade_inicio")
res <- t(sapply(vars, function(v) spear_bw(A$ms, A[[v]])))
res <- cbind(res, q = p.adjust(res[, "p"], "BH"))                    # Benjamini-Hochberg FDR (family: these 9 correlations)
tab5 <- data.frame(rho = f(res[, "rho"], 2), CI95 = paste(f(res[, "lo"], 2), "to", f(res[, "hi"], 2)),
                   p = f(res[, "p"], 3), q = f(res[, "q"], 3), n = res[, "n"], check.names = FALSE)
print(tab5[order(res[, "p"]), ])
# Additional exploratory analyses (outside the family of nine correlations; not corrected)
# partial Spearman correlation MultiScent × mFARS total, adjusted for disease duration
# (Pearson correlation between rank residuals; t test with n − 3 degrees of freedom)
rk  <- data.frame(ms = rank(A$ms), mf = rank(A$mfars_total), du = rank(A$duracao_sintomas))
rp  <- cor(resid(lm(ms ~ du, rk)), resid(lm(mf ~ du, rk)))
tp  <- rp * sqrt(nrow(rk) - 3) / sqrt(1 - rp^2)
cat(sprintf("Partial Spearman MultiScent × mFARS total | duration: rho = %s; p = %s\n",
            f(rp, 2), f(2 * pt(-abs(tp), nrow(rk) - 3), 3)))
cat("MultiScent × mFARS upper limb without optic atrophy:", sp(A$ms[!oa], A$mfars_mmss[!oa]), "\n")
cat("Ceiling effect (maximum score) — lower limb (16):", sum(A$mfars_mmii == 16), "| upright stability (36):", sum(A$mfars_estabilidade == 36),
    "| upper limb (36):", sum(A$mfars_mmss == 36), "\n")
mwc <- wilcox.test(ms ~ cardio, data = A, exact = FALSE)
cat("MultiScent with cardiomyopathy:", mi(A$ms[A$cardio %in% 1]), "| without:", mi(A$ms[A$cardio %in% 0]),
    sprintf("| Mann-Whitney p = %s\n", f(mwc$p.value, 2)))

cat("\n== 8. Item-level analysis (Supplementary Table S1; Figure 2) ==\n")
# odor names and incorrect responses are printed in Portuguese, as recorded in the data file
it <- t(sapply(odores, function(o) { a <- A[[paste0("ok_", o)]]; cc <- C[[paste0("ok_", o)]]
  b <- sum(a == 0 & cc == 1); c2 <- sum(a == 1 & cc == 0)
  c(acc_AF = mean(a), acc_CT = mean(cc), p = if (b + c2 > 0) binom.test(b, b + c2)$p.value else 1) }))   # exact McNemar
it <- cbind(it, q = p.adjust(it[, "p"], "BH"))
erros <- sapply(odores, function(o) { e <- trimws(A[[o]][A[[paste0("ok_", o)]] == 0])   # all incorrect responses
  if (!length(e)) return("—"); t <- table(e); t <- t[order(-t, names(t))]
  paste0(names(t), " (", t, ")", collapse = ", ") })
tab3 <- data.frame(FA = paste0(f(100 * it[, "acc_AF"], 0), "%"), Controls = paste0(f(100 * it[, "acc_CT"], 0), "%"),
                   `Diff. (pp)` = f(100 * (it[, "acc_AF"] - it[, "acc_CT"]), 0), p = fp(it[, "p"]), q = f(it[, "q"], 2),
                   `Incorrect responses in FA (n)` = erros, check.names = FALSE)
print(tab3[order(it[, "acc_AF"] - it[, "acc_CT"]), ])
# The 20 items are answered by the same participants and are correlated, so the direction of the
# differences is reported descriptively (no test treating items as independent observations).
cat(sprintf("Items with numerically lower accuracy in FA: %d/20 (descriptive) | smallest p = %s; smallest q = %s | items at 100%% in controls: %d\n",
            sum(it[, "acc_AF"] < it[, "acc_CT"]), f(min(it[, "p"]), 3), f(min(it[, "q"]), 2), sum(it[, "acc_CT"] == 1)))
kr20 <- function(M) { k <- ncol(M); p <- colMeans(M); k/(k-1) * (1 - sum(p*(1-p)) / var(rowSums(M))) }   # custom function
cat(sprintf("KR-20: whole sample %s | FA %s\n", f(kr20(d[paste0("ok_", odores)]), 2), f(kr20(A[paste0("ok_", odores)]), 2)))
# For the response to reviewers only (not in the manuscript): exact paired permutation that swaps the
# complete 20-item response vector within each pair (all 2^20 assignments), preserving the dependence
# between items. Statistic: accuracy lower in "FA" for all 20 items.
Dm  <- as.matrix(A[paste0("ok_", odores)]) - as.matrix(C[paste0("ok_", odores)])     # 20 pairs x 20 items (FA − control)
lo  <- as.matrix(expand.grid(rep(list(c(1, -1)), 16)))                                # sign patterns of pairs 1–16
hi  <- as.matrix(expand.grid(rep(list(c(1, -1)), 4)))                                 # sign patterns of pairs 17–20
base <- lo %*% Dm[1:16, ]
n_lower <- 0; n_higher <- 0
for (h in seq_len(nrow(hi))) { tot <- sweep(base, 2, as.vector(hi[h, ] %*% Dm[17:20, ]), "+")
  n_lower <- n_lower + sum(rowSums(tot < 0) == 20); n_higher <- n_higher + sum(rowSums(tot > 0) == 20) }
cat(sprintf("Paired permutation (2^20 = %d assignments): all 20 items lower in FA in %d (one-sided p = %s); all 20 lower or all 20 higher in %d (two-sided p = %s)\n",
            2^20, n_lower, f(n_lower / 2^20, 4), n_lower + n_higher, f((n_lower + n_higher) / 2^20, 4)))

cat("\n== 9. Exploratory discrimination analysis (ROC) (Supplementary Results; Supplementary Figure S3) ==\n")
# Derivation sample, healthy controls only; not a diagnostic validation.
roc_ms <- roc(response = d$grupo, predictor = d$ms, levels = c("Controle", "AF"), direction = ">", quiet = TRUE)
ci_d <- ci.auc(roc_ms, method = "delong")                # DeLong CI assumes independent samples: shown for comparison
auc_f    <- function(a, cc) mean(outer(a, cc, "<") + 0.5 * outer(a, cc, "=="))     # lower scores indicate FA
youden_k <- function(a, cc) { J <- sapply(0:19, function(k) mean(a <= k) + mean(cc > k) - 1); (0:19)[which.max(J)] }
stopifnot(abs(auc_f(A$ms, C$ms) - as.numeric(auc(roc_ms))) < 1e-12)
# Patients and controls are individually matched: confidence intervals by resampling intact pairs
boot_stat <- function(pairs, i) { a <- A$ms[i]; cc <- C$ms[i]
  c(auc = auc_f(a, cc), se16 = mean(a <= 16), se14 = mean(a <= 14), sp16 = mean(cc > 16), sp14 = mean(cc > 14), youden = youden_k(a, cc)) }
set.seed(20261128)
bt <- boot(data = seq_len(20), statistic = boot_stat, R = 10000)
ci_auc <- boot.ci(bt, conf = 0.95, type = c("perc", "bca"), index = 1)
cat(sprintf("AUC = %s | pair bootstrap (10,000 resamples): percentile 95%% CI %s–%s; BCa 95%% CI %s–%s | DeLong 95%% CI %s–%s\n",
            f(bt$t0[1], 2), f(ci_auc$percent[4], 2), f(ci_auc$percent[5], 2), f(ci_auc$bca[4], 2), f(ci_auc$bca[5], 2),
            f(ci_d[1], 2), f(min(ci_d[3], 1), 2)))
k_youden <- youden_k(A$ms, C$ms)
corte <- function(k, j, rot) { se <- boot.ci(bt, conf = 0.95, type = "perc", index = j)$percent[4:5]; es <- wilson(sum(C$ms > k), 20)
  cat(sprintf("%s (≤ %d): sensitivity %s%% (pair-bootstrap 95%% CI %s%%–%s%%); specificity %s%% (Wilson 95%% CI %s%%–%s%%; %s%% in all resamples: %s)\n",
              rot, k, f(100 * mean(A$ms <= k), 0), f(100 * se[1], 0), f(100 * se[2], 0), f(100 * mean(C$ms > k), 0),
              f(100 * es[1], 0), f(100 * es[2], 0), f(100 * mean(C$ms > k), 0), all(bt$t[, j + 2] == bt$t0[j + 2]))) }
stopifnot(k_youden == 16)
corte(16, 2, "Youden-optimal cut-off in this sample")
corte(14, 3, "Guideline threshold")
cat("Youden-optimal cut-off re-selected in each resample (% of resamples):\n")
print(round(100 * prop.table(table(`cut-off (≤)` = bt$t[, 6])), 1))

cat("\n== 10. Sensitivity analyses (paired Wilcoxon) (Figure 3, lower panel; Results, Sensitivity analyses) ==\n")
sens <- list(`All pairs` = rep(TRUE, 20), `Excluding late onset (>= 25 y)` = A$idade_inicio < 25,
             `Excluding pairs with minors` = A$idade >= 18 & C$idade >= 18,
             `Excluding optic atrophy` = !A$atrofia_optica, `Identical education` = A$esc == C$esc,
             `Excluding pair above age limit` = !(A$idade > 60 | C$idade > 60),
             `Excluding sibling pair 12` = A$pair_id != 12, `Excluding sibling pair 18` = A$pair_id != 18,   # the patients of pairs 12 and 18 are siblings
             `Excluding pairs with minors at testing` = !menor_teste)                                       # pairs 2, 3, 6, 16 and 20 (see block 3)
for (s in names(sens)) { k <- sens[[s]]; ww <- wpar(A$ms[k], C$ms[k])
  cat(sprintf("%s n = %2d  p = %s  HL = %s (95%% CI %s to %s)\n", formatC(s, width = -38), sum(k), f(ww$p.value, 4),
              f(hl(A$ms[k], C$ms[k])), f(ww$conf.int[1]), f(ww$conf.int[2]))) }
cat("Scores of patients with optic atrophy:", paste(A$ms[A$atrofia_optica], collapse = ", "), "\n")
for (s in names(sens)[6:8]) { k <- sens[[s]]
  cat(sprintf("%s: below threshold %d/%d patients | upper limb %s | mFARS total %s\n", s, sum(A$dysf[k]), sum(k),
              sp(A$ms[k], A$mfars_mmss[k]), sp(A$ms[k], A$mfars_total[k]))) }

cat("\n== 11. Minimum detectable difference (Methods, sample size) ==\n")
cat(sprintf("Δ = (z0.975 + z0.80) × σ × √(2/n) = %s points (σ = 3; n = 20 per group; α = 0.05; power = 80%%)\n",
            f((qnorm(.975) + qnorm(.80)) * 3 * sqrt(2 / 20), 1)))

cat("\n== 12. Diagnostics of the within-pair difference models (Supplementary Table S3) ==\n")
# Residual normality: Shapiro-Wilk. Constant variance: Breusch-Pagan test, Koenker (studentized) version.
# Influence: leverage, studentized residuals, Cook's distance (threshold 4/n). Leave-one-pair-out refits.
bp_koenker <- function(m) { e2 <- resid(m)^2; aux <- lm(e2 ~ model.matrix(m)[, -1])
  pchisq(length(e2) * summary(aux)$r.squared, df = 1, lower.tail = FALSE) }
diag_m <- function(dat, form, lab) {
  m <- lm(form, data = dat); n <- nrow(dat); cd <- cooks.distance(m); ci0 <- confint(m)
  cat(sprintf("%s: intercept %s (95%% CI %s to %s) | Shapiro-Wilk p = %s | Breusch-Pagan p = %s | max |studentized residual| %s | max leverage %s | max Cook's D %s (pair %s; threshold 4/n = %s)\n",
              lab, f(coef(m)[1], 2), f(ci0[1, 1], 2), f(ci0[1, 2], 2), f(shapiro.test(resid(m))$p.value, 2), f(bp_koenker(m), 2),
              f(max(abs(rstudent(m))), 2), f(max(hatvalues(m)), 2), f(max(cd), 2), dat$pair[which.max(cd)], f(4 / n, 2)))
  loo <- t(sapply(seq_len(n), function(i) { mm <- lm(form, data = dat[-i, ]); ci <- confint(mm)
    c(pair = dat$pair[i], b0 = unname(coef(mm)[1]), lo = ci[1, 1], hi = ci[1, 2], b1 = unname(coef(mm)[2]), p1 = summary(mm)$coef[2, 4]) }))
  cat(sprintf("  leave-one-pair-out: intercept %s to %s; CI excludes zero in %d/%d fits | slope %s to %s; slope p < 0.05 in %d/%d fits\n",
              f(min(loo[, "b0"]), 2), f(max(loo[, "b0"]), 2), sum(loo[, "hi"] < 0 | loo[, "lo"] > 0), n,
              f(min(loo[, "b1"]), 2), f(max(loo[, "b1"]), 2), sum(loo[, "p1"] < 0.05), n))
  for (k in which(cd > 4 / n)) cat(sprintf("  without pair %s (Cook's D %s): intercept %s (95%% CI %s to %s)\n",
                                           loo[k, "pair"], f(cd[k], 2), f(loo[k, "b0"], 2), f(loo[k, "lo"], 2), f(loo[k, "hi"], 2)))
  invisible(loo) }
loo_sdmt <- diag_m(P17, dms ~ dsdmt, "ΔSDMT (17 pairs)")
loo_time <- diag_m(P,   dms ~ dlt,   "Δlog(response time) (20 pairs)")

cat("\n")
print(sessionInfo()[c("R.version", "platform")]$R.version$version.string)
cat("readxl", as.character(packageVersion("readxl")), "| pROC", as.character(packageVersion("pROC")), "| boot", as.character(packageVersion("boot")), "\n")
cat("\nDone.\n")
