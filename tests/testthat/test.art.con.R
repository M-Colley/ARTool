# Tests for art.con
#
# Author: lelkin
###############################################################################

library(testthat)
library(ARTool)

context("art.con")

# artlm.con tests if artlm.con and art.con match and if artlm.con and artlm are the
# same in the single-factor case (which of course by transitivity tests if art.con and artlm
# are the same in the single-factor case)

# Note: adjust method doesn't matter since t ratios don't get adjusted

test_that("art.con returns same result as ARTool.exe + JMP: no grouping term, two-factor model", {
    data(Higgins1990Table5, package = "ARTool")

    # run art without grouping term to use lm
    m = art(DryMatter ~ Moisture*Fertilizer, data = Higgins1990Table5)

    # single-factor contrasts
    expect_equal(
        summary(art.con(m, "Moisture"))$t,
        c(-7.400493839,-10.82021662,-4.862418335,-3.419722785,2.5380755044,5.9577982894),
        tolerance = 0.0001
    )

    # two-factor contrasts
    # compare "m1,f1 - m1,f2", "m1,f1 - m2,f1", and "m1,f1, m2,f2" to results from JMP.
    expect_equal(
        (summary(art.con(m, "Moisture:Fertilizer")) %>% filter(contrast %in% c("m1,f1 - m1,f2", "m1,f1 - m2,f1", "m1,f1 - m2,f2")) %>% select("t.ratio"))[[1]],
        c(-0.7886463535, -3.0362884611, -5.0079043449),
        tolerance = 0.0001
    )
})

test_that("art.con returns same result as ARTool.exe + JMP: no grouping term, three-factor model", {
    data(ElkinABC, package = "ARTool")

    m = art(Y ~ A*B*C, data = ElkinABC)

    # single-factor contrasts
    expect_equal(
        summary(art.con(m, "A"))$t,
        c(-5.772),
        tolerance = 0.0001
    )

    # two-factor contrasts
    # compare "A1,B1 - A1,B2", "A1,B1 - A2,B1", and "A1,B1, A2,B2" to results from JMP.
    expect_equal(
        (summary(art.con(m, "A:B")) %>% filter(contrast %in% c("A1,B1 - A1,B2", "A1,B1 - A2,B1", "A1,B1 - A2,B2")) %>% select("t.ratio"))[[1]],
        c(-0.022614705, -4.6247071, -3.177366003),
        tolerance = 0.0001
    )

    # three-factor contrasts
    # compare "A1,B1,C1 - A1,B1,C2", "A1,B1,C1 - A1,B2,C2", and "A1,B1,C1 - A2,B2,C2" to results from JMP.
    expect_equal(
        (summary(art.con(m, "A:B:C")) %>% filter(contrast %in% c("A1,B1,C1 - A1,B1,C2", "A1,B1,C1 - A1,B2,C2", "A1,B1,C1 - A2,B2,C2")) %>% select("t.ratio"))[[1]],
        c(-2.060574615, -2.060574615, -2.007739368),
        tolerance = 0.0001
    )
})

test_that("art.con returns same result as ARTool.exe + JMP: with grouping term, two-factor model", {
    data(Higgins1990Table5, package = "ARTool")

    #run with grouping term to force lmer
    m = art(DryMatter ~ Moisture*Fertilizer + (1|Tray), data = Higgins1990Table5)

    # single-factor contrasts
    expect_equal(
        summary(art.con(m, "Moisture"))$t,
        c(-5.606839446, -8.197725544, -3.68391617, -2.590886098, 1.9229232756, 4.5138093733),
        tolerance = 0.0001
    )

    # two-factor contrasts
    # compare "m1,f1 - m1,f2", "m1,f1 - m2,f1", and "m1,f1, m2,f2" to results from JMP.
    expect_equal(
        (summary(art.con(m, "Moisture:Fertilizer")) %>% filter(contrast %in% c("m1,f1 - m1,f2", "m1,f1 - m2,f1", "m1,f1 - m2,f2")) %>% select("t.ratio"))[[1]],
        c(-1.107980814, -3.036288461, -5.007904345),
        tolerance = 0.0001
    )
})

test_that("art.con returns same result as ARTool.exe + JMP: with grouping term, three-factor model", {
    data(ElkinABC, package = "ARTool")

    m = art(Y ~ A*B*C + (1|S), data = ElkinABC)

    # single-factor contrasts
    expect_equal(
        summary(art.con(m, "A"))$t,
        c(-16.98),
        tolerance = 0.001
    )

    # two-factor contrasts
    # compare "A1,B1 - A1,B2", "A1,B1 - A2,B1", and "A1,B1, A2,B2" to results from JMP.
    expect_equal(
        (summary(art.con(m, "A:B")) %>% filter(contrast %in% c("A1,B1 - A1,B2", "A1,B1 - A2,B1", "A1,B1 - A2,B2")) %>% select("t.ratio"))[[1]],
        c(-0.072115146, -14.74754746, -10.13217808),
        tolerance = 0.0001
    )

    # three-factor contrasts
    # compare "A1,B1,C1 - A1,B1,C2", "A1,B1,C1 - A1,B2,C2", and "A1,B1,C1 - A2,B2,C2" to results from JMP.
    expect_equal(
        (summary(art.con(m, "A:B:C")) %>% filter(contrast %in% c("A1,B1,C1 - A1,B1,C2", "A1,B1,C1 - A1,B2,C2", "A1,B1,C1 - A2,B2,C2")) %>% select("t.ratio"))[[1]],
        c(-8.041788515, -8.041788515, -7.835588809),
        tolerance = 0.0001
    )
})

test_that("art.con returns same result as ARTool.exe + JMP: with error term, two-factor model", {
    data(Higgins1990Table5, package = "ARTool")

    #run art with Error term to force aov
    m = art(DryMatter ~ Moisture*Fertilizer + Error(Tray), data = Higgins1990Table5)

    # single-factor contrasts
    expect_equal(
        summary(art.con(m, "Moisture"))$t,
        c(-5.606839446, -8.197725544, -3.68391617, -2.590886098, 1.9229232756, 4.5138093733),
        tolerance = 0.0001
    )

    # two-factor contrasts
    # can't use Higgins Table 5 because it's unbalanced with respect to Moisture:Fertilizer
    data(ElkinAB, package = "ARTool")
    m = art(Y ~ A*B + Error(S), data = ElkinAB)

    # compare "A1,B1 - A1,B2", "A1,B1 - A2,B1", and "A1,B1, A2,B2" to results from JMP.
    expect_equal(
        (summary(art.con(m, "A:B")) %>% filter(contrast %in% c("A1,B1 - A1,B2", "A1,B1 - A2,B1", "A1,B1 - A2,B2")) %>% select("t.ratio"))[[1]],
        c(-0.487275267, -16.40493399, -20.7904114),
        tolerance = 0.0001
    )

})

test_that("art.con returns same result as ARTool.exe + JMP: with error term, two-factor model", {
    data(ElkinABC, package = "ARTool")

    m = art(Y ~ A*B*C + Error(S), data = ElkinABC)

    # single-factor contrasts
    expect_equal(
        summary(art.con(m, "A"))$t,
        c(-16.98),
        tolerance = 0.001
    )

    # two-factor contrasts
    # compare "A1,B1 - A1,B2", "A1,B1 - A2,B1", and "A1,B1, A2,B2" to results from JMP.
    expect_equal(
        (summary(art.con(m, "A:B")) %>% filter(contrast %in% c("A1,B1 - A1,B2", "A1,B1 - A2,B1", "A1,B1 - A2,B2")) %>% select("t.ratio"))[[1]],
        c(-0.072115146, -14.74754746, -10.13217808),
        tolerance = 0.0001
    )

    # three-factor contrasts
    # compare "A1,B1,C1 - A1,B1,C2", "A1,B1,C1 - A1,B2,C2", and "A1,B1,C1 - A2,B2,C2" to results from JMP.
    expect_equal(
        (summary(art.con(m, "A:B:C")) %>% filter(contrast %in% c("A1,B1,C1 - A1,B1,C2", "A1,B1,C1 - A1,B2,C2", "A1,B1,C1 - A2,B2,C2")) %>% select("t.ratio"))[[1]],
        c(-8.041788515, -8.041788515, -7.835588809),
        tolerance = 0.0001
    )
})

test_that("art.con character format and formula format are equivalent", {
    data(Higgins1990Table5, package = "ARTool")

    #run with grouping term to force lmer
    m = art(DryMatter ~ Moisture*Fertilizer + (1|Tray), data = Higgins1990Table5)

    # single-factor contrasts
    expect_equal(
        summary(art.con(m, "Moisture")),
        summary(art.con(m, ~Moisture))
    )

    # two-factor contrasts
    # compare "m1,f1 - m1,f2", "m1,f1 - m2,f1", and "m1,f1, m2,f2" to results from JMP.
    expect_equal(
        summary(art.con(m, "Moisture:Fertilizer")),
        summary(art.con(m, ~Moisture*Fertilizer))
    )
})

test_that("art.con interaction contrasts equivalent to artlm interaction contrasts",{
    data(Higgins1990Table5, package = "ARTool")

    m = art(DryMatter ~ Moisture*Fertilizer + (1|Tray), data = Higgins1990Table5)

    expect_equal(
        summary(art.con(m, "Moisture:Fertilizer", interaction=TRUE)),
        summary(contrast(emmeans(artlm(m, "Moisture:Fertilizer"), ~ Moisture:Fertilizer), method="pairwise", interaction=TRUE))
    )

    data(ElkinABC, package = "ARTool")

    m = art(Y ~ A*B*C, data = ElkinABC)
    expect_equal(
        summary(art.con(m, "A:B:C", interaction=TRUE)),
        summary(contrast(emmeans(artlm(m, "A:B:C"), ~ A:B:C), method="pairwise", interaction=TRUE))
    )
})

test_that("throws error if vector of strings used",{
    data(Higgins1990Table5, package = "ARTool")

    m = art(DryMatter ~ Moisture*Fertilizer + (1|Tray), data = Higgins1990Table5)
    expect_error(art.con(m, c("Moisture:Fertilizer", "Moisture")))
})

test_that("throws error if contrast string term has a space in it",{
    data(Higgins1990Table5, package = "ARTool")

    m = art(DryMatter ~ Moisture*Fertilizer + (1|Tray), data = Higgins1990Table5)
    expect_error(art.con(m, "Moisture: Fertilizer"))
    expect_error(art.con(m, "Moisture :Fertilizer"))
    expect_error(art.con(m, " Moisture:Fertilizer"))
})

test_that("throws error if there is a grouping or error term in string contrast formula",{
    data(Higgins1990Table5, package = "ARTool")

    m = art(DryMatter ~ Moisture*Fertilizer + (1|Tray), data = Higgins1990Table5)
    expect_error(art.con(m, "Moisture:Fertilizer+(1|Tray)"))
    expect_error(art.con(m, ~ Moisture*Fertilizer + (1|Tray)))

    m = art(DryMatter ~ Moisture*Fertilizer + Error(Tray), data = Higgins1990Table5)
    expect_error(art.con(m, "Moisture:Fertilizer+Error(Tray)"))
})

test_that("throws error if try to use : in formula version (i.e., not with string version)",{
    data(Higgins1990Table5, package = "ARTool")

    m = art(DryMatter ~ Moisture*Fertilizer + (1|Tray), data = Higgins1990Table5)
    expect_error(art.con(m, ~ Moisture:Fertilizer))
})

test_that("throws error if dependent variables in contrast formula",{
    data(Higgins1990Table5, package = "ARTool")

    m = art(DryMatter ~ Moisture*Fertilizer + (1|Tray), data = Higgins1990Table5)
    expect_error(art.con(m, ~ DryMatter))
    expect_error(art.con(m, DryMatter ~Moisture*Fertilizer))
})

test_that("throws error if model is not an ART model",{
    data(Higgins1990Table5, package = "ARTool")

    m = aov(DryMatter ~ Moisture*Fertilizer, data = Higgins1990Table5)
    expect_error(art.con(m, ~ Moisture*Fertilizer))
})

test_that("art.con interaction contrasts with within-subject variables in Error() match the grouping-term model", {
    # Error(S/(A*B)) names the within-subject variables. The ART-C model must replace them with the
    # concatenated variable in the error term too (Error(S/AB)); otherwise the estimates contradict
    # the data (2 x 2) or computing them fails (2 x 3). Error terms are not involved in aligning and
    # ranking, so with balanced data the estimates must equal those of the (1|S) model.
    data(ElkinAB, package = "ARTool")
    m.error = art(Y ~ A*B + Error(S/(A*B)), data = ElkinAB)
    m.lmer = art(Y ~ A*B + (1|S), data = ElkinAB)
    con.error = summary(suppressWarnings(art.con(m.error, "A:B", adjust = "none")))
    con.lmer = summary(art.con(m.lmer, "A:B", adjust = "none"))
    expect_equal(con.error$contrast, con.lmer$contrast)
    expect_equal(con.error$estimate, con.lmer$estimate, tolerance = 1e-8)

    # direction agrees with the cell means of the ranks
    ranks = rank(ElkinAB$Y)
    cell.means = tapply(ranks, list(ElkinAB$A, ElkinAB$B), mean)
    expect_equal(
        sign(con.error$estimate[con.error$contrast == "A1,B1 - A2,B1"]),
        sign(cell.means["A1", "B1"] - cell.means["A2", "B1"])
    )

    # 2 x 3 x 2: interaction contrasts of a pair of within-subject factors
    data(ElkinABC, package = "ARTool")
    m.error = art(Y ~ A*B*C + Error(S/(A*B*C)), data = ElkinABC)
    m.lmer = art(Y ~ A*B*C + (1|S), data = ElkinABC)
    for (term in c("A:B", "A:C", "B:C", "A:B:C")) {
        con.error = summary(suppressWarnings(art.con(m.error, term, adjust = "none")))
        con.lmer = summary(art.con(m.lmer, term, adjust = "none"))
        expect_equal(con.error$estimate, con.lmer$estimate, tolerance = 1e-8)
    }
})

test_that("art.con refuses interaction contrasts mixing between- and within-subject variables with Error()", {
    data(Higgins1990Table5, package = "ARTool")
    m = art(DryMatter ~ Moisture*Fertilizer + Error(Tray), data = Higgins1990Table5)
    expect_error(art.con(m, "Moisture:Fertilizer"), "between-Tray variables \\(Moisture\\)")
    m = art(DryMatter ~ Moisture*Fertilizer + Error(Tray/Fertilizer), data = Higgins1990Table5)
    expect_error(art.con(m, "Moisture:Fertilizer"), "\\(1\\|Tray\\)")
    # single-factor contrasts on the same model are unaffected
    expect_error(art.con(m, "Moisture"), NA)
})

test_that("art.con interaction contrasts of between-subject variables with Error() match the grouping-term model", {
    set.seed(5)
    df = expand.grid(S = factor(1:24), W = factor(c("W1", "W2")))
    df$G = factor(rep(c("G1", "G2"), 12))[as.integer(df$S)]
    df$H = factor(rep(c("H1", "H1", "H2", "H2"), 6))[as.integer(df$S)]
    df$Y = exp(rnorm(nrow(df), (df$G == "G2") * (df$H == "H2") + rnorm(24)[df$S], 1))
    con.error = summary(suppressWarnings(art.con(art(Y ~ G*H*W + Error(S/W), data = df), "G:H", adjust = "none")))
    con.lmer = summary(art.con(art(Y ~ G*H*W + (1|S), data = df), "G:H", adjust = "none"))
    expect_equal(con.error$estimate, con.lmer$estimate, tolerance = 1e-8)
})
