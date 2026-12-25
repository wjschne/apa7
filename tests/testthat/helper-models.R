# Example models of every class that lists of models support, for the checks in
# helper-model-checks.R and for dev/snapshots.R. Each example is a smaller and
# a larger model of one class, fit on data shipped with R or the model's
# package. A new model class gets an example here (TEST-8).

#' @param name name of the example
#' @param pkgs packages that it needs
#' @param fit function that returns a list of the smaller and the larger model
#' @param class the first class of the models, as in `checked_model_classes`
model_example <- function(name, pkgs, fit, class = sub("-.*$", "", name)) {
  list(name = name, pkgs = pkgs, fit = fit, class = class)
}

# A data set of a package, whether or not the package exports it
pkg_data <- function(name, package) {
  e <- new.env()
  utils::data(list = name, package = package, envir = e)
  e[[name]]
}

survey_design <- function() {
  utils::data(api, package = "survey", envir = e <- new.env())
  survey::svydesign(id = ~1, strata = ~stype, weights = ~pw, data = e$apistrat, fpc = ~fpc)
}

model_examples <- list(
  model_example("lm", character(0), \() list(
    lm(mpg ~ wt, mtcars),
    lm(mpg ~ wt + hp, mtcars)
  )),
  model_example("glm-binomial", character(0), \() list(
    glm(am ~ wt, binomial, mtcars),
    glm(am ~ wt + hp, binomial, mtcars)
  )),
  model_example("glm-gamma", character(0), \() list(
    glm(mpg ~ wt, Gamma("log"), mtcars),
    glm(mpg ~ wt + hp, Gamma("log"), mtcars)
  )),
  model_example("glm-poisson", character(0), \() list(
    glm(breaks ~ wool, poisson, warpbreaks),
    glm(breaks ~ wool + tension, poisson, warpbreaks)
  )),
  model_example("mlm", character(0), \() list(
    lm(cbind(mpg, disp) ~ wt, mtcars),
    lm(cbind(mpg, disp) ~ wt + hp, mtcars)
  )),
  model_example("polr", "MASS", \() list(
    MASS::polr(Sat ~ Infl, weights = Freq, data = MASS::housing, Hess = TRUE),
    MASS::polr(Sat ~ Infl + Type, weights = Freq, data = MASS::housing, Hess = TRUE)
  )),
  model_example("rlm", "MASS", \() list(
    MASS::rlm(stack.loss ~ Air.Flow, stackloss),
    MASS::rlm(stack.loss ~ Air.Flow + Water.Temp, stackloss)
  )),
  model_example("clm", "ordinal", \() list(
    ordinal::clm(rating ~ temp, data = ordinal::wine),
    ordinal::clm(rating ~ temp + contact, data = ordinal::wine)
  )),
  model_example("clmm", "ordinal", \() list(
    ordinal::clmm(rating ~ temp + (1 | judge), data = ordinal::wine),
    ordinal::clmm(rating ~ temp + contact + (1 | judge), data = ordinal::wine)
  )),
  model_example("multinom", "nnet", \() list(
    nnet::multinom(Species ~ Sepal.Length, iris, trace = FALSE),
    nnet::multinom(Species ~ Sepal.Length + Sepal.Width, iris, trace = FALSE)
  )),
  model_example("lmer", "lme4", \() list(
    lme4::lmer(Reaction ~ 1 + (1 | Subject), lme4::sleepstudy),
    lme4::lmer(Reaction ~ Days + (1 | Subject), lme4::sleepstudy)
  ), class = "lmerMod"),
  # Fixed effects in both, and the tests with other standard errors
  model_example("lmer-fixed", "lme4", \() list(
    lme4::lmer(Reaction ~ Days + (1 | Subject), lme4::sleepstudy),
    lme4::lmer(Reaction ~ Days + I(Days^2) + (1 | Subject), lme4::sleepstudy)
  ), class = "lmerMod"),
  model_example("glmer", "lme4", \() list(
    lme4::glmer(cbind(incidence, size - incidence) ~ 1 + (1 | herd), lme4::cbpp, binomial),
    lme4::glmer(cbind(incidence, size - incidence) ~ period + (1 | herd), lme4::cbpp, binomial)
  ), class = "glmerMod"),
  model_example("glmmTMB", "glmmTMB", \() list(
    glmmTMB::glmmTMB(Reaction ~ 1 + (1 | Subject), lme4::sleepstudy),
    glmmTMB::glmmTMB(Reaction ~ Days + (1 | Subject), lme4::sleepstudy)
  )),
  model_example("lme", "nlme", \() list(
    nlme::lme(distance ~ 1, random = ~ 1 | Subject, data = nlme::Orthodont),
    nlme::lme(distance ~ age, random = ~ 1 | Subject, data = nlme::Orthodont)
  )),
  model_example("gls", "nlme", \() list(
    nlme::gls(follicles ~ 1, nlme::Ovary, correlation = nlme::corAR1(form = ~ 1 | Mare)),
    nlme::gls(follicles ~ sin(2 * pi * Time), nlme::Ovary, correlation = nlme::corAR1(form = ~ 1 | Mare))
  )),
  model_example("gam", "mgcv", \() list(
    mgcv::gam(mpg ~ s(wt, k = 5), data = mtcars),
    mgcv::gam(mpg ~ s(wt, k = 5) + s(hp, k = 5), data = mtcars)
  )),
  model_example("betareg", "betareg", \() {
    d <- pkg_data("GasolineYield", "betareg")
    list(betareg::betareg(yield ~ temp, d), betareg::betareg(yield ~ temp + pressure, d))
  }),
  model_example("coxph", "survival", \() list(
    survival::coxph(survival::Surv(time, status) ~ age, survival::lung),
    survival::coxph(survival::Surv(time, status) ~ age + sex, survival::lung)
  )),
  model_example("survreg", "survival", \() list(
    survival::survreg(survival::Surv(time, status) ~ age, survival::lung),
    survival::survreg(survival::Surv(time, status) ~ age + sex, survival::lung)
  )),
  # (clogit() calls coxph() without its namespace)
  model_example("clogit", "survival", \() {
    library(survival)
    list(
      clogit(case ~ spontaneous + strata(stratum), data = infert),
      clogit(case ~ spontaneous + induced + strata(stratum), data = infert)
    )
  }),
  model_example("tobit", "AER", \() {
    d <- pkg_data("Affairs", "AER")
    list(AER::tobit(affairs ~ age, data = d), AER::tobit(affairs ~ age + yearsmarried, data = d))
  }),
  model_example("zeroinfl", "pscl", \() list(
    pscl::zeroinfl(art ~ fem, pscl::bioChemists),
    pscl::zeroinfl(art ~ fem + ment, pscl::bioChemists)
  )),
  model_example("hurdle", "pscl", \() list(
    pscl::hurdle(art ~ fem, pscl::bioChemists),
    pscl::hurdle(art ~ fem + ment, pscl::bioChemists)
  )),
  model_example("rq", "quantreg", \() list(
    quantreg::rq(mpg ~ wt, tau = .5, data = mtcars),
    quantreg::rq(mpg ~ wt + hp, tau = .5, data = mtcars)
  )),
  model_example("lmrob", "robustbase", \() list(
    robustbase::lmrob(mpg ~ wt, mtcars),
    robustbase::lmrob(mpg ~ wt + hp, mtcars)
  )),
  model_example("glmrob", "robustbase", \() list(
    robustbase::glmrob(breaks ~ wool, poisson, warpbreaks),
    robustbase::glmrob(breaks ~ wool + tension, poisson, warpbreaks)
  )),
  model_example("geeglm", "geepack", \() list(
    geepack::geeglm(Weight ~ Time, id = Pig, data = geepack::dietox, corstr = "exchangeable"),
    geepack::geeglm(Weight ~ Time + Cu, id = Pig, data = geepack::dietox, corstr = "exchangeable")
  )),
  model_example("gee", "gee", \() {
    d <- geepack::dietox
    utils::capture.output(m <- list(
      gee::gee(Weight ~ Time, id = Pig, data = d, corstr = "exchangeable"),
      gee::gee(Weight ~ Time + Cu, id = Pig, data = d, corstr = "exchangeable")
    ))
    m
  }),
  model_example("svyglm", "survey", \() {
    des <- survey_design()
    list(survey::svyglm(api00 ~ ell, des), survey::svyglm(api00 ~ ell + meals, des))
  }),
  model_example("svyglm-binomial", "survey", \() {
    des <- survey_design()
    list(
      survey::svyglm(I(sch.wide == "Yes") ~ ell, des, family = quasibinomial),
      survey::svyglm(I(sch.wide == "Yes") ~ ell + meals, des, family = quasibinomial)
    )
  }),
  model_example("svyolr", "survey", \() {
    utils::data(api, package = "survey", envir = e <- new.env())
    d <- e$apistrat
    d$mealcat <- cut(d$meals, c(-1, 25, 50, 100), labels = c("low", "middle", "high"), ordered_result = TRUE)
    des <- survey::svydesign(id = ~1, strata = ~stype, weights = ~pw, data = d, fpc = ~fpc)
    list(survey::svyolr(mealcat ~ avg.ed, des), survey::svyolr(mealcat ~ avg.ed + mobility, des))
  }),
  model_example("svycoxph", c("survey", "survival"), \() {
    des <- survey::svydesign(id = ~1, weights = ~w, data = transform(survival::lung, w = 1 + sex / 2))
    list(
      survey::svycoxph(survival::Surv(time, status) ~ age, design = des),
      survey::svycoxph(survival::Surv(time, status) ~ age + sex, design = des)
    )
  }),
  model_example("plm", "plm", \() {
    d <- pkg_data("Grunfeld", "plm")
    list(
      plm::plm(inv ~ value, d, model = "within", index = c("firm", "year")),
      plm::plm(inv ~ value + capital, d, model = "within", index = c("firm", "year"))
    )
  }),
  model_example("rma", c("metafor", "metadat"), \() {
    d <- metafor::escalc("RR", ai = tpos, bi = tneg, ci = cpos, di = cneg, data = pkg_data("dat.bcg", "metadat"))
    list(metafor::rma(yi, vi, data = d), metafor::rma(yi, vi, mods = ~ablat, data = d))
  }, class = "rma.uni"),
  model_example("rma.mv", c("metafor", "metadat"), \() {
    d <- pkg_data("dat.konstantopoulos2011", "metadat")
    list(
      metafor::rma.mv(yi, vi, random = ~ 1 | district / school, data = d),
      metafor::rma.mv(yi, vi, mods = ~year, random = ~ 1 | district / school, data = d)
    )
  }),
  model_example("mira", "mice", \() {
    imp <- mice::mice(mice::nhanes2, m = 5, seed = 1, printFlag = FALSE)
    list(with(imp, lm(chl ~ age)), with(imp, lm(chl ~ age + bmi)))
  }),
  model_example("mira-glm", c("mice", "mitml"), \() {
    imp <- mice::mice(mice::nhanes2, m = 5, seed = 1, printFlag = FALSE)
    list(with(imp, glm(hyp ~ bmi, family = binomial)), with(imp, glm(hyp ~ bmi + chl, family = binomial)))
  }),
  # Data sets that differ in a few values, as imputed data sets do
  model_example("mira-lmer", c("mice", "lme4", "pbkrtest"), \() {
    imputed <- lapply(1:4, \(i) {
      d <- lme4::sleepstudy
      d$Reaction[seq(3, 180, 9)] <- d$Reaction[seq(3, 180, 9)] + stats::rnorm(20, 0, 25)
      d$Hours <- rep(c(6, 7, 9, 8, 5), 36)
      d
    })
    pool <- function(f) {
      mice::as.mira(lapply(imputed, \(d) {
        environment(f) <- environment()
        lme4::lmer(f, data = d)
      }))
    }
    list(pool(Reaction ~ Days + (1 | Subject)), pool(Reaction ~ Days + Hours + (1 | Subject)))
  }),
  model_example("stanreg", c("rstanarm", "loo"), \() list(
    rstanarm::stan_glm(mpg ~ wt, data = mtcars, chains = 2, iter = 1000, refresh = 0, seed = 1),
    rstanarm::stan_glm(mpg ~ wt + hp, data = mtcars, chains = 2, iter = 1000, refresh = 0, seed = 1)
  )),
  model_example("weightit", c("WeightIt", "cobalt"), \() {
    d <- pkg_data("lalonde", "cobalt")
    d$employed <- as.integer(d$re78 > 0)
    w <- WeightIt::weightit(treat ~ age + educ, data = d, estimand = "ATT")
    list(
      WeightIt::glm_weightit(employed ~ treat, data = d, weightit = w, family = binomial),
      WeightIt::glm_weightit(employed ~ treat + age, data = d, weightit = w, family = binomial)
    )
  }, class = "glm_weightit"),
  model_example("ivreg", "ivreg", \() {
    d <- pkg_data("SchoolingReturns", "ivreg")
    list(
      ivreg::ivreg(log(wage) ~ education | nearcollege, data = d),
      ivreg::ivreg(log(wage) ~ education + experience | nearcollege + experience, data = d)
    )
  }),
  model_example("fixest", "fixest", \() list(
    fixest::feols(mpg ~ wt | cyl, mtcars),
    fixest::feols(mpg ~ wt + hp | cyl, mtcars)
  )),
  model_example("fixest-poisson", "fixest", \() list(
    fixest::fepois(breaks ~ wool, warpbreaks),
    fixest::fepois(breaks ~ wool + tension, warpbreaks)
  )),
  model_example("lm_robust", "estimatr", \() list(
    estimatr::lm_robust(mpg ~ wt, mtcars),
    estimatr::lm_robust(mpg ~ wt + hp, mtcars)
  )),
  model_example("logistf", "logistf", \() list(
    logistf::logistf(am ~ wt, mtcars),
    logistf::logistf(am ~ wt + hp, mtcars)
  )),
  model_example("coxme", "coxme", \() list(
    coxme::coxme(survival::Surv(time, status) ~ age + (1 | inst), survival::lung),
    coxme::coxme(survival::Surv(time, status) ~ age + sex + (1 | inst), survival::lung)
  )),
  model_example("rms-ols", "rms", \() list(
    rms::ols(mpg ~ wt, mtcars),
    rms::ols(mpg ~ wt + hp, mtcars)
  ), class = "ols"),
  model_example("rlmer", "robustlmm", \() list(
    robustlmm::rlmer(Reaction ~ 1 + (1 | Subject), lme4::sleepstudy),
    robustlmm::rlmer(Reaction ~ Days + (1 | Subject), lme4::sleepstudy)
  ), class = "rlmerMod"),
  # Classes that share the method of another (they are checked, but have no
  # kind of their own in lists)
  model_example("negbin", "MASS", \() list(
    MASS::glm.nb(Days ~ Sex, MASS::quine),
    MASS::glm.nb(Days ~ Sex + Age, MASS::quine)
  )),
  model_example("bam", "mgcv", \() list(
    mgcv::bam(mpg ~ s(wt, k = 5), data = mtcars),
    mgcv::bam(mpg ~ s(wt, k = 5) + s(hp, k = 5), data = mtcars)
  )),
  model_example("lmerTest", "lmerTest", \() list(
    lmerTest::lmer(Reaction ~ 1 + (1 | Subject), lme4::sleepstudy),
    lmerTest::lmer(Reaction ~ Days + (1 | Subject), lme4::sleepstudy)
  ), class = "lmerModLmerTest"),
  model_example("rms-lrm", "rms", \() list(
    rms::lrm(am ~ qsec, mtcars),
    rms::lrm(am ~ qsec + hp, mtcars)
  ), class = "lrm")
)
names(model_examples) <- vapply(model_examples, \(e) e$name, "")
