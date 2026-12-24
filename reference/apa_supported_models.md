# Model classes and other objects that apa7 makes tables for

Lists the classes of models and other objects that apa7's table
functions accept, as
[`insight::supported_models()`](https://easystats.github.io/insight/reference/is_model_supported.html)
does for the easystats packages. Use it to check whether apa7 makes a
table for a model before reporting it.

## Usage

``` r
apa_supported_models()
```

## Value

a tibble with one row for each class and function:

- `class`: the first class of the object (`class(fit)[1]`)

- `apa_function`: the apa7 function that takes it

- `method`: the class of the method that makes the table (e.g., `merMod`
  for `lmerMod` models), or `NA` for objects that are not models

- `supported`: `TRUE` if the function makes a table, `FALSE` if it stops
  with an error

- `note`: limits of the support, or why a class is not supported

## Details

The list of models comes from the record of the classes each table
method was checked for, so it changes with the code:

1.  Each
    [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md),
    [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md),
    and
    [`apa_anova()`](https://wjschne.github.io/apa7/reference/apa_anova.md)
    method lists the classes it was tested with. A model of another
    class that inherits a method still gets a table, with a warning that
    its class has not been checked; those classes are not listed.

2.  Classes that a method was checked for but that stop with an error
    pointing to another function (e.g., `glm` models in
    [`apa_anova()`](https://wjschne.github.io/apa7/reference/apa_anova.md)),
    and classes known to get a wrong table from a method they inherit,
    are listed with `supported = FALSE` and the reason in `note`.

3.  Objects that are not models but that table functions take (e.g.,
    `htest` objects in
    [`apa_htest()`](https://wjschne.github.io/apa7/reference/apa_htest.md),
    [`psych::fa()`](https://rdrr.io/pkg/psych/man/fa.html) results in
    [`apa_loadings()`](https://wjschne.github.io/apa7/reference/apa_loadings.md),
    and
    [`modelbased::estimate_means()`](https://easystats.github.io/modelbased/reference/estimate_means.html)
    or
    [`emmeans::emmeans()`](https://rvlenth.github.io/emmeans/reference/emmeans.html)
    output in
    [`apa_means()`](https://wjschne.github.io/apa7/reference/apa_means.md))
    are added with `method = NA`.

Lists of models are accepted wherever their models are
([`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
and
[`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md)).
[`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md)
compares models of the classes listed for
[`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md).
[`apa_means()`](https://wjschne.github.io/apa7/reference/apa_means.md),
[`apa_contrasts()`](https://wjschne.github.io/apa7/reference/apa_means.md),
and
[`apa_slopes()`](https://wjschne.github.io/apa7/reference/apa_means.md)
take the models that the modelbased package supports, apart from
Bayesian models;
[`apa_collinearity()`](https://wjschne.github.io/apa7/reference/apa_collinearity.md)
takes the models that
[`performance::check_collinearity()`](https://easystats.github.io/performance/reference/check_collinearity.html)
supports. Data frames, which
[`apa_descriptives()`](https://wjschne.github.io/apa7/reference/apa_descriptives.md),
[`apa_cor()`](https://wjschne.github.io/apa7/reference/apa_cor.md),
[`apa_chisq()`](https://wjschne.github.io/apa7/reference/apa_chisq.md),
[`apa_htest()`](https://wjschne.github.io/apa7/reference/apa_htest.md),
[`apa_reliability()`](https://wjschne.github.io/apa7/reference/apa_reliability.md),
and
[`apa_n_factors()`](https://wjschne.github.io/apa7/reference/apa_n_factors.md)
take, are not listed.

## See also

[`insight::supported_models()`](https://easystats.github.io/insight/reference/is_model_supported.html)
and
[`parameters::supported_models()`](https://easystats.github.io/insight/reference/is_model_supported.html)
for the easystats packages, whose output
[`apa_format_columns()`](https://wjschne.github.io/apa7/reference/apa_format_columns.md)
and
[`apa_flextable()`](https://wjschne.github.io/apa7/reference/apa_flextable.md)
can display.

## Examples

``` r
models <- apa_supported_models()
models
#> # A tibble: 178 × 5
#>    class     apa_function    method    supported note 
#>    <chr>     <chr>           <chr>     <lgl>     <chr>
#>  1 afex_aov  apa_anova       afex_aov  TRUE      NA   
#>  2 afex_aov  apa_parameters  aov       TRUE      NA   
#>  3 anova     apa_anova       anova     TRUE      NA   
#>  4 Anova.mlm apa_anova       Anova.mlm TRUE      NA   
#>  5 aov       apa_anova       lm        TRUE      NA   
#>  6 aov       apa_parameters  aov       TRUE      NA   
#>  7 aov       apa_performance lm        TRUE      NA   
#>  8 aovlist   apa_anova       aovlist   TRUE      NA   
#>  9 aovlist   apa_parameters  aov       TRUE      NA   
#> 10 bam       apa_parameters  gam       TRUE      NA   
#> # ℹ 168 more rows

# Is a class supported, and by which functions?
models[models$class == "lmerMod", ]
#> # A tibble: 3 × 5
#>   class   apa_function    method supported note 
#>   <chr>   <chr>           <chr>  <lgl>     <chr>
#> 1 lmerMod apa_anova       merMod TRUE      NA   
#> 2 lmerMod apa_parameters  merMod TRUE      NA   
#> 3 lmerMod apa_performance merMod TRUE      NA   

# Classes with a coefficient table
unique(models$class[models$apa_function == "apa_parameters" & models$supported])
#>  [1] "afex_aov"          "aov"               "aovlist"          
#>  [4] "bam"               "betareg"           "brmsfit"          
#>  [7] "censReg"           "clm"               "clmm"             
#> [10] "clogit"            "coxme"             "coxph"            
#> [13] "coxph.penal"       "coxph_weightit"    "fixest"           
#> [16] "fixest_multi"      "gam"               "gee"              
#> [19] "geeglm"            "glm"               "glm_weightit"     
#> [22] "glmerMod"          "glmmTMB"           "glmrob"           
#> [25] "gls"               "hurdle"            "ivreg"            
#> [28] "lavaan"            "lm"                "lm_robust"        
#> [31] "lme"               "lmerMod"           "lmerModLmerTest"  
#> [34] "lmrob"             "logistf"           "lrm"              
#> [37] "manova"            "mediate"           "medsens"          
#> [40] "mipo"              "mira"              "mixed"            
#> [43] "mlm"               "multinom"          "multinom_weightit"
#> [46] "negbin"            "ols"               "ordinal_weightit" 
#> [49] "orm"               "plm"               "polr"             
#> [52] "psm"               "rlm"               "rlmerMod"         
#> [55] "rma.mv"            "rma.uni"           "rq"               
#> [58] "rqs"               "stanreg"           "survreg"          
#> [61] "svrepcoxph"        "svrepglm"          "svycoxph"         
#> [64] "svyglm"            "svyolr"            "tobit"            
#> [67] "vglm"              "zeroinfl"         
```
