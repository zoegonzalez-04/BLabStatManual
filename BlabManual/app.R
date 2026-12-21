## =============================================================================
# Behavioral Lab Statistics Handbook — Shiny App (OUTLINE)
# -----------------------------------------------------------------------------
# Structure:
#   1. Packages & setup
#   2. Handbook content (one list entry per model -> add new models here)
#   3. UI helpers (build a page for each model automatically)
#   4. UI
#   5. Server
#   6. Run app
#
# Each model page has the same 5 tabs:
#   When to use | Assumptions | R code | Interpreting output | Try it
#
# Run with:  shiny::runApp("path/to/folder")
# =============================================================================

# ---- 1. Packages & setup ----------------------------------------------------
library(shiny)
library(bslib)
# Add later as needed:
library(lme4)       # mixed models
library(emmeans)    # post-hoc comparisons
library(effectsize) 
library(DT)         # nicer tables


# ---- 2. Handbook content ----------------------------------------------------
# TODO: Fill in the text for each model. Markdown is supported in the text
# fields. To add a new model, copy one block and give it a unique id.

models <- list(
  
  ttest = list(
    title       = "t-tests",
    category    = "Comparing groups",
    what        = "
A t-test is a type of statistical test used to measure the difference between the mean/average of a numeric variable in up to two different samples.

In simple terms, the t-test tells you whether two groups really differ on some measure or if the difference between them could just be due to chance.

### How it works

The t-test produces a value known as a **t-statistic**. The basic calculation is seen below, with slight equational variations based on the type of t-test:

> t = (difference between the two group means) / the standard error (how much the data varies)

A big difference between groups and little variation gives a bigger t-statistic, which points to a difference that is probably real and not due to random chance. We can quantify this probability by using the t-statistic to calculate our p-value.

Additionally, when using a t-test, it is typical to calculate a Cohen's d, which is a measure of effect size. While the p-values tells you if there is a statistically signifcant difference between groups, the effect size tells you how big or meaningful this difference is. 

### Types of t-tests

There are three typical types of t-tests:

**One-sample t-test:** When you have data from a <b>single group</b> and you want to compare the mean of a variable in that group to a fixed population value. For example, say you are a teacher and you collect SAT scores from the students in your class. You want to know if your students' scores are significantly different from the national average SAT score. You would conduct a one-sample t-test to compare the mean SAT score of your class to the national average score.

**Independent (two) sample t-test:** When you have data from <b>two independent samples</b> and you want to compare the mean of a variable between these two groups. For example, you have one sample of students who took an SAT prep course and one sample of students who did not. You want to see if the students in the prep course got significantly different scores than those who did not. You would conduct a two-sample t-test to compare the average score from group 1 and the average score from group 2 to see if they are statistically different.

**Paired (two) sample t-test:** When you have data from two samples and an observation from <b>one sample is paired with an observation from the other sample</b>. For example, you measure SAT scores of students in your class, then have them take a prep course and retake the SAT afterward. Thus, you now have two samples of scores (pre and post) that are paired within the individual students. You would use a paired sample t-test to see if the pre-test scores are significantly different from the post-test scores.

### One-tailed vs. two-tailed

A t-test can be one-tailed or two-tailed:

- **Two-tailed (the default):** You want to know whether the groups differ in either direction. Ex. Does group A differ from group B (no specific direction)?
- **One-tailed:** You want to know if the groups differ in a specific predicted direction. Ex. Is group A higher than group B (a specific direction)?
",
    assumptions = "
**To use a t-test on your data, there are a few assumptions to check first:** 

- **There is only one variable of interest.**
    - Unlike other tests where you can test the relationship between multiple variables, t-tests can only compare differences in one variable.
- **The variable of interest is a continuous numeric variable.**
    - Since the test needs to compute a numeric average for each sample, the variable cannot be categorical, nor should it be binary (0/1, yes/no).
    - An ordinal/discrete numeric variable (such as a 7-point Likert scale) can be treated as continuous, thus a numeric average can be computed.
- **The data in each sample are roughly normally distributed (follow a bell shape).**
    - Due to the central limit theorem, if you have a large enough sample size (typically larger than 30), this assumption should automatically be met.
    - To do a visual check of the distribution, create a histogram or Q-Q plot of the data first (`hist()`, `qqnorm()`). This is especially important when the sample size is small (n <30).
    - The Shapiro-Wilk test (shapiro.test()) and Kolmogorov-Smirnov test (ks.test()) will assess normality.
    - If normality is not met, use a Wilcoxon / Mann-Whitney test (`wilcox.test()`), which compares groups without assuming normality.
- **The two samples (if doing an independent t-test) have equal variances, or similar spread.**
    - This is usually not an issue since the default t-test in R is Welch's t-test, which does not require an assumption of equal variances. So typically, you do not need to check this assumption.
    - If you are not using R, check what the default assumptions are for that program first.
    - You can formally test for equality of variances using Levene's test (`car::leveneTest()`)
",
    code        = "
Here is some sample code to run an independent and paired samples t-test:

```r
# Independent samples (Welch by default)
t.test(dv ~ condition, data = df)

# Paired samples
t.test(df$pre, df$post, paired = TRUE)

# Effect size
effectsize::cohens_d(dv ~ condition, data = df)
```

Here is an example of the code with the R dataset named **chickwts**. This example runs a t-test compares the average weight of chickens on a diet of horsebean compared to a diet of linseed. The results from this example are on the next tab with an example write up. 
```r
sub_chickwts <- subset(chickwts, feed %in% c('horsebean', 'linseed'))
t.test(weight ~ feed, data = sub_chickwts)
effectsize::cohens_d(weight ~ feed, data = sub_chickwts)
```
",
    example     = "
sub_chickwts <- subset(chickwts, feed %in% c('horsebean', 'linseed'))
t.test(weight ~ feed, data = sub_chickwts)
effectsize::cohens_d(weight ~ feed, data = sub_chickwts)
",
    interpret   = "
##### Example write-up

A Welch's independent-samples t-test was conducted to compare the weight of chicks fed a horsebean diet with that of chicks fed a linseed diet. Chicks on the horsebean diet (*M* = 160.20 g, *SD* = 38.63) weighed significantly less than chicks on the linseed diet (*M* = 218.75 g, *SD* = 52.24), *t*(19.77) = -3.02, *p* = .007, *d* = -1.26.

##### Breaking down the write-up

**M and SD** are the mean and standard deviation of each group. Just from these numbers, we can see that chicks on the horsebean diet weighed much less on average than chicks on the linseed diet. The t-test tells us whether that difference is statistically significant, or if it could be realisitically due to chance.

**t = -3.02** is the t-statistic. It is negative because t.test subtracts the second group's mean from the first (horsebean - linseed), and the horsebean group is smaller.

**(19.77)** is the degrees of freedom (df in the output). In simple terms, it reflects how many values are free to vary when estimating a statistic, and it depends mostly on sample size. Generally, it is not super important to interpret on your own, but you do need to report it, as shown above.

**p = .007** is the p-value. It tells us how likely we would be to see a difference this large (or larger) if there were truly no difference between the groups (the null hypothesis). In the social sciences, we typically reject the null hypothesis when p < .05. Because p = .007, the difference between the groups is statistically significant, and we can reject the null.

**d = -1.26** is Cohen's d, the effect size. While the p-value tells us whether there is a difference, Cohen's d tells us how big that difference is. As a general rule of thumb (using the absolute value), 0.2 is a small effect, 0.5 is medium, and 0.8 is large. With d = -1.26, this is a very large effect."
  ),
  
  anova = list(
    title       = "ANOVA",
    category    = "Comparing groups",
    what        = "
ANOVA (analysis of variance) is a type of statistical test used to measure the difference between the mean/average of a numeric variable in more than two samples.

An ANOVA tells you whether at least one of the groups is significantly different from the others.

### How it works

In simple terms, an ANOVA compares the variance in the data between the groups to the variance within the groups. From this, an **F-statistic** is calculated:

> F = mean square between / mean square within

Thus, if F ≈ 1, this means that the difference between the groups is approximately the same as the typical variance within the groups themselves. Therefore, any difference between groups is likely due to random chance and does not reflect any meaningful distinction.

A larger F-statistic means that the variation between the groups is larger than the variation within the groups, pointing to a potentially significant difference between the group means.

Similarly to the t-test, the F-statistic has a corresponding F distribution, which is used to find the associated p-value and determine whether the groups' differences are statistically significant.

### Types of ANOVA

There are multiple different types of ANOVA tests. The following cover the majority of the tests:

**One-way ANOVA:** The most typical ANOVA, which compares means of a continuous dependent variable across <b>three or more groups by one categorical independent variable</b>. For example, you want to compare test scores from students who studied for 5 hours, 10 hours, or not at all. The test score is a continuous dependent variable and the time studied is your categorical independent variable.

**Two-way ANOVA:** Compares the effect of <b>two categorical independent variables</b> on the outcome of one continuous dependent variable. For example, you want to examine how talk therapy vs. hypnosis and exercising vs. not exercising impact depression scores, both independently and combined. Type of therapy and exercise are the two categorical independent variables, and depression score is the continuous dependent variable.

- In this type of ANOVA, you will get results for both a **main effect** (the effect of either one of the independent variables on their own) and an **interaction effect** (whether the effect of one independent variable depends on the level of the other).
- In a two-way ANOVA as described above, you would have four different groups since you have two categorical factors each with 2 levels (2 x 2):
    - People who received talk therapy and exercised
    - People who received talk therapy and did not exercise
    - People who received hypnosis and exercised
    - People who received hypnosis and did not exercise

**Factorial ANOVA:** A two-way ANOVA is one example of a factorial ANOVA. The same idea can be expanded to <b>multiple different categorical factors with different levels</b>. If you have three categorical variables each with 2 levels, it's a 2 x 2 x 2 factorial. If you have two variables, one with 3 levels and one with 2 levels, it's a 3 x 2 factorial design. The number of experimental groups comes from multiplying the number of levels of each factor together (e.g., a 2 x 2 x 2 design will have 8 unique groups).

**Repeated Measures (Within-Subjects) ANOVA:** Compares means of a continuous dependent variable for the <b>same sample over three or more conditions or time points</b>. For example, you want to test the average mile time for a group of runners under three types of energy drinks. The sample, the group of runners, is the same, but they are being measured in three separate conditions.

**Mixed-Model (Within-Between) ANOVA:** This test combines <b>at least one between-subjects factor with at least one within-subjects factor</b> on a continuous dependent variable. For example, you want to test the success of an SAT prep course in two different cities by comparing pre-program, mid-program, and post-program scores. The city the participant is in is a between-subjects factor, as each student belongs to one of two cities. The time (pre, mid, and post) factor is the within-subjects factor, as the same students are measured at 3 separate points.

**ANCOVA (Analysis of Covariance):** This test compares means between groups on a continuous outcome while <b>controlling for another variable (covariate)</b>. Controlling for a covariate helps you better isolate an effect between the independent and dependent variable. For example, you want to compare the effectiveness of three different medicines while controlling for a person's baseline severity of symptoms.

**MANOVA (Multivariate Analysis of Variance):** Tests whether two or more groups differ across <b>more than one continuous dependent variable</b>. While the other types of ANOVAs have one continuous outcome, a MANOVA allows you to test differences on more than one while incorporating the covariance between these dependent variables (their relationship to one another). For example, you want to compare the effectiveness of three different medicines on both weight loss and blood cholesterol levels. Thus, you are comparing means across groups (medicines) and multiple outcomes (weight and cholesterol).

**MANCOVA (Multivariate Analysis of Covariance):** An extension of the ANCOVA, but with more than one continuous dependent variable. In other words, a MANCOVA tests whether two or more groups differ across <b>more than one continuous dependent variable, while controlling for a covariate</b>. For example, you want to compare the effectiveness of three different medicines on both weight loss and blood cholesterol levels while controlling for baseline weight.

### Post hoc tests

Since the results of an ANOVA only tell you if one or more groups differ from the others, if the initial results of the ANOVA come back as statistically significant (p < .05), it is important to then do a **post hoc test**. The post hoc test tells you specifically <b>how</b> the groups differ, aka which groups differ from which and in what direction.

- In R, the go-to standard post hoc test is **Tukey's HSD** (`TukeyHSD()`). Tukey's HSD compares every possible pair of group means to help you pinpoint which specific groups differ from each other and the direction of this difference.
",
    assumptions = "
**To use an ANOVA, there are a few assumptions to check first:**

- **Your independent variables are categorical.**
    - They should not be continuous variables themselves. If this is the case, a linear regression is more suitable.
- **The dependent variables are continuous (numeric).**
- **The continuous dependent variable is roughly normally distributed within each group.**
    - Since ANOVA tests rely on comparing group means of the dependent variable, it is assumed that the distribution of observations within each group is normally distributed around these group means.
    - Similarly to t-tests, you can check this assumption by creating a histogram or Q-Q plot (`hist()`, `qqnorm()`).
- **The observations in the sample are independent from each other (for most types of ANOVAs).**
    - This assumption does not apply in the same way to repeated measures ANOVAs, as the observations are purposely paired within subjects.
- **The different groups have equal variances (homoscedasticity).**
    - You can formally test this assumption in R using Levene's test (`car::leveneTest()`), which performs a hypothesis test on the assumption that variances between groups are the same. If p < .05, homoscedasticity is violated.
",
    code        = '
fit <- aov(dv ~ factorA * factorB, data = df)
summary(fit)
emmeans::emmeans(fit, pairwise ~ factorA)',
    interpret   = "TODO: F, df, p, partial eta-squared, post-hoc tests."
  ),
  
  chisq = list(
    title       = "Chi-square",
    category    = "Categorical outcomes",
    when        = "TODO: Test association between two categorical variables.",
    assumptions = c("TODO: Expected counts >= 5 per cell"),
    code        = 'chisq.test(table(df$condition, df$choice))',
    interpret   = "TODO"
  ),
  
  correlation = list(
    title       = "Correlation",
    category    = "Relationships",
    when        = "TODO",
    assumptions = c("TODO"),
    code        = 'cor.test(df$x, df$y, method = "pearson")',
    interpret   = "TODO"
  ),
  
  linreg = list(
    title       = "Linear regression",
    category    = "Relationships",
    when        = "Predict a continuous DV from one or more predictors.",
    assumptions = c("Linearity", "Independence", "Homoscedasticity",
                    "Normally distributed residuals", "No severe multicollinearity"),
    code        = '
fit <- lm(dv ~ x1 + x2, data = df)
summary(fit)
plot(fit)  # diagnostic plots',
    interpret   = "TODO: Coefficients, SEs, p-values, R-squared."
  ),
  
  logreg = list(
    title       = "Logistic regression",
    category    = "Categorical outcomes",
    when        = "TODO: Binary DV (e.g., chose option A: yes/no).",
    assumptions = c("TODO"),
    code        = '
fit <- glm(choice ~ condition, data = df, family = binomial)
summary(fit)
exp(coef(fit))  # odds ratios',
    interpret   = "TODO: Log-odds vs. odds ratios."
  ),
  
  mixed = list(
    title       = "Mixed-effects models",
    category    = "Repeated measures / nested data",
    when        = "TODO: Multiple observations per participant or stimulus.",
    assumptions = c("TODO"),
    code        = '
library(lme4)
fit <- lmer(dv ~ condition + (1 | participant), data = df)
summary(fit)',
    interpret   = "TODO"
  ),
  
  modmed = list(
    title       = "Moderation & mediation",
    category    = "Process models",
    when        = "TODO",
    assumptions = c("TODO"),
    code        = '
# Moderation: interaction term
lm(dv ~ x * moderator, data = df)

# Mediation: see the `mediation` or `lavaan` packages',
    interpret   = "TODO"
  )
)


# ---- 3. UI helpers ----------------------------------------------------------

# Builds the 5-tab page for one model from its content entry
model_page <- function(id, m) {
  nav_panel(
    title = m$title,
    h2(m$title),
    p(em(m$category)),
    navset_card_tab(
      nav_panel("What is it?",
                if (is.null(m$what)) p("Coming soon.") else markdown(m$what)
      ),
      nav_panel("Assumptions",
                # One text block = markdown (allows sub-bullets); several items = simple list
                if (length(m$assumptions) == 1) markdown(m$assumptions)
                else tags$ul(lapply(m$assumptions, tags$li))
      ),
      nav_panel("R code",
                if (grepl("```", m$code, fixed = TRUE)) markdown(m$code)
                else tags$pre(tags$code(trimws(m$code)))
      ),
      nav_panel("Interpreting output",
                if (!is.null(m$example)) tagList(
                  h5("Example output"),
                  verbatimTextOutput(paste0(id, "_example"))
                ),
                markdown(m$interpret)
                
      )
    )
  )
}

# UI for interactive demos (simulated data)
demo_ui <- function(demo) {
  switch(demo,
         ttest = layout_sidebar(
           sidebar = sidebar(
             sliderInput("tt_n",    "n per group",         10, 200, 40),
             sliderInput("tt_diff", "True mean difference", 0, 2, 0.5, step = 0.1),
             actionButton("tt_go", "Simulate new data")
           ),
           plotOutput("tt_plot"),
           verbatimTextOutput("tt_out")
         ),
         linreg = layout_sidebar(
           sidebar = sidebar(
             sliderInput("lr_n",     "Sample size", 20, 500, 100),
             sliderInput("lr_slope", "True slope", -2, 2, 0.5, step = 0.1),
             sliderInput("lr_noise", "Noise (SD)",  0.5, 5, 1)
           ),
           plotOutput("lr_plot"),
           verbatimTextOutput("lr_out")
         )
  )
}

# Group model pages into dropdown menus by category
model_menus <- lapply(unique(sapply(models, `[[`, "category")), function(cat) {
  ids <- names(models)[sapply(models, `[[`, "category") == cat]
  do.call(nav_menu, c(list(title = cat),
                      lapply(ids, function(i) model_page(i, models[[i]]))))
})


# ---- 4. UI ------------------------------------------------------------------
ui <- do.call(page_navbar, c(
  list(
    title = "BLab Stats Handbook",
    theme = bs_theme(version = 5, bootswatch = "flatly",
                     primary = "#4E2A84"),  # Northwestern purple
    
    # -- Home --
    nav_panel("Home",
              h2("Behavioral Lab Statistics Handbook"),
              h3("Created by: Zoe Gonzalez"),
              p("This webpage is designed to be a handbook for the most commonly used statistical models within behavioral research. It is designed to help research fellows understand when and how to utilize specific statistical methods of analysis. This handbook is not entirely comprehensive, but rather is intended to give an overview of statistical methods to point you in the right direction. More detailed statistical resources can be found in the *Resources* tab."),
              p("Not sure what statistical test to use? Go to the \"Start Here\" tab to help you determine which test is best for your data and research question.")
    ),
    
    # -- Decision helper --
    nav_panel("Which test?",
              h2("Which test should I use?"),
              layout_columns(
                card(
                  radioButtons("dv_type", "What kind of outcome (DV)?",
                               c("Continuous", "Binary / categorical")),
                  radioButtons("iv_type", "What is your predictor (IV)?",
                               c("2 groups", "3+ groups / factorial", "Continuous")),
                  checkboxInput("repeated", "Repeated measures / same participants?")
                ),
                card(card_header("Suggested analysis"), uiOutput("recommendation"))
              )
    )
  ),
  
  # -- One menu per category of model --
  model_menus,
  
  list(
    # -- Data prep & reporting --
    nav_menu("Resources",
             nav_panel("Data cleaning",   p("TODO: Qualtrics/SONA export cleaning, exclusions, attention checks.")),
             nav_panel("Power analysis",  p("TODO: pwr package, simr for mixed models.")),
             nav_panel("APA reporting",   p("TODO: Templates for writing up results.")),
             nav_panel("Glossary",        p("TODO: p-value, effect size, CI, etc.")),
             nav_panel("About",           p("TODO: Authors, version, how to contribute."))
    )
  )
))


# ---- 5. Server --------------------------------------------------------------
server <- function(input, output, session) {
  
  # -- Decision helper logic (TODO: refine rules) --
  output$recommendation <- renderUI({
    rec <- if (input$dv_type == "Continuous") {
      switch(input$iv_type,
             "2 groups"              = if (input$repeated) "Paired t-test" else "Independent t-test",
             "3+ groups / factorial" = if (input$repeated) "Repeated-measures ANOVA or mixed model" else "ANOVA",
             "Continuous"            = if (input$repeated) "Mixed-effects model" else "Linear regression / correlation")
    } else {
      if (input$repeated) "Mixed-effects logistic regression (glmer)"
      else if (input$iv_type == "Continuous") "Logistic regression"
      else "Chi-square test or logistic regression"
    }
    h4(rec)
  })
  
  # -- Example output for each model's "Interpreting output" tab --
  for (id in names(models)) local({
    i <- id
    if (!is.null(models[[i]]$example)) {
      output[[paste0(i, "_example")]] <- renderPrint({
        env <- new.env()
        for (e in parse(text = models[[i]]$example)) {
          res <- withVisible(eval(e, envir = env))
          if (res$visible) print(res$value)
        }
      })
    }
  })
  
  # -- t-test demo --
  tt_data <- reactive({
    input$tt_go  # re-simulate on button click
    data.frame(
      condition = rep(c("A", "B"), each = input$tt_n),
      dv        = c(rnorm(input$tt_n, 0), rnorm(input$tt_n, input$tt_diff))
    )
  })
  output$tt_plot <- renderPlot({
    boxplot(dv ~ condition, data = tt_data(), col = c("#B6ACD1", "#4E2A84"))
  })
  output$tt_out <- renderPrint(t.test(dv ~ condition, data = tt_data()))
  
  # -- Linear regression demo --
  lr_data <- reactive({
    x <- rnorm(input$lr_n)
    data.frame(x = x, y = input$lr_slope * x + rnorm(input$lr_n, sd = input$lr_noise))
  })
  output$lr_plot <- renderPlot({
    plot(y ~ x, data = lr_data(), pch = 19, col = "#4E2A8480")
    abline(lm(y ~ x, data = lr_data()), lwd = 2)
  })
  output$lr_out <- renderPrint(summary(lm(y ~ x, data = lr_data())))
}


# ---- 6. Run app -------------------------------------------------------------
shinyApp(ui, server)