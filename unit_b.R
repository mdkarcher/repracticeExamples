source("load_packages.R")


means_topics = tribble(
  ~topic, ~cases, ~units, ~mu, ~sigma, ~nulls,
  "diameter of trees in Yellowstone National Park", "trees", "inches", 38, 10, 34:42,
  "diameter of trees in Acadia National Park", "trees", "inches", 29, 10, 25:35,
  "age of visitors to Rouge Raisin winery", "visitors", "years", 45, 10, 40:50,
  "length of gribbles", "gribbles", "mm", 5.3, 2, seq(5.0, 6.0, by=0.1),
  "human body temperature", "people", "degrees F", 98.26, 0.765, c(98.2, 98.6)
)


boot_mean_ci = function(topics = means_topics, seed = NULL) {
  if (!is.null(seed)) {
    local_seed(seed)
  }
  setup = lst(
    seed,
    !!!slice_sample(topics, n=1),
    sqrtn = sample(c(2, 5, 10, 20, 50), size=1),
    se = round(sigma/sqrtn, 2),
    xbar = round(rnorm(n=1, mean=mu, sd=se), 1),
    # Solution steps
    lb = round(xbar - 2*se, 3),
    ub = round(xbar + 2*se, 3)
  )

  question_template = r"(Estimating <<topic>>, you observe that your sample mean is <<xbar>> and the standard deviation of your bootstrap distribution is <<se>>.)"
  subquestion_templates = list(
    r"(Identify the parameter of interest both in words and in symbol(s).)",
    r"(Using the 95% rule, calculate a 95% confidence interval for your parameter.)",
    r"(Interpret your confidence interval in the context of the problem.)"
  )

  subsolution_templates = list(
    r"(We are estimating $\mu$, the average <<topic>>.)",
    r"(Using the 95% rule, the 95% confidence interval is $\bar{x} \pm 2(SE) = (<<lb>>, <<ub>>)$
    - Lower bound: $<<xbar>> - 2(<<se>>) = <<lb>>$
    - Upper bound: $<<xbar>> + 2(<<se>>) = <<ub>>$)",
    r"(We are 95% confident that the average <<topic>> is between <<lb>> and <<ub>> <<units>>.)"
  )

  return(lst(
    setup,
    question = compile_text(question_template, setup),
    subquestions = sapply(subquestion_templates, function(x) {compile_text(x, setup)}),
    subsolutions = sapply(subsolution_templates, function(x) {compile_text(x, setup)})
  ))
}

ht_topics = tribble(
  ~topic, ~null, ~alt,
  "the correlation between item price and number of items sold is negative", r"(\rho = 0)", r"(\rho < 0)",
  "there is a correlation between item price and number of items sold", r"(\rho = 0)", r"(\rho \neq 0)"
)

pval_ht = function(topics = ht_topics, seed = NULL) {
  if (!is.null(seed)) {
    local_seed(seed)
  }
  setup = lst(
    seed,
    !!!slice_sample(topics, n=1),
    alpha = sample(c(0.01, 0.05, 0.1), size = 1, prob = c(0.2, 0.6, 0.2)),
    pval = round(rexp(1, rate = 14), 3),
    ht_result = if (pval <= alpha) "reject" else "do not reject",
    donot = if (pval <= alpha) "" else " do not"
  )

  question_template = r"(You want to test whether <<topic>>. In your analysis, you calculate a p-value of <<pval>>.)"
  subquestion_templates = list(
    r"(Give appropriate null and alternative hypotheses.)",
    r"(Make a formal decision regarding the null hypothesis with significance level $\alpha=<<alpha>>$.)",
    r"(Interpret your decision in the context of the problem.)"
  )

  subsolution_templates = list(
    r"(Hypotheses:
    - $H_0: <<null>>$
    - $H_a: <<alt>>$)",
    r"(Formal Decision: We see that $p = <<pval>> <<comp(pval, alpha)>> <<alpha>> = \alpha$, so we <<ht_result>> the null hypothesis)",
    r"(Interpretation: We<<donot>> have enough evidence to conclude that <<topic>>.)"
  )

  return(lst(
    setup,
    question = compile_text(question_template, setup),
    subquestions = sapply(subquestion_templates, function(x) {compile_text(x, setup)}),
    subsolutions = sapply(subsolution_templates, function(x) {compile_text(x, setup)})
  ))
}

bootstrap_mean_hist_ci = function(
    topics = means_topics, seed = NULL
)
{
  if (!is.null(seed)) {
    local_seed(seed)
  }
  setup = lst(
    seed,
    details = topics %>% slice_sample(n=1),
    topic = details$topic,
    units = details$units,
    mu = details$mu,
    sigma = details$sigma,
    sqrtn = sample(c(2, 5, 10, 20, 50), size=1),
    se = round(sigma/sqrtn, 2),
    xbar = round(rnorm(n=1, mean=mu, sd=se), 1),
    bootstrap = rnorm(n=5000, mean=xbar, sd=se),
    # Solution steps
    lb = round(xbar - 2*se, 3),
    ub = round(xbar + 2*se, 3)
  )

  question_template = r"(Suppose you are studying the average <<topic>>. You observe a sample mean of <<xbar>> <<units>>. Using your sample, you generate a bootstrap distribution and calculate its mean and standard deviation (shown in the figure).)"
  subquestion_templates = list(
    r"(Identify the parameter of interest both in words and in symbol(s).)",
    r"(Using the bootstrap distribution, estimate the standard error for the sample mean.)",
    r"(Using the 95% rule, calculate a 95% confidence interval for your parameter.)",
    r"(Interpret your confidence interval in the context of the problem.)"
  )

  subsolution_templates = list(
    r"(We are estimating $\mu$, the average <<topic>>.)",
    r"(The standard error is estimated using the standard deviation of the boostrap distribution, so $SE = \text{bootstrap } SD = <<se>>$)",
    r"(Using the 95% rule, the 95% confidence interval is $\bar{x} \pm 2(SE) = (<<lb>>, <<ub>>)$
    - Lower bound: $<<xbar>> - 2(<<se>>) = <<lb>>$
    - Upper bound: $<<xbar>> + 2(<<se>>) = <<ub>>$)",
    r"(We are 95% confident that the average <<topic>> is between <<lb>> and <<ub>> <<units>>.)"
  )

  figure_templates = list(
    function(setup) {
      with(setup, {
        hist(bootstrap, freq = FALSE, xlim=c(xbar-4*se, xbar+4*se), main="Bootstrap Distribution", xlab="", ylab="", yaxt="n")
        legend("topright", legend=c(paste0("Mean=", xbar), paste0("SD=", se)), bty="n")
      })
    }
  )

  return(lst(
    setup,
    question = compile_text(question_template, setup),
    subquestions = sapply(subquestion_templates, function(x) {compile_text(x, setup)}),
    subsolutions = sapply(subsolution_templates, function(x) {compile_text(x, setup)}),
    figures = sapply(figure_templates, function(x) {compile_figure(x, setup)})
  ))
}

randomization_mean_ht = function(
    topics = means_topics, seed = NULL
)
{
  if (!is.null(seed)) {
    local_seed(seed)
  }
  setup = lst(
    nrand = 100,
    details = topics %>% slice_sample(n=1),
    topic = details$topic,
    units = details$units,
    mu = details$mu,
    sigma = details$sigma,
    alpha = sample(c(0.01, 0.05, 0.1), size = 1, prob = c(0.2, 0.6, 0.2)),
    ineq = sample(c("<", ">", neq()), size = 1),
    sqrtn = sample(c(2, 5, 10, 20, 50), size=1),
    se = round(sigma/sqrtn, 2),
    rand_dist = rnorm(n = nrand, mean = mu, sd = se),
    dplot = dotplot(x = rand_dist, breaks=20, plot = FALSE),
    xbar = sample(dplot$breaks, size = 1),
    # Solution steps
    mask_gt = dplot$stacks$x > xbar,
    mask = if (ineq == "<" || (ineq == neq() && xbar < mu)) !mask_gt else mask_gt,
    extr = sum(mask),
    pval = if (ineq == neq()) round(2 * extr / nrand, 3) else round(extr / nrand, 3),
    ht_result = ifelse(pval <= alpha, "reject", "fail to reject"),
    donot = ifelse(pval <= alpha, "", " do not")
  )

  question_template = r"(You want to test whether the average <<topic>> is <<lgd(ineq)>> than <<mu>> <<units>> (gray line). Suppose you generate <<nrand>> randomization statistics, as shown in the figure.  Your sample statistic $\bar{x} = <<xbar>>$ <<units>> (black line).)"
  subquestion_templates = list(
    r"(Write out the null and alternative hypotheses for this test.)",
    r"(Using the randomization distribution, calculate the p-value of your sample statistic.)",
    r"(Make a formal decision regarding the null hypothesis with $\alpha=<<alpha>>$.)",
    r"(Interpret your decision in the context of the problem.)"
  )

  subsolution_templates = list(
    r"(Hypotheses:
    - $H_0: \mu = <<mu>>$
    - $H_a: \mu <<ineq>> <<mu>>$)",
    if (setup$ineq != neq())
      r"(There are <<extr>> randomization statistics more extreme than our sample statistic (colored red) out of <<nrand>>, so our p-value is <<extr>> / <<nrand>> = <<pval>>.)"
    else
      r"(There are <<extr>> randomization statistics more extreme than our sample statistic (colored red) out of <<nrand>>, and our alternative hypothesis is two-sided, so our p-value is 2 * <<extr>> / <<nrand>> = <<pval>>.)",
    r"(We see that $p = <<pval>> <<comp(pval, alpha)>> <<alpha>> = \alpha$, so we <<ht_result>> the null hypothesis.)",
    r"(We<<donot>> have enough evidence to conclude that the average <<topic>> is <<lgd(ineq)>> than <<mu>> <<units>>.)"
  )

  figure_templates = list(
    function(setup) {
      with(setup, {
        dotplot(rand_dist, breaks=20, xlab="", pch=19)
        abline(v=mu, col="gray")
        abline(v=xbar, col="black")
      })
    }
  )

  sol_figure_templates = list(
    function(setup) {
      with(setup, {
        dotplot(rand_dist, breaks=20, xlab="", pch=19)
        points(dplot$stacks[mask, ], pch=19, col="red")
        abline(v=mu, col="gray")
        abline(v=xbar, col="black")
      })
    }
  )

  return(lst(
    setup,
    question = compile_text(question_template, setup),
    subquestions = sapply(subquestion_templates, function(x) {compile_text(x, setup)}),
    subsolutions = sapply(subsolution_templates, function(x) {compile_text(x, setup)}),
    figures = sapply(figure_templates, function(x) {compile_figure(x, setup)}),
    sol_figures = sapply(sol_figure_templates, function(x) {compile_figure(x, setup)})
  ))
}



