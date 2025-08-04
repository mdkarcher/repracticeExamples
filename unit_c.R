source("compile_problem.R")
source("question_helpers.R")

proportion_topics = tribble(
  ~categ, ~quality, ~ps, ~p0s,
  "college students", "prefer to wake up early", c(0.162), c(0.1,0.15,0.2,0.25),
  "college students", "prefer to stay up late", c(0.194), c(0.1,0.15,0.2,0.25)
)

prop_ci = function(topics = proportion_topics, seed=NULL)
{
  if (!is.null(seed)) {
    local_seed(seed)
  }
  setup = lst(
    seed,
    !!!slice_sample(topics, n=1),
    p = sample(ps[[1]], size = 1),
    n = round(rnbinom(n=1, size=5, prob=0.02)),
    cl = sample(c(0.8, 0.9, 0.95, 0.98, 0.99), size=1, prob=c(0.1, 0.2, 0.4, 0.1, 0.2)),
    succ = round(rbinom(n=1, size=n, prob = p)),
    fail = round(n - succ),
    phat = round(succ / n, 3),
    # Solution Steps
    met1 = if (n*phat >= 10) "Met" else "Not met",
    met2 = if (n*(1-phat) >= 10) "Met" else "Not met",
    se = round(sqrt(phat*(1-phat)/n), 3),
    q = round((1 + cl) / 2, 3),
    zstar = round(qnorm(q), 3),
    lb = round(phat - zstar * se, 3),
    ub = round(phat + zstar * se, 3),
  )
  
  question_template = r"(You are estimating the proportion of <<categ>> that <<quality>> and you decide to calculate a <<cl*100>>% confidence interval.
  You collect a sample of <<n>> <<categ>> and find that <<phat*100>>% of them <<quality>>.)"
  subquestion_templates = list(
    r"(Identify the parameter you are estimating in both words and symbols.)",
    r"(Calculate your sample statistic.)",
    r"(Show whether the sample size conditions are met.)",
    r"(Calculate the standard error.)",
    r"(Calculate the appropriate multiplier including its symbol and, if necessary, degrees of freedom.)",
    r"(Calculate the end points of the confidence interval.)",
    r"(Interpret the confidence interval in the context of the problem.)"
  )
  
  subsolution_templates = list(
    r"(Parameter: The proportion of <<categ>> that <<quality>>. Symbol: $p$)",
    
    r"(Sample Statistic: $\widehat{p} = <<phat>>$)",
    
    r"(Condition 1 $(n \widehat{p} \geq 10)$: <<met1>>, $\enspace$ 
    Condition 2 $(n (1 - \widehat{p}) \geq 10)$: <<met2>>, $\enspace$)",
    
    r"(Standard error: $SE = \sqrt{\widehat{p} (1-\widehat{p}) / n}$ $= \sqrt{<<phat>> (1-<<phat>>) / <<n>>} = <<se>>$.)",
    
    r"(Multiplier: We need the (1 + <<cl>>) / 2 = <<q>> quantile of the standard normal distribution, and $z^*$ = `qnorm(<<q>>)` = <<zstar>>.)",
    
    r"(Confidence Interval: $\widehat{p} \pm z^* \times SE$ $= (<<lb>>, <<ub>>)$
    
    - Lower bound: $<<phat>> - <<zstar>> (<<se>>) = <<lb>>$
    
    - Upper bound: $<<phat>> + <<zstar>> (<<se>>) = <<ub>>$)",
    
    r"(Interpretation: We are <<cl*100>>\% confident that the proportion of <<categ>> that <<quality>> is between <<lb>> and <<ub>>.)"
  )
  
  return(lst(
    setup,
    question = compile_text(question_template, setup),
    subquestions = sapply(subquestion_templates, function(x) {compile_text(x, setup)}),
    subsolutions = sapply(subsolution_templates, function(x) {compile_text(x, setup)})
  ))
}


prop_ht = function(
    topics = proportion_topics, seed = NULL
)
{
  if (!is.null(seed)) {
    local_seed(seed)
  }
  setup = lst(
    seed,
    !!!slice_sample(topics, n=1),
    p = sample(ps[[1]], size = 1),
    p0 = sample(p0s[[1]], size = 1),
    ineq = sample(c(">", "<", NEQ), size = 1),
    alpha = sample(c(0.01, 0.05, 0.1), size = 1, prob = c(0.2, 0.6, 0.2)),
    n = rnbinom(n=1, size=5, prob=0.02),
    successes = rbinom(n=1, size=n, prob = p),
    failures = n - successes,
    phat = round(successes / n, 3),
    # Solution steps
    cond1 = ifelse(successes >= 10, "Met", "Not met"),
    cond2 = ifelse(failures >= 10, "Met", "Not met"),
    se = round(sqrt(p0*(1-p0)/n), 3),
    z = round((phat - p0)/se, 3),
    lower_tail_tf = lower_tail(ineq, z),
    pval1t = round(pnorm(z, lower.tail = lower_tail_tf), 3),
    pval = round(z_ineq_pval(z, ineq), 3),
    ht_result = if (pval <= alpha) "reject" else "do not reject",
    donot = if (pval <= alpha) "" else " do not"
  )
  
  question_template = r"(You want to test whether the proportion of <<categ>> that <<quality>> is <<lgd(ineq)>> than <<100*p0>>%. 
  You collect a sample of <<n>> <<categ>> and find that <<phat*100>>% of them <<quality>>.)"
  subquestion_templates = list(
    r"(Write out the null and alternative hypotheses for your test.)",
    r"(Calculate the sample statistic.)",
    r"(Show whether the sample size conditions are met.)",
    r"(Calculate the standard error.)",
    r"(Calculate the appropriate test statistic, including its symbol and, if necessary, degrees of freedom.)",
    r"(Calculate the p-value.)",
    r"(Make a formal decision regarding the null hypothesis with significance level $\alpha=<<alpha>>$.)",
    r"(Interpret your decision in the context of the problem.)"
  )
  subsolution_templates = list(
    r"(Hypotheses: 
    - $H_0: p = <<p0>>$
    - $H_a: p <<ineq>> <<p0>>$)",
    
    r"(Sample Statistic: $\widehat{p} = <<phat>>$)",
    
    r"(Sample Size Condition 1 $(n p_0 = <<n>> (<<p0>>) = <<successes>> \geq 10)$: <<cond1>>, $\enspace$
    Sample Size Condition 2 $(n (1-p_0) = <<n>> (1-<<p0>>) = <<failures>> \geq 10)$: <<cond2>>)",
    
    r"(Standard Error: $SE = \sqrt{<<p0>>(1-<<p0>>) / <<n>>} = <<se>>$.)",
    
    r"(Test Statistic: $z = (\widehat{p} - p_0)/SE = (<<phat>> - <<p0>>) / <<se>> = <<z>>$.)",
    
    if (setup$ineq == NEQ)
      r"(p-value: `pnorm(<<z>>, lower.tail=<<lower_tail_tf>>)` = <<pval1t>>, but our alternative is two-sided, so p-val = 2 * <<pval1t>> = <<pval>>)" 
    else
      r"(p-value: `pnorm(<<z>>, lower.tail=<<lower_tail_tf>>)` = <<pval1t>>, so p-val = <<pval>>)",
    
    r"(Formal Decision: We see that $p = <<pval>> <<comp(pval, alpha)>> <<alpha>> = \alpha$, so we <<ht_result>> the null hypothesis)",
    
    r"(Interpretation: We<<donot>> have enough evidence to conclude that the proportion of <<categ>> that <<quality>> is <<lgd(ineq)>> than <<round(p0*100,1)>>%.)"
  )
  
  return(lst(
    setup,
    question = compile_text(question_template, setup),
    subquestions = sapply(subquestion_templates, function(x) {compile_text(x, setup)}),
    subsolutions = sapply(subsolution_templates, function(x) {compile_text(x, setup)})
  ))
}


prop_ht_noscaf = function(
    topics = proportion_topics, seed = NULL
)
{
  if (!is.null(seed)) {
    local_seed(seed)
  }
  setup = lst(
    seed,
    !!!slice_sample(topics, n=1),
    p = sample(ps[[1]], size = 1),
    p0 = sample(p0s[[1]], size = 1),
    ineq = sample(c(">", "<", NEQ), size = 1),
    alpha = sample(c(0.01, 0.05, 0.1), size = 1, prob = c(0.2, 0.6, 0.2)),
    n = rnbinom(n=1, size=5, prob=0.02),
    successes = rbinom(n=1, size=n, prob = p),
    failures = n - successes,
    phat = round(successes / n, 3),
    # Solution steps
    cond1 = ifelse(successes >= 10, "Met", "Not met"),
    cond2 = ifelse(failures >= 10, "Met", "Not met"),
    se = round(sqrt(p0*(1-p0)/n), 3),
    z = round((phat - p0)/se, 3),
    lower_tail_tf = lower_tail(ineq, z),
    pval1t = round(pnorm(z, lower.tail = lower_tail_tf), 3),
    pval = round(z_ineq_pval(z, ineq), 3),
    ht_result = if (pval <= alpha) "reject" else "do not reject",
    donot = if (pval <= alpha) "" else " do not"
  )
  
  question_template = r"(You want to test whether the proportion of <<categ>> that <<quality>> is <<lgd(ineq)>> than <<100*p0>>%. 
  You collect a sample of <<n>> <<categ>> and find that <<phat*100>>% of them <<quality>>.
  Perform a hypothesis test with significance level $\alpha=<<alpha>>$.)"
  solution_template = r"(
  - Hypotheses: $H_0: p = <<p0>>, \quad H_a: p <<ineq>> <<p0>>$
  
  - Sample Statistic: $\widehat{p} = <<phat>>$
  
  - Sample Size Condition 1 $(n p_0 = <<n>> (<<p0>>) = <<successes>> \geq 10)$: <<cond1>>
  
  - Sample Size Condition 2 $(n (1-p_0) = <<n>> (1-<<p0>>) = <<failures>> \geq 10)$: <<cond2>>
  
  - Standard Error: $SE = \sqrt{<<p0>>(1-<<p0>>) / <<n>>} = <<se>>$
  
  - Test Statistic: $z = (\widehat{p} - p_0)/SE = (<<phat>> - <<p0>>) / <<se>> = <<z>>$
  
  - p-value: `pnorm(<<z>>, lower.tail=<<lower_tail_tf>>)` = <<pval1t>>, so p-val = <<pval>>
  
  - Formal Decision: We see that $p = <<pval>> <<comp(pval, alpha)>> <<alpha>> = \alpha$, so we <<ht_result>> the null hypothesis
  
  - Interpretation: We<<donot>> have enough evidence to conclude that the proportion of <<categ>> that <<quality>> is <<lgd(ineq)>> than <<round(p0*100,1)>>%.
  )"
  
  return(lst(
    setup,
    question = compile_text(question_template, setup),
    solution = compile_text(solution_template, setup)
  ))
}


mean_ci = function(topics = means_topics, seed = NULL)
{
  if (!is.null(seed)) {
    local_seed(seed)
  }
  setup = lst(
    seed,
    !!!slice_sample(topics, n=1),
    # topic_row = topics %>% slice_sample(n = 1),
    # topic = topic_row$topic,
    # cases = topic_row$cases,
    # units = topic_row$units,
    # mu = topic_row$mu,
    # sigma = topic_row$sigma,
    n = round(rnbinom(n=1, size=5, prob=0.02)),
    cl = sample(c(0.8, 0.9, 0.95, 0.98, 0.99), size=1, prob=c(0.1, 0.2, 0.4, 0.1, 0.2)),
    s = round(sigma*sqrt(rchisq(n=1, df=n-1) / (n-1)), 2), # cite: https://web.eecs.umich.edu/~fessler/papers/files/tr/stderr.pdf
    se = round(s / sqrt(n), 3),
    xbar = round(rnorm(n=1, mean=mu, sd=se), 2),
    # Solution Steps
    met = if (n >= 30) "Met" else "Not met",
    se = round(s / sqrt(n), 3),
    q = round((1 + cl) / 2, 3),
    df = round(n - 1),
    tstar = round(qt(q, df=df), 3),
    lb = round(xbar - tstar * se, 3),
    ub = round(xbar + tstar * se, 3),
  )
  
  question_template = r"(You are estimating the average <<topic>> and you decide to calculate a <<cl*100>>% confidence interval.
  You collect a sample of <<n>> <<cases>> and calculate an average of <<xbar>> <<units>> with standard deviation <<s>> <<units>>.)"
  subquestion_templates = list(
    r"(Identify the parameter you are estimating in both words and symbols.)",
    r"(Calculate your sample statistic.)",
    r"(Show whether the sample size conditions are met.)",
    r"(Calculate the standard error.)",
    r"(Calculate the appropriate multiplier including its symbol and, if necessary, degrees of freedom.)",
    r"(Calculate the end points of the confidence interval.)",
    r"(Interpret the confidence interval in the context of the problem.)"
  )
  
  subsolution_templates = list(
    r"(Parameter: The average <<topic>>. Symbol: $\mu$)",
    
    r"(Sample Statistic: $\bar{x} = <<xbar>>$)",
    
    r"(Condition $(n \geq 30)$: <<met>>)",
    
    r"(Standard error: $SE = s / \sqrt{n}$ $= <<s>> / \sqrt{<<n>>} = <<se>>$.)",
    
    r"(Multiplier: We need the (1 + <<cl>>) / 2 = <<q>> quantile of the $t$ distribution with $df = n - 1 = <<df>>$ degrees of freedom, and $t^*$ = `qt(<<q>>, df=<<df>>)` = <<tstar>>.)",
    
    r"(Confidence Interval: $\bar{x} \pm t^* \times SE$ $= (<<lb>>, <<ub>>)$
    - Lower bound: $<<xbar>> - <<tstar>> (<<se>>) = <<lb>>$
    - Upper bound: $<<xbar>> + <<tstar>> (<<se>>) = <<ub>>$)",
    
    r"(Interpretation: We are <<cl*100>>% confident that the average <<topic>> is between <<lb>> and <<ub>> <<units>>.)"
  )
  
  return(lst(
    setup,
    question = compile_text(question_template, setup),
    subquestions = sapply(subquestion_templates, function(x) {compile_text(x, setup)}),
    subsolutions = sapply(subsolution_templates, function(x) {compile_text(x, setup)})
  ))
}


mean_ht = function(topics = means_topics, pnull=0.5, seed = NULL)
{
  if (!is.null(seed)) {
    local_seed(seed)
  }
  setup = lst(
    pnull, seed,
    !!!slice_sample(topics, n=1),
    mu0 = sample(nulls[[1]], 1),
    ineq = sample(c(">", "<", NEQ), size = 1),
    alpha = sample(c(0.01, 0.05, 0.1), size = 1, prob = c(0.2, 0.6, 0.2)),
    n = round(rnbinom(n=1, size=5, prob=0.02)),
    s = round(sigma*sqrt(rchisq(n=1, df=n-1) / (n-1)), 2), # cite: https://web.eecs.umich.edu/~fessler/papers/files/tr/stderr.pdf
    se = round(s / sqrt(n), 3),
    xbar = round(rnorm(n=1, mean=mu, sd=se), 2),
    # Solution Steps
    met = if (n >= 30) "Met" else "Not met",
    tstat = round((xbar - mu0) / se, 3),
    df = round(n - 1),
    lower_tail_tf = lower_tail(ineq, tstat),
    pval1t = round(pt(tstat, df=df, lower.tail = lower_tail_tf), 3),
    pval = round(t_ineq_pval(tstat, df, ineq), 3),
    ht_result = if (pval <= alpha) "reject" else "do not reject",
    donot = if (pval <= alpha) "" else " do not"
  )
  
  question_template = r"(You want to test whether the average <<topic>> is <<lgd(ineq)>> than <<mu0>> <<units>>.
  You collect a sample of <<n>> <<cases>> and calculate an average of <<xbar>> <<units>> with standard deviation <<s>> <<units>>.)"
  subquestion_templates = list(
    r"(Write out the null and alternative hypotheses for your test.)",
    r"(Calculate the sample statistic.)",
    r"(Show whether the sample size conditions are met.)",
    r"(Calculate the standard error.)",
    r"(Calculate the appropriate test statistic, including its symbol and, if necessary, degrees of freedom.)",
    r"(Calculate the p-value.)",
    r"(Make a formal decision regarding the null hypothesis with significance level $\alpha=<<alpha>>$.)",
    r"(Interpret your decision in the context of the problem.)"
  )
  
  subsolution_templates = list(
    r"(Hypotheses: 
    - $H_0: \mu = <<mu0>>$
    - $H_a: \mu <<ineq>> <<mu0>>$)",
    
    r"(Sample statistic: $\bar{x} = <<xbar>>.$)",
    
    if (setup$n >= 30)
      r"(Condition $(n \geq 30)$: <<met>>)" else
      r"(Condition $(n \geq 30)$: <<met>>, $\enspace$ The condition is NOT met, but if the data looks normal (not shown), then the conditions would be met.)",
    
    r"(Standard error: $SE = s / \sqrt{n} = <<s>> / \sqrt{<<n>>} = <<se>>$.)",
    
    r"(Test statistic: $t = (\bar{x} - \mu_{0}) / SE = (<<xbar>> - <<mu0>>) / <<se>> = <<tstat>>$. 
    Degrees of freedom: $df = n - 1 = <<df>>$.)",
    
    if (setup$ineq == NEQ)
      r"(p-value: `pt(<<tstat>>, df=<<df>>, lower.tail=<<lower_tail_tf>>)` = <<pval1t>>, but our alternative is two-sided, so p-val = 2 * <<pval1t>> = <<pval>>)" else
      r"(p-value: `pt(<<tstat>>, df=<<df>>, lower.tail=<<lower_tail_tf>>)` = <<pval1t>>, so p-val = <<pval>>)",
    
    r"(Formal Decision: We see that $p = <<pval>> <<comp(pval, alpha)>> <<alpha>> = \alpha$, so we <<ht_result>> the null hypothesis)",
    
    r"(Interpretation: We<<donot>> have enough evidence to conclude that the average <<topic>> is <<lgd(ineq)>> than <<mu0>> <<units>>.)"
  )
  
  return(lst(
    setup,
    question = compile_text(question_template, setup),
    subquestions = sapply(subquestion_templates, function(x) {compile_text(x, setup)}),
    subsolutions = sapply(subsolution_templates, function(x) {compile_text(x, setup)})
  ))
}


diffprop_ci_topics = tribble(
  ~cat1, ~symb1, ~p1, ~cat2, ~symb2, ~p2, ~quality,
  "men", "m", 0.72, "women", "w", 0.7, "watch more than 30 minutes of TV or video per day"
)

diffprop_ci = function(topics = diffprop_ci_topics, seed=NULL)
{
  if (!is.null(seed)) {
    local_seed(seed)
  }
  setup = lst(
    seed,
    !!!slice_sample(topics, n=1),
    # topic_row = topics %>% slice_sample(n = 1),
    # cat1 = topic_row$cat1,
    # symb1 = topic_row$symb1,
    # p1 = topic_row$p1,
    # cat2 = topic_row$cat2,
    # symb2 = topic_row$symb2,
    # p2 = topic_row$p2,
    # quality = topic_row$quality,
    n = round(rnbinom(n=1, size=5, prob=0.02)),
    n1 = round(n / 4 + rbinom(n=1, size=n %/% 2, prob=0.5)),
    n2 = round(n - n1),
    cl = sample(c(0.8, 0.9, 0.95, 0.98, 0.99), size=1, prob=c(0.1, 0.2, 0.4, 0.1, 0.2)),
    succ1 = round(rbinom(n=1, size=n1, prob = p1)),
    fail1 = round(n1 - succ1),
    phat1 = round(succ1 / n1, 3),
    succ2 = round(rbinom(n=1, size=n2, prob = p2)),
    fail2 = round(n2 - succ2),
    phat2 = round(succ2 / n2, 3),
    # Solution Steps
    diffp = round(phat1 - phat2, 3),
    met1 = if (n1*phat1 >= 10) "Met" else "Not met",
    met2 = if (n1*(1-phat1) >= 10) "Met" else "Not met",
    met3 = if (n2*phat2 >= 10) "Met" else "Not met",
    met4 = if (n2*(1-phat2) >= 10) "Met" else "Not met",
    se=round(sqrt(phat1*(1-phat1)/n1 + phat2*(1-phat2)/n2), 3),
    q = round((1 + cl) / 2, 3),
    zstar = round(qnorm(q), 3),
    lb = round(diffp - zstar * se, 3),
    ub = round(diffp + zstar * se, 3),
  )
  
  question_template = r"(You are estimating the difference between the proportions of <<cat1>> and <<cat2>> that <<quality>> and you decide to calculate a <<cl*100>>% confidence interval.
  You collect a sample of <<n1>> <<cat1>> and <<n2>> <<cat2>> and find that <<phat1*100>>% of <<cat1>> and <<phat2*100>>% of <<cat2>> <<quality>>.)"
  subquestion_templates = list(
    r"(Identify the parameter you are estimating in both words and symbols.)",
    r"(Calculate your sample statistic.)",
    r"(Show whether the sample size conditions are met.)",
    r"(Calculate the standard error.)",
    r"(Calculate the appropriate multiplier including its symbol and, if necessary, degrees of freedom.)",
    r"(Calculate the end points of the confidence interval.)",
    r"(Interpret the confidence interval in the context of the problem.)"
  )
  
  subsolution_templates = list(
    r"(Parameter: The difference between the proportions of <<cat1>> and <<cat2>> that <<quality>>. Symbol: $p_{<<symb1>>} - p_{<<symb2>>}$)",
    
    r"(Sample Statistic: $\widehat{p}_{<<symb1>>} - \widehat{p}_{<<symb2>>}$ = $<<phat1>> - <<phat2>>$ = $<<diffp>>$)",
    
    r"(Condition 1 $(n_{<<symb1>>} \widehat{p}_{<<symb1>>} \geq 10)$: <<met1>>, $\enspace$ 
    Condition 2 $(n_{<<symb1>>} (1 - \widehat{p}_{<<symb1>>}) \geq 10)$: <<met2>>, $\enspace$
    Condition 3 $(n_{<<symb2>>} \widehat{p}_{<<symb2>>} \geq 10)$: <<met3>>, $\enspace$ 
    Condition 4 $(n_{<<symb2>>} (1 - \widehat{p}_{<<symb2>>}) \geq 10)$: <<met4>>, $\enspace$)",
    
    r"(Standard error: $SE = \sqrt{\widehat{p}_{<<symb1>>} (1-\widehat{p}_{<<symb1>>}) / n_{<<symb1>>} + \widehat{p}_{<<symb2>>} (1-\widehat{p}_{<<symb2>>}) / n_{<<symb2>>}}$ $= \sqrt{<<phat1>> (1-<<phat1>>) / <<n1>> + <<phat2>> (1-<<phat2>>) / <<n2>>} = <<se>>$.)",
    
    r"(Multiplier: We need the (1 + <<cl>>) / 2 = <<q>> quantile of the standard normal distribution, and $z^*$ = `qnorm(<<q>>)` = <<zstar>>.)",
    
    r"(Confidence Interval: $\widehat{p}_{<<symb1>>} - \widehat{p}_{<<symb2>>} \pm z^* \times SE$ $= (<<lb>>, <<ub>>)$
    - Lower bound: $(<<phat1>> - <<phat2>>) - <<zstar>> (<<se>>) = <<lb>>$
    - Upper bound: $(<<phat1>> - <<phat2>>) + <<zstar>> (<<se>>) = <<ub>>$)",
    
    r"(Interpretation: We are <<cl*100>>% confident that the difference between the proportions of <<cat1>> and <<cat2>> that <<quality>> is between <<lb>> and <<ub>>.)"
  )
  
  return(lst(
    setup,
    question = compile_text(question_template, setup),
    subquestions = sapply(subquestion_templates, function(x) {compile_text(x, setup)}),
    subsolutions = sapply(subsolution_templates, function(x) {compile_text(x, setup)})
  ))
}

diffprop_ht_topics = tribble(
  ~cat1, ~symb1, ~cat2, ~symb2, ~quality, ~p,
  "men", "m", "women", "w", "watch more than 30 minutes of TV or video per day", 0.7
)

diffprop_ht = function(topics = diffprop_ht_topics, pnull=0.5, seed = NULL)
{
  if (!is.null(seed)) {
    local_seed(seed)
  }
  setup = lst(
    pnull, seed,
    !!!slice_sample(topics, n=1),
    # topic_row = topics %>% slice_sample(n = 1),
    # cat1 = topic_row$cat1,
    # symb1 = topic_row$symb1,
    # cat2 = topic_row$cat2,
    # symb2 = topic_row$symb2,
    # quality = topic_row$quality,
    # p = topic_row$p,
    ineq = sample(c(">", "<", NEQ), size = 1),
    alpha = sample(c(0.01, 0.05, 0.1), size = 1, prob = c(0.2, 0.6, 0.2)),
    n = round(rnbinom(n=1, size=5, prob=0.02)),
    n1 = round(n / 4 + rbinom(n=1, size=n %/% 2, prob=0.5)),
    n2 = round(n - n1),
    fake_se = sqrt(p*(1-p)*(1/n1 + 1/n2)),
    true_diffp = 
      sample(0:1, size = 1, prob = c(pnull, 1-pnull)) * # pnull chance for the null to be true / diff = 0
      rexp(n = 1, rate = 1) * 3 * fake_se, # if null false, true diff prop will be exponentially distributed with mean 3*fake_SE
    max_p = round(p + true_diffp / 2, 3),
    min_p = round(p - true_diffp / 2, 3),
    p1 = if (ineq == "<") min_p else max_p,
    p2 = if (ineq == "<") max_p else min_p,
    succ1 = round(rbinom(n=1, size=n1, prob = p1)),
    fail1 = round(n1 - succ1),
    phat1 = round(succ1 / n1, 3),
    succ2 = round(rbinom(n=1, size=n2, prob = p2)),
    fail2 = round(n2 - succ2),
    phat2 = round(succ2 / n2, 3),
    # Solution Steps
    diffp = round(phat1 - phat2, 3),
    poolp = round((succ1 + succ2) / (n1 + n2), 3),
    met1 = if (n1*poolp >= 10) "Met" else "Not met",
    met2 = if (n1*(1-poolp) >= 10) "Met" else "Not met",
    met3 = if (n2*poolp >= 10) "Met" else "Not met",
    met4 = if (n2*(1-poolp) >= 10) "Met" else "Not met",
    se = round(sqrt(poolp*(1-poolp)*(1/n1 + 1/n2)), 3),
    zstat = round(diffp / se, 3),
    lower_tail_tf = lower_tail(ineq, zstat),
    pval1t = round(pnorm(zstat, lower.tail = lower_tail_tf), 3),
    pval = round(z_ineq_pval(zstat, ineq), 3),
    ht_result = if (pval <= alpha) "reject" else "do not reject",
    donot = if (pval <= alpha) "" else " do not"
  )
  
  question_template = r"(You want to test whether the proportion of <<cat1>> that <<quality>> is <<lgd(ineq)>> than the same proportion for <<cat2>>. 
  You collect a sample of <<n1>> <<cat1>> and <<n2>> <<cat2>> and find that <<phat1*100>>% of <<cat1>> and <<phat2*100>>% of <<cat2>> <<quality>>.)"
  subquestion_templates = list(
    r"(Write out the null and alternative hypotheses for your test.)",
    r"(Calculate the sample statistic.)",
    r"(Show whether the sample size conditions are met.)",
    r"(Calculate the standard error.)",
    r"(Calculate the appropriate test statistic, including its symbol and, if necessary, degrees of freedom.)",
    r"(Calculate the p-value.)",
    r"(Make a formal decision regarding the null hypothesis with significance level $\alpha=<<alpha>>$.)",
    r"(Interpret your decision in the context of the problem.)"
  )
  
  subsolution_templates = list(
    r"(Hypotheses: 
    - $H_0: p_{<<symb1>>} = p_{<<symb2>>}$
    - $H_a: p_{<<symb1>>} <<ineq>> p_{<<symb2>>}$)",
    
    r"(Sample statistic: $\widehat{p}_{<<symb1>>} - \widehat{p}_{<<symb2>>} = <<phat1>> - <<phat2>> = <<diffp>>.$)",
    
    r"(Pooled proportion $p_{p} = (n_{<<symb1>>} \widehat{p}_{<<symb1>>} + n_{<<symb2>>} \widehat{p}_{<<symb2>>}) / (n_{<<symb1>>} + n_{<<symb2>>}) = ((<<n1>>)(<<phat1>>) + (<<n2>>)(<<phat2>>)) / (<<n1>> + <<n2>>)= <<poolp>>$. 
    Condition 1 $(n_{<<symb1>>} \widehat{p}_{p} \geq 10)$: <<met1>>, $\enspace$ 
    Condition 2 $(n_{<<symb1>>} (1 - \widehat{p}_{p}) \geq 10)$: <<met2>>, $\enspace$
    Condition 3 $(n_{<<symb2>>} \widehat{p}_{p} \geq 10)$: <<met3>>, $\enspace$ 
    Condition 4 $(n_{<<symb2>>} (1 - \widehat{p}_{p}) \geq 10)$: <<met4>>, $\enspace$)",
    
    r"(Standard error: $SE = \sqrt{\widehat{p}_{p} (1-\widehat{p}_{p}) / n_{<<symb1>>} + \widehat{p}_{p} (1-\widehat{p}_{p}) / n_{<<symb2>>}}$ $= \sqrt{<<poolp>> (1-<<poolp>>) / <<n1>> + <<poolp>> (1-<<poolp>>) / <<n2>>} = <<se>>$.)",
    
    r"(Test statistic: $z = (\widehat{p}_{<<symb1>>} - \widehat{p}_{<<symb2>>}) / SE = (<<phat1>> - <<phat2>>) / <<se>> = <<zstat>>$.)",
    
    if (setup$ineq == NEQ)
      r"(p-value: `pnorm(<<zstat>>, lower.tail=<<lower_tail_tf>>)` = <<pval1t>>, but our alternative is two-sided, so p-val = 2 * <<pval1t>> = <<pval>>)" else
      r"(p-value: `pnorm(<<zstat>>, lower.tail=<<lower_tail_tf>>)` = <<pval1t>>, so p-val = <<pval>>)",
    
    r"(Formal Decision: We see that $p = <<pval>> <<comp(pval, alpha)>> <<alpha>> = \alpha$, so we <<ht_result>> the null hypothesis)",
    
    r"(Interpretation: We<<donot>> have enough evidence to conclude that the proportion of <<cat1>> that <<quality>> is <<lgd(ineq)>> than the same proportion for <<cat2>>.)"
  )
  
  return(lst(
    setup,
    question = compile_text(question_template, setup),
    subquestions = sapply(subquestion_templates, function(x) {compile_text(x, setup)}),
    subsolutions = sapply(subsolution_templates, function(x) {compile_text(x, setup)})
  ))
}

diffmean_ci_topics = tribble(
  ~topic, ~cat1, ~symb1, ~mu1, ~cat2, ~symb2, ~mu2, ~sigma, ~units,
  "difference between the average income for college graduates and non-college graduates", "college graduates", "c", 59600, "non-college graduates", "n", 36600, 20000, "dollars per year"
)

diffmean_ci = function(topics = diffmean_ci_topics, seed=NULL)
{
  if (!is.null(seed)) {
    local_seed(seed)
  }
  setup = lst(
    seed,
    !!!slice_sample(topics, n=1),
    cl = sample(c(0.8, 0.9, 0.95, 0.98, 0.99), size=1, prob=c(0.1, 0.2, 0.4, 0.1, 0.2)),
    n = round(rnbinom(n=1, size=5, prob=0.02)),
    n1 = round(n / 4 + rbinom(n=1, size=n %/% 2, prob=0.5)),
    n2 = round(n - n1),
    s1 = round(sigma*sqrt(rchisq(n=1, df=n1-1) / (n1-1)), 2), # cite: https://web.eecs.umich.edu/~fessler/papers/files/tr/stderr.pdf
    s2 = round(sigma*sqrt(rchisq(n=1, df=n2-1) / (n2-1)), 2),
    true_se1 = round(s1 / sqrt(n1), 3),
    true_se2 = round(s2 / sqrt(n2), 3),
    xbar1 = round(rnorm(n=1, mean=mu1, sd=true_se1), 3),
    xbar2 = round(rnorm(n=1, mean=mu2, sd=true_se2), 3),
    # Solution Steps
    diffx = round(xbar1 - xbar2, 3),
    met1 = if (n1 >= 30) "Met" else "Not met",
    met2 = if (n2 >= 30) "Met" else "Not met",
    se = round(sqrt(s1^2 / n1 + s2^2 / n2), 3),
    q = round((1 + cl) / 2, 3),
    df = round(min(n1, n2) - 1),
    tstar = round(qt(q, df=df), 3),
    lb = round(diffx - tstar * se, 3),
    ub = round(diffx + tstar * se, 3),
  )
  
  question_template = r"(You are estimating the <<topic>> and you decide to calculate a <<cl*100>>% confidence interval.
  For <<cat1>>, you take a sample of size <<n1>> and calculate an average of <<xbar1>> <<units>> and a standard deviation of <<s1>> <<units>>.
  For <<cat2>>, your sample size is <<n2>>, sample mean is <<xbar2>> <<units>>, and sample standard deviation is <<s2>> <<units>>.)"
  subquestion_templates = list(
    r"(Identify the parameter you are estimating in both words and symbols.)",
    r"(Calculate your sample statistic.)",
    r"(Show whether the sample size conditions are met.)",
    r"(Calculate the standard error.)",
    r"(Calculate the appropriate multiplier including its symbol and, if necessary, degrees of freedom.)",
    r"(Calculate the end points of the confidence interval.)",
    r"(Interpret the confidence interval in the context of the problem.)"
  )
  
  subsolution_templates = list(
    r"(Parameter: The <<topic>>. Symbol: $\mu_{<<symb1>>} - \mu_{<<symb2>>}$)",
    
    r"(Sample Statistic: $\bar{x}_{<<symb1>>} - \bar{x}_{<<symb1>>} = <<xbar1>> - <<xbar2>> = <<diffx>>$)",
    
    if (setup$n1 >= 30 || setup$n2 >= 30)
      r"(Condition 1 $(n_{<<symb1>>} = <<n1>> \geq 30)$: <<met1>>, $\enspace$ Condition 2 $(n_{<<symb2>>} = <<n2>> \geq 30)$: <<met2>>, $\enspace$ Both conditions are met.)" 
    else
      r"(Condition 1 $(n_{<<symb1>>} = <<n1>> \geq 30)$: <<met1>>, $\enspace$ Condition 2 $(n_{<<symb2>>} = <<n2>> \geq 30)$: <<met2>>, $\enspace$ Both conditions are NOT met, but if the data from both groups looks normal (not shown), then the conditions would be met.)",
    
    r"(Standard error: $SE = \sqrt{s^2_{<<symb1>>} / n_{<<symb1>>} + s^2_{<<symb2>>} / n_{<<symb2>>}} = \sqrt{(<<s1>>)^2 / <<n1>> + (<<s2>>)^2 / <<n2>>} = <<se>>$.)",
    
    r"(Multiplier: We need the (1 + <<cl>>) / 2 = <<q>> quantile of the $t$ distribution with $df = \min(n_{<<symb1>>}, n_{<<symb2>>}) - 1 = <<df>>$ degrees of freedom, and $t^*$ = `qt(<<q>>, df=<<df>>)` = <<tstar>>.)",
    
    r"(Confidence Interval: $\bar{x} \pm t^* \times SE$ $= (<<lb>>, <<ub>>)$
    - Lower bound: $(<<xbar1>> - <<xbar2>>) - <<tstar>> (<<se>>) = <<lb>>$
    - Upper bound: $(<<xbar1>> - <<xbar2>>) + <<tstar>> (<<se>>) = <<ub>>$)",
    
    r"(Interpretation: We are <<cl*100>>% confident that the average <<topic>> is between <<lb>> and <<ub>> <<units>>.)"
  )
  
  return(lst(
    setup,
    question = compile_text(question_template, setup),
    subquestions = sapply(subquestion_templates, function(x) {compile_text(x, setup)}),
    subsolutions = sapply(subsolution_templates, function(x) {compile_text(x, setup)})
  ))
}

diffmean_ht_topics = tribble(
  ~topic, ~cat1, ~symb1, ~cat2, ~symb2, ~mu, ~sigma, ~units,
  "the average length of one gribble subspecies is <<lgd(ineq)>> than another", "subspecies 1", "1", "subspecies 2", "2", 5.3, 2, "mm"
)

diffmean_ht = function(topics = diffmean_ht_topics, pnull=0.5, seed = NULL) {
  if (!is.null(seed)) {
    local_seed(seed)
  }
  setup = lst(
    pnull, seed,
    topic_row = topics %>% slice_sample(n = 1),
    topic_raw = topic_row$topic,
    cat1 = topic_row$cat1,
    symb1 = topic_row$symb1,
    cat2 = topic_row$cat2,
    symb2 = topic_row$symb2,
    mu = topic_row$mu,
    sigma = topic_row$sigma,
    units = topic_row$units,
    ineq = sample(c(">", "<", NEQ), size = 1),
    topic = compile_text(topic_raw),
    alpha = sample(c(0.01, 0.05, 0.1), size = 1, prob = c(0.2, 0.6, 0.2)),
    n = round(rnbinom(n=1, size=5, prob=0.02)),
    n1 = round(n / 4 + rbinom(n=1, size=n %/% 2, prob=0.5)),
    n2 = round(n - n1),
    s1 = round(sigma*sqrt(rchisq(n=1, df=n1-1) / (n1-1)), 2), # cite: https://web.eecs.umich.edu/~fessler/papers/files/tr/stderr.pdf
    s2 = round(sigma*sqrt(rchisq(n=1, df=n2-1) / (n2-1)), 2),
    true_se1 = round(s1 / sqrt(n1), 3),
    true_se2 = round(s2 / sqrt(n2), 3),
    se = round(sqrt(s1^2 / n1 + s2^2 / n2), 3),
    diffmu = 
      sample(0:1, size = 1, prob = c(pnull, 1-pnull)) * # pnull chance for the null to be true / diff = 0
      rexp(n = 1, rate = 1) * 3 * se, # if null false, true diff mean will be exponentially distributed with mean 3*SE
    max_mu = round(mu + diffmu / 2, 3),
    min_mu = round(mu - diffmu / 2, 3),
    mu1 = if (ineq == "<") min_mu else max_mu,
    mu2 = if (ineq == "<") max_mu else min_mu,
    xbar1 = round(rnorm(n=1, mean=mu1, sd=true_se1), 3),
    xbar2 = round(rnorm(n=1, mean=mu2, sd=true_se2), 3),
    # Solution Steps
    diffx = round(xbar1 - xbar2, 3),
    met1 = if (n1 >= 30) "Met" else "Not met",
    met2 = if (n2 >= 30) "Met" else "Not met",
    tstat = round((xbar1 - xbar2) / se, 3),
    df = round(min(n1, n2) - 1),
    lower_tail_tf = lower_tail(ineq, tstat),
    pval1t = round(pt(tstat, df=df, lower.tail = lower_tail_tf), 3),
    pval = round(t_ineq_pval(tstat, df, ineq), 3),
    ht_result = if (pval <= alpha) "reject" else "do not reject",
    donot = if (pval <= alpha) "" else " do not"
  )

  question_template = r"(You want to test whether <<topic>>. 
  For <<cat1>>, you take a sample of size <<n1>> and calculate an average of <<xbar1>> <<units>> and a standard deviation of <<s1>> <<units>>.
  For <<cat2>>, your sample size is <<n2>>, sample mean is <<xbar2>> <<units>>, and sample standard deviation is <<s2>> <<units>>.)"
  subquestion_templates = list(
    r"(Write out the null and alternative hypotheses for your test.)",
    r"(Calculate the sample statistic.)",
    r"(Show whether the sample size conditions are met.)",
    r"(Calculate the standard error.)",
    r"(Calculate the appropriate test statistic, including its symbol and, if necessary, degrees of freedom.)",
    r"(Calculate the p-value.)",
    r"(Make a formal decision regarding the null hypothesis with significance level $\alpha=<<alpha>>$.)",
    r"(Interpret your decision in the context of the problem.)"
  )
  
  subsolution_templates = list(
    r"(Hypotheses: 
    - $H_0: \mu_{<<symb1>>} = \mu_{<<symb2>>}$
    - $H_a: \mu_{<<symb1>>} <<ineq>> \mu_{<<symb2>>}$)",
    
    r"(Sample statistic: $\bar{x}_{<<symb1>>} - \bar{x}_{<<symb2>>} = <<xbar1>> - <<xbar2>> = <<diffx>>.$)",
    
    if (setup$n1 >= 30 || setup$n2 >= 30)
      r"(Condition 1 $(n_{<<symb1>>} \geq 30)$: <<met1>>, $\enspace$ Condition 2 $(n_{<<symb2>>} \geq 30)$: <<met2>>, $\enspace$ Both conditions are met.)" else
      r"(Condition 1 $(n_{<<symb1>>} \geq 30)$: <<met1>>, $\enspace$ Condition 2 $(n_{<<symb2>>} \geq 30)$: <<met2>>, $\enspace$ Both conditions are NOT met, but if the data from both groups looks normal (not shown), then the conditions would be met.)",
    
    r"(Standard error: $SE = \sqrt{s^2_{<<symb1>>} / n_{<<symb1>>} + s^2_{<<symb2>>} / n_{<<symb2>>}} = \sqrt{(<<s1>>)^2 / <<n1>> + (<<s2>>)^2 / <<n2>>} = <<se>>$.)",
    
    r"(Test statistic: $t = (\bar{x}_{<<symb1>>} - \bar{x}_{<<symb2>>}) / SE = (<<xbar1>> - <<xbar2>>) / <<se>> = <<tstat>>$. 
    Degrees of freedom: $df = \min(n_{<<symb1>>}, n_{<<symb2>>}) - 1 = <<df>>.$)",
    
    if (setup$ineq == NEQ)
      r"(p-value: `pt(<<tstat>>, df=<<df>>, lower.tail=<<lower_tail_tf>>)` = <<pval1t>>, but our alternative is two-sided, so p-val = 2 * <<pval1t>> = <<pval>>)" else
      r"(p-value: `pt(<<tstat>>, df=<<df>>, lower.tail=<<lower_tail_tf>>)` = <<pval1t>>, so p-val = <<pval>>)",
    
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


