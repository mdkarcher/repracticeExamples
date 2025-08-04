source("compile_problem.R")
source("question_helpers.R")

chi1d_equal_topics = tribble(
  ~topic, ~dataname, ~options,
  "options A, B, C, and D have an unequal chance to be correct on multiple choice exams", "questions", c("A", "B", "C", "D"),
  "options A, B, C, D, and E have an unequal chance to be correct on multiple choice exams", "questions", c("A", "B", "C", "D", "E"),
  "the sides of your six-sided die (1, 2, 3, 4, 5, 6) have an unequal chance to be rolled", "rolls", c("1", "2", "3", "4", "5", "6"),
  "the sides of your four-sided die (1, 2, 3, 4) have an unequal chance to be rolled", "rolls", c("1", "2", "3", "4")
)

chi1d_equal = function(
    topics = chi1d_equal_topics,
    pnull = 0.5,
    mean_n = 250,
    concentration = 10,
    seed=NULL
)
{
  if (!is.null(seed)) {
    local_seed(seed)
  }
  setup = lst(
    topic_row = topics %>% slice_sample(n = 1),
    topic = topic_row$topic,
    dataname = topic_row$dataname,
    opts = topic_row$options[[1]],
    k = length(opts),
    alpha = sample(c(0.01, 0.05, 0.1), size = 1, prob = c(0.2, 0.6, 0.2)),
    n = rnbinom(n=1, size=k, prob=k/(mean_n + k)),
    null_true = sample(c(TRUE, FALSE), size=1, prob = c(pnull, 1-pnull)),
    pdist = if (null_true) {rep(1/k, k)} else {rdist(k, concentration)},
    obs = as.integer(rmultinom(n=1, size=n, prob = pdist)),
    obs_tab = rbind(c(obs, n)) %>% set_colnames(c(opts, "Total")) %>% set_rownames(c("Count")),
    # Solution steps
    # chisq_obj = chisq.test(x = obs, correct = FALSE),
    p_chain = paste0(compile_text(r"(p_{\text{<<opts>>}})"), collapse = " = "),
    expect = round(n / k, 3),
    met = if (expect >= 5) {"Met"} else {"Not met"},
    contribs = round((obs - expect)^2 / expect, 3),
    chisq = round(sum(contribs), 3),
    df = round(k-1),
    pval = round(pchisq(chisq, df = df, lower.tail = FALSE), 3),
    ht_result = if (pval <= alpha) "reject" else "do not reject",
    donot = if (pval <= alpha) "" else " do not"
  )
  
  question_template = r"(Suppose you want to test if <<topic>>. You collect data from <<n>> <<dataname>>, and you summarize it in the table shown.)"
  subquestion_templates = list(
    r"(What are the null and alternative hypotheses?)",
    r"(What are the expected counts for each category?)",
    r"(Show whether the conditions are met for performing a chi-square goodness-of-fit test. If they are not, continue anyway.)",
    r"(What is the value of the chi-square test statistic?)",
    r"(What is the value of the degrees of freedom for the chi-square test?)",
    r"(What is the p-value?)",
    r"(Make a formal decision regarding the null hypothesis with $\alpha=<<alpha>>$.)",
    r"(Interpret your decision in the context of the problem.)"
  )
  
  subsolution_templates = list(
    r"(Hypotheses: 
    - $H_0: <<p_chain>> = 1 / <<k>>$
    - $H_a: \text{At least one } p_i \neq 1 / <<k>>$)",
    
    r"(Expected counts: For every category the expected count is $<<n>> (1 / <<k>>) = <<expect>>$)",
    r"(Conditions: All expected counts (<<expect>>) at least 5: <<met>>)",
    r"(Test Statistic:
    - The contribution from category $i$ is $(O_{i} - E_{i})^2 / E_{i}$, so here the contributions are <<comma_and(contribs)>>
    - The chi-square test statistic is the sum of all the contributions, so $\chi^2 = <<glue_collapse(contribs, sep="+")>> = <<chisq>>$.)",
    r"(Degrees of Freedom: $df = k - 1 = <<k>> - 1 = <<df>>$)",
    r"(p-value: `pchisq(<<chisq>>, df=<<df>>, lower.tail=FALSE)` = <<pval>>)",
    r"(Formal Decision: We see that $p = <<pval>> <<comp(pval, alpha)>> <<alpha>> = \alpha$, so we <<ht_result>> the null hypothesis)",
    r"(Interpretation: We<<donot>> have enough evidence to conclude that <<topic>>.)"
  )
  
  tables = with(setup, list(obs_tab))
  
  return(lst(
    setup,
    question = compile_text(question_template, setup),
    subquestions = sapply(subquestion_templates, function(x) {compile_text(x, setup)}),
    subsolutions = sapply(subsolution_templates, function(x) {compile_text(x, setup)}),
    tables
  ))
}

# TODO: Chi-square goodness of fit for unequal proportions

# TODO: Chi-square test for association

# TODO: ANOVA test
