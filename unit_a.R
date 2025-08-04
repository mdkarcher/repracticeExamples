source("compile_problem.R")
source("question_helpers.R")


two_way_toy = function(
    n = 1000, 
    row_probs = c(0.4, 0.6), 
    col_probs = c(0.2, 0.5, 0.3),
    seed = NULL)
{
  if (!is.null(seed)) {
    local_seed(seed)
  }
  setup = lst(
    # Problem setup
    n, row_probs, col_probs, seed,
    row_names = c("Adult", "Child"),
    col_names = c("A", "B", "C"),
    q_brands = sample(col_names),
    dim_names = list(Adult = row_names, Brand = col_names),
    twtab = indep_tab(
      n=n, rprobs = row_probs, cprobs = col_probs, 
      dnames = dim_names, totals = TRUE
    ),
    # Solution steps
    q1_num = round(twtab["Child","Total"]),
    q1_den = round(twtab["Total","Total"]),
    q1_ans = round(q1_num / q1_den, 3),
    q2_num = round(twtab["Child",q_brands[1]]),
    q2_den = round(twtab["Child","Total"]),
    q2_ans = round(q2_num / q2_den, 3),
    q3_num = round(twtab["Adult", q_brands[2]]),
    q3_den = round(twtab["Total", q_brands[2]]),
    q3_ans = round(q3_num / q3_den, 3),
    q4_num1 = round(twtab["Adult", q_brands[3]]),
    q4_den1 = round(twtab["Adult", "Total"]),
    q4_ans1 = round(q4_num1 / q4_den1, 3),
    q4_num2 = round(twtab["Child", q_brands[3]]),
    q4_den2 = round(twtab["Child", "Total"]),
    q4_ans2 = round(q4_num2 / q4_den2, 3),
    q4_ans = round(q4_ans1 - q4_ans2, 3)
  )
  
  question_template = r"(Toy company researchers performed a survey of <<n>> adults and children, asking them to pick their favorite toy company brand (A, B, or C). The results are summarized in the table.)"
  subquestion_templates = list(
    r"(What proportion of participants were children?)",
    r"(What proportion of children prefer brand <<q_brands[1]>>?)",
    r"(What proportion of participants who prefer brand <<q_brands[2]>> were adults?)",
    r"(What is the difference between the proportion of adults who prefer brand <<q_brands[3]>> and the proportion of children who prefer brand <<q_brands[3]>>?)"
  )
  
  answer = NULL
  subanswers = with(setup, c(q1_ans, q2_ans, q3_ans, q4_ans))
  
  solution_template = NULL
  subsolution_templates = list(
    r"($<<q1_num>> / <<q1_den>> = <<q1_ans>>$)",
    r"($<<q2_num>> / <<q2_den>> = <<q2_ans>>$)",
    r"($<<q3_num>> / <<q3_den>> = <<q3_ans>>$)",
    r"($<<q4_num1>> / <<q4_den1>> - <<q4_num2>> / <<q4_den2>> = <<q4_ans1>> - <<q4_ans2>> = <<q4_ans>>$)"
  )
  
  tables = with(setup, list(twtab))
  
  return(lst(
    setup,
    question = compile_text(question_template, setup),
    subquestions = sapply(subquestion_templates, function(x) {compile_text(x, setup)}),
    answer,
    subanswers,
    solution = compile_text(solution_template, setup),
    subsolutions = sapply(subsolution_templates, function(x) {compile_text(x, setup)}),
    tables
  ))
}

