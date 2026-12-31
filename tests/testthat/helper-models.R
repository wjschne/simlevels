quiet <- function(...) suppressMessages(ml_model(...))
# For designs that are small to keep the tests fast
no_singular <- function(x) suppressWarnings(x, classes = "simlevels_singular")

# Level blocks, to keep the tests short
two <- function(student, class = "") {
  paste0("level: student\n", student, "\nlevel: class\n", class)
}

# The models in dev/examples.md
example_models <- list(
  reading = '
level: student
  Reading ~ rv("s_vocab")*Vocab
  Reading ~~ 2500*Reading
  Vocab   ~~ 1*Vocab
level: class
  Reading ~ 500*1 + 20*Consc
  s_vocab ~ 30*1 + -4*Consc
  Consc   ~~ 1*Consc
  Reading ~~ 625*Reading
  s_vocab ~~ 100*s_vocab
  Reading ~~ cor(-.4)*s_vocab
',
  path = '
level: student
  Vocab   ~ rv("s_ses")*SES
  Reading ~ 5*SES + rv("s_vocab")*Vocab
  Reading ~~ 2500*Reading
level: class
  Consc   ~ 0.5*Resources
  Vocab   ~ 0.3*Consc
  s_ses   ~ 0.4*1
  s_vocab ~ 30*1 + -4*Consc
  Reading ~ 500*1 + 20*Consc + -1*n_student
  Reading ~~ 625*Reading
',
  three_levels = '
level: student
  Skill    ~ rv("s_prac")*Practice + -2*Practice:Practice
  Skill    ~~ 25*Skill
  Practice ~~ 1*Practice
level: class
  Skill    ~ 3*Consc
  s_prac   ~ 1.5*Consc
  Consc    ~~ 1*Consc
  Skill    ~~ 9*Skill
  s_prac   ~~ 1*s_prac
level: school
  Skill     ~ 50*1 + 4*Resources
  s_prac    ~ 5*1 + 1*Resources
  Consc     ~ 0.5*Resources
  Resources ~~ 1*Resources
  Skill     ~~ 4*Skill
  s_prac    ~~ 0.5*s_prac
'
)
sim <- function(...) no_singular(suppressMessages(sim_multilevel(...)))
