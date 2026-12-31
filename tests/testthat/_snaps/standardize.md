# the condition of the variances is announced

    Code
      m <- ml_model(growth_std, standardized = TRUE, supplied = c("time", "group"))
    Message
      Residual variances that give normal variables a total variance of 1 when time and group are 0:
        at the occasion level: Stress = 0.75, Y = 0.47
        at the person level: Trait = 1

---

    Code
      print(m)
    Output
      <ml_model> 2 levels: occasion < person (standardized)
      Supplied values: time, group
      
      occasion
        Variables: Stress, Y, time
        Stress = 0.2*time
        Y = s*time + 0.3*Stress + 0.1*Stress*time
        Residual SD: Stress = 0.866, Y = 0.686
      
      person
        Variables: group, Trait
        Random slopes: s
        Y = 0.5*group + 0.2*Trait
        s = 0.3 + 0.1*group
        Residual SD: Stress = 0.5, Trait = 1, Y = 0.632, s = 0.2
        Residual correlations: Y with s = 0.3

# the variances are announced and printed

    Code
      m <- ml_model(text, standardized = TRUE)
    Message
      Variances not specified, so assumed:
        0 at the class level: X
      Residual variances that give every variable a total variance of 1:
        at the student level: Y = 0.51, X = 1
        at the class level: C = 1

---

    Code
      print(quiet(text, standardized = TRUE))
    Output
      <ml_model> 2 levels: student < class (standardized)
      
      student
        Variables: Y, X
        Y = 0.5*X
        Residual SD: X = 1, Y = 0.714
      
      class
        Variables: C
        Y = 0.2*C
        Residual SD: C = 1, Y = 0.447

---

    Code
      m <- ml_model("level: a\nY ~ .5*X\nB ~ .5*Y", list(B = binomial), standardized = TRUE)
    Message
      Residual variances that give normal variables a total variance of 1:
        at the a level: Y = 0.75, X = 1

---

    Code
      m <- ml_model("level: a\nY ~ .3*X:X\nlevel: b\nY ~~ .1*Y\nX ~~ .2*X",
        standardized = TRUE)
    Message
      Residual variances that give every variable a total variance of 1:
        at the a level: Y = 0.72, X = 0.8
      Intercepts that give them a mean of 0:
        at the b level: Y = -0.3

