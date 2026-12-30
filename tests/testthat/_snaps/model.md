# models print

    Code
      print(quiet(example_models$reading))
    Output
      <ml_model> 2 levels: student < class
      
      student
        Variables: Reading, Vocab
        Reading = s_vocab*Vocab
        Residual SD: Reading = 50, Vocab = 1
      
      class
        Variables: Consc
        Random slopes: s_vocab
        Reading = 500 + 20*Consc
        s_vocab = 30 - 4*Consc
        Residual SD: Consc = 1, Reading = 25, s_vocab = 10
        Residual correlations: Reading with s_vocab = -0.4

---

    Code
      print(quiet(example_models$three_levels))
    Output
      <ml_model> 3 levels: student < class < school
      
      student
        Variables: Skill, Practice
        Skill = s_prac*Practice - 2*Practice^2
        Residual SD: Practice = 1, Skill = 5
      
      class
        Variables: Consc
        Random slopes: s_prac
        Skill = 3*Consc
        s_prac = 1.5*Consc
        Residual SD: Consc = 1, Skill = 3, s_prac = 1
      
      school
        Variables: Resources
        Skill = 50 + 4*Resources
        s_prac = 5 + 1*Resources
        Consc = 0.5*Resources
        Residual SD: Resources = 1, Skill = 2, s_prac = 0.707

