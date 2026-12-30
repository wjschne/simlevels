# the table of a model has every value, on the SD scale

    Code
      as.data.frame(apa_population(quiet(example_models$three_levels)))
    Output
                  Variable Population
      1      Student level           
      2              Skill           
      3           Practice     random
      4        Practice^2^      −2.00
      5    Residual (*SD*)       5.00
      6    Practice (*SD*)       1.00
      7        Class level           
      8              Skill           
      9              Consc       3.00
      10   Residual (*SD*)       3.00
      11      Consc (*SD*)       1.00
      12    Practice slope           
      13             Consc       1.50
      14   Residual (*SD*)       1.00
      15      School level           
      16             Skill           
      17          Constant      50.00
      18         Resources       4.00
      19   Residual (*SD*)       2.00
      20             Consc           
      21         Resources       0.50
      22  Resources (*SD*)       1.00
      23    Practice slope           
      24          Constant       5.00
      25         Resources       1.00
      26   Residual (*SD*)       0.71

