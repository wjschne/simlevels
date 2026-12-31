# ordinal variables are described with their thresholds

    Code
      print(m)
    Output
      <ml_model> 2 levels: student < class
      
      student
        Variables: Rating, Y, Vocab
        eta_Rating = s*Vocab
        Y = 0.5*Rating
        Thresholds of Rating (logit): -1, 0, 1.5
        Residual SD: Vocab = 1, Y = 1
      
      class
        Variables: Consc
        Random slopes: s
        eta_Rating = 0.4*Consc
        s = 0.5 + 0.2*Consc
        Residual SD: Consc = 1, Rating = 0.548, s = 0.316
        Residual correlations: Rating with s = 0.2

---

    Code
      print(get_equations(m))
    Output
      \begin{aligned}
      &\textbf{Level 1: student} \\
      \text{logit}(P(\text{Rating}_{ij} \le c)) &= \tau_{\text{Rating},c} - \eta_{\text{Rating},ij} \\
      \tau_{\text{Rating}} &= (-1, 0, 1.5) \\
      \eta_{\text{Rating},ij} &= b_{\text{Rating},j} + \text{s}_{j} \, \text{Vocab}_{ij} \\
      \text{Y}_{ij} &= 0.5\text{Rating}_{ij} + e_{\text{Y},ij} \\
      e_{\text{Y},ij} &\sim N(0, 1) \\
      \text{Vocab}_{ij} &\sim N(0, 1) \\
      &\textbf{Level 2: class} \\
      b_{\text{Rating},j} &= 0.4\text{Consc}_{j} + u_{\text{Rating},j} \\
      \text{s}_{j} &= 0.5 + 0.2\text{Consc}_{j} + u_{\text{s},j} \\
      \begin{bmatrix} u_{\text{Rating},j} \\ u_{\text{s},j} \end{bmatrix} &\sim N\left(\begin{bmatrix} 0 \\ 0 \end{bmatrix}, \begin{bmatrix} 0.3 & 0.03464102 \\ 0.03464102 & 0.1 \end{bmatrix}\right) \\
      \text{Consc}_{j} &\sim N(0, 1)
      \end{aligned}

---

    Code
      print(get_equations(one, numbered = TRUE))
    Output
      \begin{aligned}
      &\textbf{Level 1: student} \\
      \Phi^{-1}(P(\text{R}_{ij} \le c)) &= \tau_{c} - \eta_{ij} \\
      \tau &= (0, 1) \\
      \eta_{ij} &= \beta_{0j} + 0.5\text{X}_{ij} \\
      \text{X}_{ij} &\sim N(0, 1) \\
      &\textbf{Level 2: class} \\
      \beta_{0j} &= u_{0j} \\
      u_{0j} &\sim N(0, 1)
      \end{aligned}

