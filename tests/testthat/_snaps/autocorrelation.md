# autocorrelations are described

    Code
      print(m)
    Output
      <ml_model> 2 levels: occasion < person
      Supplied values: time
      
      occasion
        Variables: Y, X, time
        Y = s*time + 0.5*X
        Residual SD: X = 2, Y = 3
        Residual autocorrelations: Y = 0.5 (by time), X = -0.3
      
      person
        Random slopes: s
        Y = 50
        s = 2
        Residual SD: Y = 5, s = 1

---

    Code
      print(get_equations(m))
    Output
      \begin{aligned}
      &\textbf{Level 1: occasion} \\
      \text{Y}_{ij} &= b_{\text{Y},j} + \text{s}_{j} \, \text{time}_{ij} + 0.5\text{X}_{ij} + e_{\text{Y},ij} \\
      e_{\text{Y},ij} &\sim N(0, 9) \\
      \text{cor}(e_{\text{Y},ij}, e_{\text{Y},i'j}) &= 0.5^{|\text{time}_{ij} - \text{time}_{i'j}|} \\
      \text{X}_{ij} &\sim N(0, 4) \\
      \text{cor}(\text{X}_{ij}, \text{X}_{i'j}) &= (-0.3)^{|i - i'|} \\
      &\textbf{Level 2: person} \\
      b_{\text{Y},j} &= 50 + u_{\text{Y},j} \\
      \text{s}_{j} &= 2 + u_{\text{s},j} \\
      u_{\text{Y},j} &\sim N(0, 25) \\
      u_{\text{s},j} &\sim N(0, 1)
      \end{aligned}

