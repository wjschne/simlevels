# equations are written level by level or combined

    Code
      print(get_equations(quiet(example_models$reading)))
    Output
      \begin{aligned}
      &\textbf{Level 1: student} \\
      \text{Reading}_{ij} &= b_{\text{Reading},j} + \text{s\_vocab}_{j} \, \text{Vocab}_{ij} + e_{\text{Reading},ij} \\
      e_{\text{Reading},ij} &\sim N(0, 2500) \\
      \text{Vocab}_{ij} &\sim N(0, 1) \\
      &\textbf{Level 2: class} \\
      b_{\text{Reading},j} &= 500 + 20\text{Consc}_{j} + u_{\text{Reading},j} \\
      \text{s\_vocab}_{j} &= 30 - 4\text{Consc}_{j} + u_{\text{s\_vocab},j} \\
      \begin{bmatrix} u_{\text{Reading},j} \\ u_{\text{s\_vocab},j} \end{bmatrix} &\sim N\left(\begin{bmatrix} 0 \\ 0 \end{bmatrix}, \begin{bmatrix} 625 & -100 \\ -100 & 100 \end{bmatrix}\right) \\
      \text{Consc}_{j} &\sim N(0, 1)
      \end{aligned}

---

    Code
      print(get_equations(quiet(example_models$reading), combined = TRUE))
    Output
      \begin{aligned}
      \text{Reading}_{ij} &= 500 + 30\text{Vocab}_{ij} + 20\text{Consc}_{j} - 4\text{Vocab}_{ij} \, \text{Consc}_{j} \\
      &\quad {} + u_{\text{Reading},j} + u_{\text{s\_vocab},j} \, \text{Vocab}_{ij} + e_{\text{Reading},ij} \\
      \begin{bmatrix} u_{\text{Reading},j} \\ u_{\text{s\_vocab},j} \end{bmatrix} &\sim N\left(\begin{bmatrix} 0 \\ 0 \end{bmatrix}, \begin{bmatrix} 625 & -100 \\ -100 & 100 \end{bmatrix}\right) \\
      \text{Consc}_{j} &\sim N(0, 1) \\
      e_{\text{Reading},ij} &\sim N(0, 2500) \\
      \text{Vocab}_{ij} &\sim N(0, 1)
      \end{aligned}

---

    Code
      print(get_equations(quiet(example_models$three_levels)))
    Output
      \begin{aligned}
      &\textbf{Level 1: student} \\
      \text{Skill}_{ijk} &= b_{\text{Skill},jk} + \text{s\_prac}_{jk} \, \text{Practice}_{ijk} - 2(\text{Practice}_{ijk})^{2} + e_{\text{Skill},ijk} \\
      e_{\text{Skill},ijk} &\sim N(0, 25) \\
      \text{Practice}_{ijk} &\sim N(0, 1) \\
      &\textbf{Level 2: class} \\
      b_{\text{Skill},jk} &= b_{\text{Skill},k} + 3\text{Consc}_{jk} + u_{\text{Skill},jk} \\
      \text{Consc}_{jk} &= b_{\text{Consc},k} + e_{\text{Consc},jk} \\
      \text{s\_prac}_{jk} &= b_{\text{s\_prac},k} + 1.5\text{Consc}_{jk} + u_{\text{s\_prac},jk} \\
      u_{\text{Skill},jk} &\sim N(0, 9) \\
      e_{\text{Consc},jk} &\sim N(0, 1) \\
      u_{\text{s\_prac},jk} &\sim N(0, 1) \\
      &\textbf{Level 3: school} \\
      b_{\text{Skill},k} &= 50 + 4\text{Resources}_{k} + u_{\text{Skill},k} \\
      b_{\text{Consc},k} &= 0.5\text{Resources}_{k} \\
      b_{\text{s\_prac},k} &= 5 + \text{Resources}_{k} + u_{\text{s\_prac},k} \\
      u_{\text{Skill},k} &\sim N(0, 4) \\
      \text{Resources}_{k} &\sim N(0, 1) \\
      u_{\text{s\_prac},k} &\sim N(0, 0.5)
      \end{aligned}

# coefficients can be numbered

    Code
      print(get_equations(m, numbered = TRUE))
    Output
      \begin{aligned}
      &\textbf{Level 1: student} \\
      \text{Reading}_{ij} &= \beta_{0j} + \beta_{1j} \, \text{Vocab}_{ij} + e_{ij} \\
      e_{ij} &\sim N(0, 2500) \\
      \text{Vocab}_{ij} &\sim N(0, 1) \\
      &\textbf{Level 2: class} \\
      \beta_{0j} &= 500 + 20\text{Consc}_{j} + u_{0j} \\
      \beta_{1j} &= 30 - 4\text{Consc}_{j} + u_{1j} \\
      \begin{bmatrix} u_{0j} \\ u_{1j} \end{bmatrix} &\sim N\left(\begin{bmatrix} 0 \\ 0 \end{bmatrix}, \begin{bmatrix} 625 & -100 \\ -100 & 100 \end{bmatrix}\right) \\
      \text{Consc}_{j} &\sim N(0, 1)
      \end{aligned}

---

    Code
      print(get_equations(m, combined = TRUE, numbered = TRUE))
    Output
      \begin{aligned}
      \text{Reading}_{ij} &= 500 + 30\text{Vocab}_{ij} + 20\text{Consc}_{j} - 4\text{Vocab}_{ij} \, \text{Consc}_{j} \\
      &\quad {} + u_{0j} + u_{1j} \, \text{Vocab}_{ij} + e_{ij} \\
      \begin{bmatrix} u_{0j} \\ u_{1j} \end{bmatrix} &\sim N\left(\begin{bmatrix} 0 \\ 0 \end{bmatrix}, \begin{bmatrix} 625 & -100 \\ -100 & 100 \end{bmatrix}\right) \\
      \text{Consc}_{j} &\sim N(0, 1) \\
      e_{ij} &\sim N(0, 2500) \\
      \text{Vocab}_{ij} &\sim N(0, 1)
      \end{aligned}

# numbers have a digit for each level above the outcome

    Code
      print(get_equations(m, numbered = TRUE))
    Output
      \begin{aligned}
      &\textbf{Level 1: a} \\
      \text{Y}_{ijk} &= \beta_{0jk} + 2\text{F}_{ijk} + \beta_{1jk} \, \text{X}_{ijk} + \beta_{20k} \, \text{Z}_{ijk} + e_{ijk} \\
      \text{X}_{ijk} &= b_{\text{X},k} + e_{\text{X},ijk} \\
      e_{ijk} &\sim N(0, 1) \\
      e_{\text{X},ijk} &\sim N(0, 1) \\
      \text{F}_{ijk} &\sim N(0, 1) \\
      \text{Z}_{ijk} &\sim N(0, 1) \\
      &\textbf{Level 2: b} \\
      \beta_{0jk} &= \beta_{00k} + \beta_{01k} \, \text{W}_{jk} + u_{0jk} \\
      \beta_{1jk} &= \beta_{10k} + 3\text{W}_{jk} + \beta_{11k} \, \text{W2}_{jk} + u_{1jk} \\
      u_{0jk} &\sim N(0, 1) \\
      \text{W}_{jk} &\sim N(0, 1) \\
      \text{W2}_{jk} &\sim N(0, 1) \\
      u_{1jk} &\sim N(0, 1) \\
      &\textbf{Level 3: c} \\
      \beta_{00k} &= 5 \\
      b_{\text{X},k} &= u_{\text{X},k} \\
      \beta_{10k} &= 7 \\
      \beta_{20k} &= 9 \\
      \beta_{01k} &= 6 \\
      \beta_{11k} &= 8 + u_{11k} \\
      u_{\text{X},k} &\sim N(0, 1) \\
      u_{11k} &\sim N(0, 1)
      \end{aligned}

