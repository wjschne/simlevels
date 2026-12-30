# equations are written level by level or combined

    Code
      print(get_equations(quiet(example_models$reading)))
    Output
      \begin{aligned}
      &\textbf{Level 1: student} \\
      \text{Reading}_{ij} &= b_{j}^{\text{Reading}} + \text{s\_vocab}_{j} \, \text{Vocab}_{ij} + e_{ij}^{\text{Reading}} \\
      e_{ij}^{\text{Reading}} &\sim N(0, 2500) \\
      \text{Vocab}_{ij} &\sim N(0, 1) \\
      &\textbf{Level 2: class} \\
      b_{j}^{\text{Reading}} &= 500 + 20\text{Consc}_{j} + u_{j}^{\text{Reading}} \\
      \text{s\_vocab}_{j} &= 30 - 4\text{Consc}_{j} + u_{j}^{\text{s\_vocab}} \\
      \begin{bmatrix} u_{j}^{\text{Reading}} \\ u_{j}^{\text{s\_vocab}} \end{bmatrix} &\sim N\left(\begin{bmatrix} 0 \\ 0 \end{bmatrix}, \begin{bmatrix} 625 & -100 \\ -100 & 100 \end{bmatrix}\right) \\
      \text{Consc}_{j} &\sim N(0, 1)
      \end{aligned}

---

    Code
      print(get_equations(quiet(example_models$reading), combined = TRUE))
    Output
      \begin{aligned}
      \text{Reading}_{ij} &= 500 + 30\text{Vocab}_{ij} + 20\text{Consc}_{j} - 4\text{Vocab}_{ij} \, \text{Consc}_{j} \\
      &\quad {} + u_{j}^{\text{Reading}} + u_{j}^{\text{s\_vocab}} \, \text{Vocab}_{ij} + e_{ij}^{\text{Reading}} \\
      \begin{bmatrix} u_{j}^{\text{Reading}} \\ u_{j}^{\text{s\_vocab}} \end{bmatrix} &\sim N\left(\begin{bmatrix} 0 \\ 0 \end{bmatrix}, \begin{bmatrix} 625 & -100 \\ -100 & 100 \end{bmatrix}\right) \\
      \text{Consc}_{j} &\sim N(0, 1) \\
      e_{ij}^{\text{Reading}} &\sim N(0, 2500) \\
      \text{Vocab}_{ij} &\sim N(0, 1)
      \end{aligned}

---

    Code
      print(get_equations(quiet(example_models$three_levels)))
    Output
      \begin{aligned}
      &\textbf{Level 1: student} \\
      \text{Skill}_{ijk} &= b_{jk}^{\text{Skill}} + \text{s\_prac}_{jk} \, \text{Practice}_{ijk} - 2(\text{Practice}_{ijk})^{2} + e_{ijk}^{\text{Skill}} \\
      e_{ijk}^{\text{Skill}} &\sim N(0, 25) \\
      \text{Practice}_{ijk} &\sim N(0, 1) \\
      &\textbf{Level 2: class} \\
      b_{jk}^{\text{Skill}} &= b_{k}^{\text{Skill}} + 3\text{Consc}_{jk} + u_{jk}^{\text{Skill}} \\
      \text{Consc}_{jk} &= b_{k}^{\text{Consc}} + e_{jk}^{\text{Consc}} \\
      \text{s\_prac}_{jk} &= b_{k}^{\text{s\_prac}} + 1.5\text{Consc}_{jk} + u_{jk}^{\text{s\_prac}} \\
      u_{jk}^{\text{Skill}} &\sim N(0, 9) \\
      e_{jk}^{\text{Consc}} &\sim N(0, 1) \\
      u_{jk}^{\text{s\_prac}} &\sim N(0, 1) \\
      &\textbf{Level 3: school} \\
      b_{k}^{\text{Skill}} &= 50 + 4\text{Resources}_{k} + u_{k}^{\text{Skill}} \\
      b_{k}^{\text{Consc}} &= 0.5\text{Resources}_{k} \\
      b_{k}^{\text{s\_prac}} &= 5 + \text{Resources}_{k} + u_{k}^{\text{s\_prac}} \\
      u_{k}^{\text{Skill}} &\sim N(0, 4) \\
      \text{Resources}_{k} &\sim N(0, 1) \\
      u_{k}^{\text{s\_prac}} &\sim N(0, 0.5)
      \end{aligned}

