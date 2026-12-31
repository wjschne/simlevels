# models with families are described on the scale of the link

    Code
      print(m)
    Output
      <ml_model> 2 levels: student < school
      
      student
        Variables: Absences, Dropout, GPA
        mean(Absences) = 5 - 0.9*GPA
        logit(P(Dropout = 1)) = s*Absences - 0.6*GPA
        Residual SD: GPA = 1
      
      school
        Variables: Group
        Random slopes: s
        logit(P(Dropout = 1)) = -4 - 1*Group
        s = 0.7
        Residual SD: Dropout = 2, Group = 1, s = 0.316
        Residual correlations: Dropout with s = 0.3

---

    Code
      print(get_equations(m))
    Output
      \begin{aligned}
      &\textbf{Level 1: student} \\
      \text{Absences}_{ij} &\sim \text{Poisson}(\lambda_{ij}^{\text{Absences}}) \\
      \lambda_{ij}^{\text{Absences}} &= 5 - 0.9\text{GPA}_{ij} \\
      \text{Dropout}_{ij} &\sim \text{Bernoulli}(\pi_{ij}^{\text{Dropout}}) \\
      \text{logit}(\pi_{ij}^{\text{Dropout}}) &= b_{j}^{\text{Dropout}} + \text{s}_{j} \, \text{Absences}_{ij} - 0.6\text{GPA}_{ij} \\
      \text{GPA}_{ij} &\sim N(0, 1) \\
      &\textbf{Level 2: school} \\
      b_{j}^{\text{Dropout}} &= -4 - \text{Group}_{j} + u_{j}^{\text{Dropout}} \\
      \text{s}_{j} &= 0.7 + u_{j}^{\text{s}} \\
      \begin{bmatrix} u_{j}^{\text{Dropout}} \\ u_{j}^{\text{s}} \end{bmatrix} &\sim N\left(\begin{bmatrix} 0 \\ 0 \end{bmatrix}, \begin{bmatrix} 4 & 0.1897367 \\ 0.1897367 & 0.1 \end{bmatrix}\right) \\
      \text{Group}_{j} &\sim N(0, 1)
      \end{aligned}

---

    Code
      print(get_equations(m, combined = TRUE))
    Output
      \begin{aligned}
      \text{Absences}_{ij} &\sim \text{Poisson}(\lambda_{ij}^{\text{Absences}}) \\
      \lambda_{ij}^{\text{Absences}} &= 5 - 0.9\text{GPA}_{ij} \\
      \text{Dropout}_{ij} &\sim \text{Bernoulli}(\pi_{ij}^{\text{Dropout}}) \\
      \text{logit}(\pi_{ij}^{\text{Dropout}}) &= -4 + 0.7\text{Absences}_{ij} - 0.6\text{GPA}_{ij} - \text{Group}_{j} \\
      &\quad {} + u_{j}^{\text{Dropout}} + u_{j}^{\text{s}} \, \text{Absences}_{ij} \\
      \begin{bmatrix} u_{j}^{\text{Dropout}} \\ u_{j}^{\text{s}} \end{bmatrix} &\sim N\left(\begin{bmatrix} 0 \\ 0 \end{bmatrix}, \begin{bmatrix} 4 & 0.1897367 \\ 0.1897367 & 0.1 \end{bmatrix}\right) \\
      \text{Group}_{j} &\sim N(0, 1) \\
      \text{GPA}_{ij} &\sim N(0, 1)
      \end{aligned}

