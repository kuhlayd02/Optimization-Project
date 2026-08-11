# Optimization-Project
Optimization Project under the course CMSC 150

# Greenvale Optimization Engine

**Course:** CMSC 150 - Numerical and Symbolic Computation
**Author:** Jane Clyde D. Rubian  
**Student ID:** 2022-XXXXX 

An R Shiny interactive web application that applies Linear Programming (LP) via a custom **Big M Simplex Algorithm** to minimize environmental mitigation costs while satisfying targeted pollutant reduction thresholds.

---

## 📌 Overview

The **Greenvale Optimization Engine** assists decision-makers in evaluating up to 30 candidate pollution mitigation projects across 10 priority pollutants (e.g., CO2, NOx, PM2.5). Users can dynamically enable or disable specific projects, run the optimization pipeline, and visually inspect both the optimal project allocation and step-by-step tableau iterations of the Simplex solver.

---

## ✨ Features

* **Custom Simplex Implementation:** Built-in Big M Linear Programming solver written in base R without external optimization library dependencies.
* **Dynamic Constraint Formulation:** Allows users to select or deselect specific projects from a list of 30 choices.
* **Step-by-Step Algorithmic Transparency:** Interactive pagination to view the tableau state and basic solutions at every iteration step.
* **Initial vs. Final Overview:** Side-by-side comparison of the initial setup tableau and the final optimal state.
* **Modern Interface:** High-contrast, dark-mode GUI styled with custom CSS in R Shiny.

---

## 📐 Mathematical Model Setup

The system models a **Cost Minimization** problem converted into a maximization framework via the **Big M Method**:

* **Decision Variables:** $x_i$ — Number of units implemented for project $i$ (where $0 \le x_i \le 20$).
* **Objective Function:** Minimize Total Cost $= \sum_{i=1}^{30} (\text{Cost}_i \cdot x_i)$
* **Constraints:**
  1. **Pollutant Targets:** $\sum_{i=1}^{30} (\text{Pollutant}_{j,i} \cdot x_i) \ge \text{minPollutant}_j$ for each pollutant $j \in \{1, \dots, 10\}$
  2. **Project Bounds:** $0 \le x_i \le \text{maxProject}_i$ (where non-selected projects are bounded by $x_i = 0$)

---

## 📁 Repository Structure & Data Requirements

```text
.
├── app.R              # Complete R Shiny application code (UI, Server, & Simplex solver)
├── reductions.csv     # Required dataset containing project costs and reduction factors
└── README.md          # Project documentation
