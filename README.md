# Atari Go AI Game: Multiparadigm Programming in Scala (University Project)

![Scala](https://img.shields.io/badge/Scala-2.13%2B-DC322F?style=for-the-badge&logo=scala&logoColor=white)
![JavaFX](https://img.shields.io/badge/GUI-JavaFX%20FXML-ED8B00?style=for-the-badge)
![Paradigms](https://img.shields.io/badge/Paradigms-Functional%20%7C%20Object--Oriented-blue?style=for-the-badge)
![Status](https://img.shields.io/badge/Status-Completed-success?style=for-the-badge)

> **University Project**: Multiparadigm Programming Principles (Princípios de Programação Multiparadigma) course. Developed to showcase seamless integration of pure functional programming (immutability, higher-order functions, recursion) alongside object-oriented graphical state management.

## 📌 Executive Summary

This repository contains a full graphical desktop implementation of the **Atari Go** board game (the traditional capturing variant of Go / Baduk) engineered in **Scala** with a responsive **JavaFX** user interface (`Controller.fxml`). 

The application supports both local human-vs-human matches and an autonomous **Artificial Intelligence opponent** (`IA.scala`) equipped with heuristic evaluation logic (`MyRandom.scala`, `Functions.scala`).

---

## 🚀 Key Features & Multiparadigm Architecture

- **Functional Game Logic (`Functions.scala`, `IA.scala`)**:
  - Pure functional transformations evaluating liberty counts, flood-filling captured stone groups, and calculating valid moves without side effects.
  - Immutability patterns enforcing clean board history auditing.
- **Object-Oriented UI Controller (`Controller.scala`)**: Encapsulates JavaFX event handlers, canvas rendering, and user dialog interactions.
- **Custom Game File Input/Output (`IO_Utils.scala`)**: Game saving and loading utilities serializing board state snapshots.

---

## 🛠️ Repository Structure

```text
└── Final/
    └── src/
        ├── Controller.fxml   # JavaFX GUI layout manifest
        ├── Controller.scala  # GUI lifecycle and click event binding
        ├── Functions.scala   # Pure functional Go capture algorithms
        ├── IA.scala          # Autonomous AI opponent decision logic
        ├── IO_Utils.scala    # Serialization and state persistence
        ├── Main.scala        # Primary application configuration
        ├── MyRandom.scala    # Controlled stochastic move generator
        └── RunApp.scala      # Runtime launcher
```

---

## 💻 Running the Game

### Prerequisites
Ensure Java JDK 11+ and Scala 2.13+ are installed with JavaFX support.

### Run via sbt / IntelliJ
Open the `Final/` directory as an sbt or IntelliJ Scala project and execute `RunApp.scala`.

```bash
# Compile and run via terminal (assuming sbt or scalac classpath configured)
scala Final/src/RunApp.scala
```