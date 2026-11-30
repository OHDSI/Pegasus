# Pegasus <a href="https://github.com/OHDSI/Pegasus"><img src="extras/LogoSmall.png" align="right" height="138" alt="Pegasus website" /></a>

## Introduction

Phenotype Evaluation and Generation by AI-assisted Synthesis & User Specifications (Pegasus) is an R package for generating and evaluating cohort definitions.
This package provides the back-end to the [PegasusShiny](https://github.com/OHDSI/PegasusShiny) Shiny app, although it can also be run on its own.


### Clinical definition refinement

The process starts by creating a clinical definition of the phenotype. This is done through interaction with a Large Language Model (LLM), which will ask the user questions where ambiguity remains.
The intent is to capture what the phenotype is, not how one would detect it in an observational database. 


### Concept set construction

Through various steps, relevant concept sets are constructed for the phenotype. This includes all symptoms, treatments, diagnostics procedures, etc.


### Cohort definition construction

Using the created concept sets, cohort definitions are created. Pegasus currently supports two approaches:

1. Templates, using the [PhenotypeTemplates](https://github.com/OHDSI/PhenotypeTemplates) packages.
2. Agentic, using an internal agentic system named 'MonoFlow'.

Additionally, users can bring their own cohort definitions.


### Cohort definition evaluation

All cohort definitions for a phenotype can be evaluated. Currently, only evaluation using the [Keeper](https://github.com/OHDSI/Keeper) package, with LLM as reviewers, is supported.


## Technology

Pegasus is an R package.


## Installation

1. See the instructions [here](https://ohdsi.github.io/Hades/rSetup.html) for configuring your R environment, including Java.

2. Install `Pegasus` from GitHub:

    ```r
    install.packages("remotes")
    remotes::install_github("ohdsi/Pegasus")
    ```


## System Requirements

Requires R (version 4.1.0 or higher). 


## User Documentation

Documentation can be found on the [package website](https://ohdsi.github.io/Pegasus/).

PDF versions of the documentation are also available:

* Package manual: [Keeper manual](https://raw.githubusercontent.com/OHDSI/Pegasus/main/extras/Keeper.pdf) 


Support
=======
* Developer questions/comments/feedback: <a href="http://forums.ohdsi.org/c/developers">OHDSI Forum</a>
* We use the <a href="https://github.com/OHDSI/Pegasus/issues">GitHub issue tracker</a> for all bugs/issues/enhancements


Contributing
============
Read [here](https://ohdsi.github.io/Hades/contribute.html) how you can contribute to this package.


## License
Pegasus is licensed under Apache License 2.0


## Development

Under development. Do not use.

