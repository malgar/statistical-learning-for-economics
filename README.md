# Statistical Learning for Economics: R programs

Material docente en abierto de la Universidad Rey Juan Carlos.

- Author: Miguel Álvarez García (ORCID: <https://orcid.org/0000-0002-7671-3440>)
- Date: December 2026
- Subject: Superior Statistic (2276044), Grado en Economía (inglés), Universidad Rey Juan Carlos
- Deposited in: BURJC Digital, <https://burjcdigital.urjc.es>, with the book "Statistical Learning for Economics"
- Licence: MIT (see `LICENSE`)

## How to run the scripts

Install R and RStudio. Run every script from the folder that contains `data/`. The packages that each script needs are at its beginning.

- `data/burgo_stores.csv`, `data/burgo_stores_clean.csv`: synthetic data created for this course. They are in the datasets file of the same deposit in BURJC Digital (`Statistical_Learning_for_Economics_datasets.zip`).
- `data/motor_insurance.csv`: not included. Run `get_motor_insurance.R` once to download the data from its source (R package CASdatasets, GPL >= 2) and create the file.

## Scripts

| Script | What it does | Unit and task |
|---|---|---|
| `unit1_lab_r_basics.R` | First steps in R: objects, data types, lists and loading a file | 1 |
| `unit2_lab_eda_template.R` | Exploratory analysis in fifteen steps, to be completed in class | 2 |
| `unit2_lab_eda_complete.R` | The complete exploratory analysis, written with an AI tool and reviewed in class | 2 |
| `unit3_task3_linear_regression.R` | Linear regression, prediction and training and test sets | 3; Task 3 |
| `unit4_lab_classification.R` | KNN, logistic regression and LDA for the insurer’s claims | 4; Task 4 |
| `unit4_lab_classification_extended.R` | The same analysis with more predictors and measures | 4; Task 4 |
| `unit5_lab_resampling.R` | Validation set, k-fold and leave-one-out cross-validation | 5 |
| `unit5_task5_resampling.R` | Cross-validation on BURGO, with questions | 5; Task 5 |
| `unit6_lab_model_selection.R` | Choice of classifier and predictors with cross-validation | 6; Task 6 |
| `unit6_task7_model_selection.R` | Forward selection, ridge and lasso, with five mistakes to find | 6; Task 7 |
| `unit7_lab_pca_fa.R` | Principal components and factor analysis | 7 |
| `unit7_lab_clustering.R` | K-means, hierarchical clustering and PCA before clustering | 7 |
| `unit8_lab_trees.R` | Trees, bagging, random forests and boosting | 8 |
| `get_motor_insurance.R` | Downloads and prepares the motor insurance data | 4 to 7 |

The file `unit2_lab_eda_prompt.md` shows the prompt used to obtain `unit2_lab_eda_complete.R`.

## Declaración sobre el uso de herramientas de inteligencia artificial generativa

Durante el proceso de elaboración de estos materiales, desarrollado entre julio y diciembre de 2026, se han utilizado herramientas de inteligencia artificial generativa (IAG) de generación y corrección de texto y de generación de código fuente, concretamente Claude, de Anthropic, y ChatGPT, de OpenAI, en distintas versiones de sus respectivos modelos disponibles durante dicho periodo.

**Programas de ordenador:** los scripts de R parten de programas desarrollados por el autor en cursos anteriores. A partir de estos programas, de los nuevos conjuntos de datos y de las especificaciones definidas por el autor, las herramientas de IAG se han utilizado para adaptar, ampliar y depurar el código, apoyar la comprobación de los resultados esperados y revisar lingüísticamente los enunciados y las explicaciones que acompañan al código. El autor ha revisado, ejecutado, validado y aprobado el código final y los resultados obtenidos.

Todos los materiales resultantes del uso de herramientas de inteligencia artificial generativa han sido revisados, editados, validados y aprobados por el autor, que asume la plena responsabilidad sobre la exactitud de los contenidos, la corrección de los procedimientos estadísticos y computacionales, su adecuación pedagógica y la versión final de la obra.

La declaración completa, con todos los materiales, está en el libro.
