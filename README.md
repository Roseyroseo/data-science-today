# The Current State of Data Science: Tools of the Trade, Compensation and Representation

**Rosey Gutierrez & Jill Nomura** · DSC 190, UC San Diego · Fall 2024

📄 **[Read the full report (PDF)](Report.pdf)**

Data science shapes decisions in nearly every industry, but who actually does the work? We used the **2020 Kaggle Machine Learning & Data Science Survey** (20,036 responses) to look at the field's demographics, career paths, tools, and pay. Then we compared who answered the survey with the world's population, to ask whether the field is representative of the people its models affect.

## Research questions

1. **Representation by role:** How are age and gender distributed across roles like Data Scientist, ML Engineer, and Research Scientist?
2. **Careers by region:** What are the most common roles, and how do they vary by country?
3. **Tools of the trade:** Which languages, tools, and cloud products do data scientists use, and do they differ from other respondents?
4. **Education and pay:** How does education relate to compensation, and can education alone predict salary?
5. **Advanced analysis:** Do survey respondents reflect the global population by gender and country of residence, and what are the consequences if they don't?

## Key findings

- **Men are the large majority in every role.** They are 75% or more of respondents in most roles, including 85.8% of ML engineers and 87.1% of product managers. Even the roles with the most women (Statistician, Research Scientist) are under 25% women.
- **The workforce skews young.** Ages 25–29 are the largest group in most roles. Machine Learning Engineer has the most right-skewed age distribution (skewness 1.56), which we read as a sign of high demand drawing in new entrants.
- **Career paths differ by region.** "Student" is the most common response in countries like China (49.8%), India, Pakistan, and Indonesia. "Data Scientist" leads in the US, UK, Canada, Germany, France, and Australia.
- **Data scientists use a distinct toolkit.** Python, Jupyter, SQL, R, and VS Code lead. A chi-square test (Monte Carlo, 10,000 simulations) showed that tool usage differs significantly between data scientists and other respondents.
- **Education matters for pay but explains little of it.** Pay differs significantly by education level (ANOVA, p < 2e-16), and doctorates earn the most on average. But a regression on education alone explains only 2.8% of the variance in pay (adjusted R²), with a mean absolute error of about $40,900.
- **The survey does not reflect the world.** Respondents were 78.8% men, 19.4% women, and 1.8% another gender, against an assumed global split of 48% / 48% / 4%. Responses are concentrated in India, the US, and Brazil, and much of Africa and many smaller countries are barely represented.

## Methods

- **Cleaning:** We dropped blank and invalid answers, mapped age ranges to groups and midpoints, simplified education levels, and standardized country names so they could be joined to population data. Self-reported compensation ranges (like `50,000-59,999`) were cleaned of currency symbols and encoding problems, then converted to their midpoints.
- **Statistics:** Proportions by role and region, skewness of age distributions, a chi-square test of independence with simulated p-values, a one-way ANOVA, and linear regression evaluated with mean absolute error.
- **Visualization:** ggplot2 bar charts, box plots, histograms, and heatmaps.
- **Population comparison:** We compared each country's share of survey respondents with its share of the 2020 world population. For gender, we assumed a global split of 48% men, 48% women, and 4% people of other genders.

## Repository contents

```
├── Report.pdf              Final report (knitted from Code.Rmd)
├── Code.Rmd                R Markdown source for the report: all code and writing
├── Analysis.R              The analysis code as a plain R script, without the report text
├── survey_data.csv         2020 Kaggle ML & DS Survey responses (~25 MB)
├── world_population.csv    Population by country, including 2020
├── supplementary_data/
│   ├── kaggle_survey_2020_methodology.pdf     How the survey was run, and who saw which questions
│   └── kaggle_survey_2020_answer_choices.pdf  Every question and answer choice
└── docs/                   Images used in this README
```

`Code.Rmd` is the most complete version. `Analysis.R` is an earlier script version that doesn't include the age-skewness histograms from Question 1.

## Reproduce the analysis

**Requirements:** [R](https://cran.r-project.org/) 4.x. [RStudio](https://posit.co/download/rstudio-desktop/) is recommended.

1. Clone or download this repository:
   ```bash
   git clone https://github.com/Roseyroseo/data-science-today.git
   ```
2. Install the packages (one time):
   ```r
   install.packages(c("dplyr", "ggplot2", "readr", "tidyr", "stringr",
                      "broom", "knitr", "purrr", "moments", "rmarkdown"))
   ```
3. Set the repository folder as your working directory, since the code reads the CSV files by relative path. In RStudio, use *Session → Set Working Directory → To Source File Location*.
4. Then either:
   - **Rebuild the report:** open `Code.Rmd` and click **Knit**, or run `rmarkdown::render("Code.Rmd")`. Knitting to PDF needs LaTeX. If you don't have it, run `install.packages("tinytex"); tinytex::install_tinytex()` once.
   - **Run the analysis only:** open `Analysis.R` and click **Source**, or run `Rscript Analysis.R` from a terminal.

## Data sources

- **Kaggle 2020 Machine Learning & Data Science Survey**: [kaggle.com/c/kaggle-survey-2020](https://www.kaggle.com/c/kaggle-survey-2020). Kaggle's methodology and answer-choice documents are in `supplementary_data/`. Some questions were only shown to some respondents (for example, based on experience), which matters for interpreting missing values. The survey groups countries with few respondents under "Other."
- **World population by country (1970–2022)**: [World Population Dataset on Kaggle](https://www.kaggle.com/datasets/iamsouravbanerjee/world-population-dataset). We used the `2020 Population` and `World Population Percentage` columns.

## Limitations

- Kaggle's respondents are a self-selected sample of its own users, so they aren't a random sample of the data science workforce. The representation findings describe who took the survey, and point to, rather than prove, the makeup of the field.
- Compensation was reported in ranges, and using midpoints lowers the averages. The patterns between education levels still hold.
- There's no reliable global figure for people of genders other than man or woman, so the 4% benchmark is an assumption made to include them in the comparison.

## References

1. [The Gender Gap in STEM: Still Gaping in 2023](https://professionalprograms.mit.edu/blog/leadership/the-gender-gap-in-stem/), MIT Professional Education
2. [Bias and fairness in machine learning and artificial intelligence](https://doi.org/10.1016/B978-0-12-821392-6.00006-6)
