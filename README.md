# WNBA Popularity Analysis

An empirical data science project analyzing WNBA player popularity and referee recognition using historical game, attendance, team, and player data from 2015–2026.

## Overview

This project investigates two questions:

1. Which WNBA players attract the largest audiences?
2. Which WNBA referees receive the league's highest-profile game assignments?

We developed separate quantitative measures for players and referees, using game attendance as a proxy for player popularity and playoff assignments as an indicator of league trust in referees.

## Methodology

### 1. Player Popularity: Multiple Linear Regression

Developed a multiple linear regression model to estimate game attendance while controlling for:

- Season
- Home and visiting teams
- Average home and visiting team points
- Playoff status
- Weekend games

Calculated attendance residuals for players with more than 60 games played to identify players associated with attendance above model predictions.

**Key findings:**

- The model achieved an adjusted R-squared of 0.544 across 2,528 observations.
- Caitlin Clark ranked first, with an average attendance residual of 3,301.95.
- Makayla Timpson and Aliyah Boston ranked second and third, respectively.

### 2. Referee Recognition: Playoff Assignment Analysis

Developed a separate measure of referee recognition based on assignments to high-profile games, including playoff games, semifinals, and the WNBA Finals.

Analyzed 2,884 games from 2015–2026 and ranked referees with at least 60 career games by their postseason assignments.

**Key findings:**

- Maj Forsberg, Roy Gulbeyan, and Eric Brewton each officiated 19 Finals games.
- These three referees were assigned to playoff games approximately twice as often as the league-wide average.
- Results suggest a concentration of high-profile assignments among a small group of officials.

## Individual Contributions

- **Referee Assignment Analysis (Primary Contribution):** Independently conducted the full referee analysis, including data cleaning, referee name standardization, playoff round classification, assignment analysis, and interpretation of postseason assignment patterns to identify officials most frequently entrusted with high-profile games.
- **Player Popularity Analysis (Partial Contribution):** Contributed to the development and interpretation of the multiple linear regression model used to estimate player popularity through attendance residuals.

## Technical Skills & Tools

- **Programming:** R
- **Statistical Methods:** Multiple linear regression, residual analysis, descriptive statistics
- **Data Processing:** Data cleaning, dataset integration, data transformation
- **Statistical Interpretation:** Regression coefficients, adjusted R-squared, t-statistics, p-values
- **Data Visualization:** Statistical figures and analytical tables

## Repository Structure

- `code/`: R source code and generated HTML tables.
- `data/`: Datasets used in the analysis.
- `report/`: Final research report.

## Limitations

The attendance model uses observational data and cannot establish that individual players caused changes in attendance. In particular, player-level residuals may reflect broader league-wide attendance trends and the influence of teammates.

The referee analysis measures league trust through postseason assignments rather than popularity among fans. Assignment patterns may also reflect factors such as referee availability, seniority, and league scheduling.

## Authors

- Tyler Chan
- Angie Zhou
- Jessica Zhang

**Course:** Statistics 15  
**University:** University of California, Los Angeles (UCLA)
