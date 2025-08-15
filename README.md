# 2025-SMT-Data-Challenge
Made for the 2025 SMT Data Challenge, this code generates a Throw Decision Statistic (TDS) based on the decision quality of an outfielder's throw home. The code generates columns for the PAM model, PAM itself, decision trees, as well as several visualizations. Made for the 2025 SMT Data Challenge, this code generates a Throw Decision Statistic (TDS) based on the decision quality of an outfielder's throw home.

TDS is determined from first clustering similar throws, then using these clusters in different decision trees based on the rpart package. This allows predictions based on the real qualities of a throw.

The PAM model clusters on multiple continuous and categorical variables: throw speed, throw distance to home, the speed of runners at different points in the play, distance change of runners at certain points/if they attempted to another base, distance change of the catcher regarding home plate, if the catcher fielded the throw clean, and if the throw beat the runner.

For a more detailed explanation: https://docs.google.com/document/d/1ssPivgisJxbQzNIaZ7x1VZ0AEzaRJ_miZzLYFiJW35Y/edit?usp=sharing
