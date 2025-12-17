# Slaying the Undead: How Long Does It Take to Kill Zombie Papers?
Replication kit: Data and codes used in the paper "Slaying the Undead: How Long Does It Take to Kill Zombie Papers?" written by Marc Joëts and Valérie Mignon, _Research Policy_, Volume 55, Issue 2, March 2026.

This replication kit includes all the necessary data and R scripts to reproduce the results and figures presented in the manuscript and appendix. 

**Contents**:  
- *retraction_survivalV3.xlsx*: The main dataset used in the core analysis (asdescribed in Section 3.1 of the paper). All figures and tables are generated from this file, except for the robustness checks discussed below.  
- *retraction_survival2_new.xlsx*: An extended version of the dataset, whichincludes additional dummy variables for predatory and grey publishers(Section 3.1). It is used exclusively for Table B.3 in Appendix B.2.  
- *Slaying_the_Undead.R*: The main R script that replicates tables and figuresfrom the paper. While not all commands follow the paper’s order, detailed comments are included for orientation.  

**Warnings**:  
- All paths to local directories are redacted as .... You are responsible for adjusting these paths on your machine.  
- Some visualizations (e.g., Figures 1, 2, 3, 4, 5 in the core, and Figures A.1 andA.2 in Appendix A) were generated outside R (using Excel or Tableau) and are therefore not reproducible via the R script.  

**Requirements**:  
- R (latest stable version recommended)  
- RStudio  
- Required packages: see top of the .R script  
- Internet access may be necessary for package installation  

Before running the code, please ensure that:  
- All packages listed in the script are installed and loaded  
- The working directory is correctly set to where the data files are located  
