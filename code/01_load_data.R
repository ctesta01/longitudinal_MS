
# read in the CLIMB QOL dataset
climbqol <- readxl::read_xlsx(path = here("data/ClimbQol100625.xlsx"),sheet = 1)

climbbio <- readxl::read_xlsx(path = here("data/ClimBioNeuroQol100625.xlsx"), sheet = 1)

systems <- readxl::read_xlsx(path = here("data/SystemsNeuroqol100625.xlsx"), sheet = 1)
