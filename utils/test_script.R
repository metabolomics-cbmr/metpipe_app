##### ------------------------- Randomization ---------------------------- #####
library(tidyverse)

### Test with fixed position
template = "example_data/Example_01_02_fixed_position.xlsx"
rand.method = "complete" # "none" "complete" "block

sample.initial = c()
sample.cycle = c()
sample.final = c()
cycle.size = 8

plate.x = as.character(1:12)
plate.y = c('A', 'B', 'C', 'D', 'E', 'F', 'G', 'H') 
plate.nr = 20
one.vial = c("sol")
plate.separate = c("PO")

sample.position.fixed = TRUE
number.side = FALSE
number.reverse = FALSE

within_subject_factor = c()
nr.subj.per.block = 4
adjust.thres = 0.5

example <- generate_sample_list( template,
                                  sample.initial = sample.initial,
                                  sample.cycle = sample.cycle,
                                  sample.final = sample.final,
                                  cycle.size = cycle.size,
                                  rand.method = rand.method, # "none" "complete" "block"
                                  plate.x = plate.x,
                                  plate.y = plate.y,
                                  plate.nr = plate.nr,
                                  one.vial = one.vial,
                                  plate.separate = plate.separate,
                                  nr.subj.per.block = nr.subj.per.block,
                                  sample.position.fixed = sample.position.fixed
)
