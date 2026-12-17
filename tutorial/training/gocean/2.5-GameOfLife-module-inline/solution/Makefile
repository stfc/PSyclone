EXE = gol
API = gocean

# The rules to apply the script are defined in common.mk
SCRIPT = ./inline.py

include ../../common.mk

test:
	SCRIPT=./inline.py $(MAKE) test-default
	cat time_step_alg_mod_psy.f90 | grep -iq "count_neighbours_code_inlined_"
	cat time_step_alg_mod_psy.f90 | grep -iq "compute_born_code_inlined_"
	cat time_step_alg_mod_psy.f90 | grep -iq "compute_die_code_inlined_"
	cat time_step_alg_mod_psy.f90 | grep -iq "combine_code_inlined_"
