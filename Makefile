#==========================================================
#* Makefile for stand-alone CaMa-Flood (+ dynamic levee)
#==========================================================
include   ../adm/Mkinclude

#=============================
# module objects
OBJECTS=\
parkind1.o \
yos_cmf_input.o   \
yos_cmf_time.o    \
yos_cmf_map.o     \
yos_cmf_prog.o    \
yos_cmf_diag.o    \
cmf_utils_mod.o   \
\
cmf_calc_outflw_mod.o   \
cmf_calc_pthout_mod.o   \
cmf_calc_fldstg_mod.o   \
cmf_calc_stonxt_mod.o   \
cmf_calc_diag_mod.o     \
cmf_opt_outflw_mod.o    \
\
cmf_ctrl_mpi_mod.o \
cmf_ctrl_damout_mod.o \
cmf_ctrl_tracer_mod.o   \
dyn_levhgt.o            \
cmf_ctrl_levee_mod.o    \
cmf_ctrl_forcing_mod.o  \
cmf_ctrl_boundary_mod.o \
cmf_ctrl_output_mod.o   \
cmf_ctrl_restart_mod.o  \
cmf_ctrl_physics_mod.o  \
cmf_ctrl_time_mod.o     \
cmf_ctrl_maps_mod.o     \
cmf_ctrl_vars_mod.o     \
cmf_ctrl_nmlist_mod.o   \
\
cmf_drv_control_mod.o   \
cmf_drv_advance_mod.o

#=============================
# explicit module deps (so .mod files exist before users compile)
# dyn_levhgt provides a module used by cmf_ctrl_levee_mod
dyn_levhgt.o: parkind1.o
cmf_ctrl_levee_mod.o: dyn_levhgt.o parkind1.o yos_cmf_input.o yos_cmf_map.o cmf_utils_mod.o
cmf_ctrl_nmlist_mod.o: parkind1.o yos_cmf_input.o cmf_utils_mod.o
cmf_drv_control_mod.o: parkind1.o yos_cmf_input.o

#=============================
# compile rule
.SUFFIXES : .o .F90
.F90.o:
	$(FCMP) ${FFLAGS} ${INC} $(MODS) ${CFLAGS} -c $<

#=============================
# build static library from objects
libcama.a: $(OBJECTS)
	ar -rv $@ $(OBJECTS)

#=============================
# main program
TARGET = MAIN_cmf
$(TARGET): libcama.a $(TARGET).o
	$(FCMP) $(FFLAGS) $(LFLAGS) $@.o libcama.a -o $@ $(LIB)

# If you prefer the original object-only link on macOS, use this instead:
# $(TARGET): $(OBJECTS) $(TARGET).o
# 	$(FCMP) $(FFLAGS) $(LFLAGS) $@.o $(OBJECTS) -o $@ $(LIB)

#=============================
# housekeeping
.PHONY: all clean cleanall
all: $(TARGET)

clean:
	${RM} -rf *.o *.mod *.a *.s *.optrpt *.dSYM core *~ *trace temp*

cleanall:
	${RM} -rf *.o *.mod *.a *.s *.optrpt *.dSYM core *~ *trace temp* $(TARGET)
