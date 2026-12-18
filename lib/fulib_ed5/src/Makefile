
FULIB = libEd5Fu_201912.a 


OBJS = ff_clouds.o ff_combined_config.o ff_extras.o ff_gas_units.o ff_generic_lut.o ff_input.o \
        taucorr.o \
	ff_lw_aerosol.o ff_combine_scat.o ff_lw_klut.o ff_sw_klut.o\
	ff_lw_rt.o ff_sw_rt.o ff_rt.o ff_sw_lw_solver.o \
        ff_output.o ff_print.o ff_rayle.o ff_thicks.o ff_zjin.o ff_pseudoi.o ff_gflq.o ff_vla.o qsortd.o calipso_output.o 
OBJS_F = 

TKLIBS = -L$(PGSLIB) -lPGSTK
CLIBS = $(CERESLIB)/data_products.a $(CERESLIB)/cereslib.a
MOD_FLAG = -I. -I$(CERESLIB)/mod
LIBS =  

INC_FLAG = -I$(PGSINC) -I$(HDFINC) -I$(HDF5INC) 
#-I../include -I./include
VPATH = .:$(PGSINC):$(HDFINC):$(HDF5INC):../include:./include

HDF_FLAGS = $(HDFEOSDIR) $(HDFEOSLIB) $(HDFDIR) $(HDFLIBS) 
HDF5_FLAGS = $(HDFEOS5DIR) $(HDFEOS5LIB) $(HDF5DIR) $(HDF5LIBS) 
DAAC_FLAGS = $(ADD_LFLAGS) $(ADD_LIBS) 

#HG-20261211  #(03/09/20) is original one
F90COMP = -c -O2 -fno-second-underscore #(03/09/20) cerx86b)
#F90COMP = -c -O2 -finit-local-zero -fno-second-underscore -fconvert=big-endian

FCOMP = -c -O2 -ffixed-line-length-0 -fno-second-underscore #(03/09/20) cerx86b)


 
all: $(FULIB) 

$(FULIB): $(OBJS) $(OBJS_F)  $(OBJS_C)
	 ar -rcv $(FULIB) $(OBJS) $(OBJS_F) $(OBJS_C) 
	-\cp *.mod ../mod 
	-\cp $(FULIB) ../ 
tidy:
	-\rm -f $(PROG) $(OBJS) $(OBJS_F) $(OBJS_C)
	-\rm -f *.mod 
	-\rm -f *.a 
clean:
	-\rm -f $(PROG) $(OBJS) $(OBJS_F) $(OBJS_C)
	-\rm -f *.mod 
	-\rm -f *.mod 
	-\rm -f *.a 
	-\rm -f ../mod/*.mod 
	-\rm -f ../$(FULIB)

.SUFFIXES: 

.SUFFIXES: .f90 .mod .f .c .o

.f90.o:
	$(F90) $(F90COMP)  $(MOD_FLAG) $(INC_FLAG) $< 

.f90.mod:
	$(F90) $(F90COMP)  $(MOD_FLAG) $(INC_FLAG) $< 

.f.o:
	$(F77) $(FCOMP)  $(MOD_FLAG) $(INC_FLAG) $< 

.c.o:
	$(CC) $(CFLAGS)  $(MOD_FLAG) $(INC_FLAG) $< 

ff_clouds.o: ff_combined_config.o ff_input.o 
ff_combined_config.o: dffunc.f90 hdf.f90
ff_input.o: ff_combined_config.o ff_extras.o
ff_lw_aerosol.o: ff_combined_config.o ff_extras.o ff_input.o 
ff_combine_scat.o: ff_clouds.o ff_input.o ff_lw_aerosol.o ff_lw_klut.o \
	ff_rayle.o ff_sw_klut.o
ff_lw_klut.o: ff_generic_lut.o ff_input.o ff_gas_units.o ff_combined_config.o ff_pseudoi.o
ff_sw_klut.o: ff_generic_lut.o ff_input.o ff_gas_units.o ff_combined_config.o ff_pseudoi.o

ff_lw_rt.o: ff_clouds.o ff_combined_config.o ff_extras.o ff_input.o ff_lw_aerosol.o \
	ff_combined_config.o ff_lw_klut.o ff_sw_lw_solver.o ff_output.o ff_rayle.o \
	ff_zjin.o
ff_sw_rt.o: ff_sw_lw_solver.o ff_clouds.o ff_combined_config.o ff_sw_klut.o  ff_extras.o ff_input.o 
ff_rt.o : ff_sw_rt.o ff_lw_rt.o
taucorr.o : ff_generic_lut.o
ff_sw_lw_solver.o: ff_input.o ff_combined_config.o taucorr.o
ff_output.o: ff_input.o
ff_print.o: ff_extras.o ff_input.o ff_output.o
ff_rayle.o: ff_combined_config.o ff_input.o ff_combined_config.o
ff_thicks.o: ff_input.o
ff_zjin.o: ff_combined_config.o ff_generic_lut.o
ff_pseudoi.o: ff_pseudoi.o
ff_vla.o: qsortd.o



