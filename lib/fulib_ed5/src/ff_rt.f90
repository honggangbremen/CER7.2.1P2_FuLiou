MODULE FF_RT
USE Flex_Configuration_MODULE ,only : READ_Flex_Configration,print_diag
USE FF_INPUT  ,only : fi,nlwbands,nswbands,assigninputs
USE FF_LW_RT  ,only : ff_lw_rt_compute
USE FF_SW_RT  ,only : ff_sw_rt_compute ,Jin_ocean
USE FF_OUTPUT ,only : flx_initalize,fo,fos,fsfc,ftoa
!,focc,foscc ! not including components at this time

USE FF_EXTRAS ,only : getatmosphere,aer_scale_hgt
contains!=====================================================================
subroutine ff_rt_compute
 call flx_initalize
 call assigninputs
if ( fi%isl <0 .or. fi%isl > 2) STOP 'isl 0:SW&LW 1:SW 2:LW'

if ( fi%isl == 0 .or. fi%isl == 1 ) call ff_sw_rt_compute
if ( fi%isl == 0 .or. fi%isl == 2 ) call ff_lw_rt_compute

end subroutine ff_rt_compute
END MODULE FF_RT
