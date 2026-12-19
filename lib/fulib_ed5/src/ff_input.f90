MODULE FF_INPUT
USE FLEX_CONFIGURATION_MODULE , only : sw_misc ,lw_misc
USE FF_EXTRAS,only: airmass



 integer, parameter :: maxswbands = 100
 integer, parameter :: maxlwbands = 100
!integer, parameter :: maxswbands = sw_misc%NSWBANDS
!integer, parameter :: maxlwbands = lw_misc%NLWBANDS

integer, parameter :: maxlay     = 99
integer, parameter :: maxlev     =  maxlay+1

integer, parameter :: mccx      =  9  !HG-20261216, 4    !! MAX # of Cloud Conditions
integer, parameter :: nscm=4!! # of solver modes(Clr, TOTAL, Pris,TNA )
integer, parameter :: mxovl= 1  !! MAX # of Cloud Overlap cases!!!! FU20040901

integer, parameter :: mxat= 7  !! ** HARDWIRE TO 1 else RECODE Max # Aerosol Wavelengths to input
integer, parameter :: mxac= 7  !! Max # Aerosol Constituents to input
!integer, parameter :: naer= 3   !! # of aerosol property types

real , parameter :: ssamax =0.99995

!added to consider VLA (Variable Level Alogirthm) By SHam (04/11/2025)----!
!VLA parameters
integer, parameter :: nvx = maxlay ! 40 !60 !! MAX # of Model Levels
integer, parameter :: nv1x  =maxlev 
integer, parameter ::  mfix  =  60 !!!! !nvx ! Max # of FIXED/manditory Model levels
integer, parameter ::  mflo  =   10 ! Max # of Floating Model levels
integer, parameter ::  maxin =  mfix !nvx ! Max # of Input Profile levels
integer, parameter ::  maxrep=  mfix !nvx ! Max # of Output Levels to Report.
integer, parameter ::  mri = 1100
!-------------------------------------------------------------------------!

!----------------------------------------------------------
! SH Note (03/21/2025)
!----------------------------------------------------------
! Note that increasing ssamax can cause numerical instability.
! This applies for 
! i) Rayleigh scattering (SSA=1) dominant atmosphere, such as
!    a weak gas absorption band (0.32-0.44um) and Rayleigh scattering
!    is dominant (short wavelength). Especially for Mesophere and Stratosphere,
!    when the gas absorption is nearly zero, SSA reaches to 1.
!    By using a higher SSA max, numerical blow up happens at 0.05 hPa.

! ii) Ice clouds for visible band when SSA ~ 1.
!     In this case, numerical blow up causes computed fluxes as NaN.
! Therefore,it is recommended to use a lower value of ssamax, such as 0.99995.
!----------------------------------------------------------
!real , parameter :: ssamax =0.9999
!real  :: ssamax =0.995

!-- Restored by SHam (12/18/2025) to consider GWTSA
TYPE FUSUBCLD
 sequence
 real shapef
 real mn_lin_tau
END TYPE FUSUBCLD
!---restored by SHam (12/18/2025)

TYPE FUCLDCND
sequence
real    cldfrac
integer novl    !!!! FU20040901
integer icld_top(mxovl)
integer icld_bot(mxovl)
real    tau_vis(mxovl)
real    iwpI(mxovl)
real rphase(mxovl) !! NON-Integer Phase
real re(mxovl)!! NON-Integer Phase
real de(mxovl)!! NON-Integer Phase
!real asp(mxovl) !! Fu2006 Ice Aspect ratio
 TYPE (FUSUBCLD) sc(mxovl) ! Restored by SHam (12/18/2025) to consider GWTSA
!TYPE (DPI_TYPE) dpi
END TYPE FUCLDCND


!===============================================================================
! Copied from Ed4 code (04/11/2025) By SHam
!!Variable  Level Algorithm (VLA)
!-------------------------------------------------------------------------------------

TYPE VLADEFINE
 sequence
 integer nfix           ! # of FIXED levels Input
 real pfix(mfix)        ! Array of Pressure(hPa) of fixed levels
 integer nflo           ! # of FLOATING levels Input
 real pflo(mflo)        ! Array of Pressure(hPa) of floating levels
 real cldpres(2,mccx,mxovl) ! Array of Pressure(hPa) Top(1) , Bot(2) for each cloud condition an overlap condition 
 integer nrep           ! # of levels to find reporting level index upon output
 real report(maxrep)    ! Array of Pressure levels to find reporting level indexes for
END TYPE VLADEFINE

TYPE (VLADEFINE) VD

TYPE VLAIN
 sequence
 integer nlev      ! # of Input levels in input profile
 real   pp(maxin)  !pressure profile (mb)
 real   pt(maxin)  !temperature profile (K)
 real   ph(maxin)  !H2o Mixing ratio profile (g/g)
 real   po(maxin)  !O3 Mixing ratio profile (g/g)
 real   hsfc       ! SURFACE GEOPOTENTIAL of Sounding.
END TYPE VLAIN

TYPE (VLAIN)  VI

TYPE VLAOUT
 sequence
 integer nlev      ! # of Input levels in output profile
  real  pp(nv1x)  !pressure profile (mb)
 real   pt(nv1x)  !temperature profile (K)
 real   ph(nv1x)  !H2o Mixing ratio profile (g/g)
 real   po(nv1x)  !O3 Mixing ratio profile (g/g)
 integer cldindex(2,mccx,mxovl) ! Top(1)Bot(2) Cloud Layer Indexes for FuModel
 integer ireport(maxrep)        ! indexes of reporting pressure levels.
 integer ri_pp(mri)             ! reverse index of pressure Layer to nearest 1hpa
 integer ierr   !ERROR FLAG...  <0 warning   ,, >0 ERROR!!
END TYPE VLAOUT

TYPE (VLAOUT) VO
!===============================================================================



TYPE FFINPUTTYPE
sequence
integer isl ! 1=SW ,2 =LW
integer nv!# of model LAYERS
real u0!Cosine Solar Zenith angle ( 0-1)
real sfcalb(maxswbands ,2,0:mccx)
real ee(maxlwbands)
real ss!Solar Constant (wm-2)
real pts!Skin Temperature (k)
real pp(maxlev)!pressure profile (mb)
real pt(maxlev)!temperature profile (K)
real ph(maxlev)!H2o Mixing ratio profile (g/g)
real po(maxlev)!O3 Mixing ratio profile (g/g)
real pco2(maxlev)!CO2 profile (ppmv) (200-800)
real pch4(maxlev)!CH4 profile (ppmv) (1.75)
!real umco2 ! Co2 concentration PPMV replaced wProfile
!real umch4 ! CH4 concentration
!real umn2o ! N2O concentration
character*3 sw_solver  ! 'FU2','FU4','RR4','RR2'
integer ierror
logical lscm(nscm)!Select solver configurations modes
real hsfc   !  Surface Geopotential Height (meters )

real zz(maxlev)! NOT AN INPUT COMPUTED BY thicks Geopotential height (meters)
real dz(maxlay)     ! NOT AN INPUT COMPUTED BY thicks Geopotential height (meters)
TYPE(FUCLDCND) fc(mccx)
integer ipy_model   !(Smooth,Rough,THM)
integer     nac         !# aerosol constituents
integer  n_atau      !#aerosol Taus
integer  itps(mxac)  !# aerosol types
real a_wli(mxat) !Aerosol Wavelengths
real a_taus(mxat,mxac) ! Aerosol Taus
real aprofs(maxlay,mxac) ! Aerosol Profiles.

!added by SHam (02/11/2026)
integer wp_hgt_flag     ! 0 = CONSTANT MIX , 1=INCREASE Linear w/height 2=Decrease Linear w/height 3=SH-Ham ~Decrease Linear w/height


!added by SHam (04/11/2025)
 TYPE (VLADEFINE) VD
 TYPE (VLAIN)  VI
 TYPE (VLAOUT) VO
!added by SHam (04/11/2025)


 !added by SHam (06/03/2025)
 character*3 lw_solver  ! 'FUc','FU2','FU4'

 !added by SHam (08/27/2025)
 character*5 aer_option ! 'MATCH','DIRCT' -----------------------
! MATCH considers aerosol type dependent ssa,qext,and asy.
! DIRCT already provides ssa,qext,and asy for the fixed bands.
! We use DIRCT for the fixed bands for assigning properties at Fu bands.
!-----------------------------------------------------------------

logical curvedearth     ! TRUE use airmass to revise u0 at low sun !(added by SH) (06/05/2026)
logical flx_by_g

END TYPE FFINPUTTYPE

TYPE(FFINPUTTYPE), save::fi


!----------------GLOBAL-----------------!
integer nswbands ! # of SW Bands 
integer nlwbands ! # of LW Bands
integer nv! # MODEL LAYERS
integer nv1 ! # Model Levels
integer nac !# aerosol constituents
real ss     !solar constant
real pts    !Skin Temperature
real u0     !Cos(SZA)
real,dimension(maxlay):: dz ! Thickness of model layer in km
real ,dimension(maxlev) :: pp,pt,ph,po,pco2,pch4 !Profiles
!real umco2 ! co2 PPMV

integer ipy_model !(Smooth,Rough,THM)


!--GWTSA---
real ,dimension(nvx)::cf_sk,ccf_sk,nu_sk
real ,dimension(mccx,mxovl)::shapefactor
real,save :: taucorrection(mccx,mxovl)


!----------------GLOBAL-----------------!

TYPE DFSIN_TYPE
sequence
real wc1(maxlay)
real wc2(maxlay)
real wc3(maxlay)
real wc4(maxlay)
real wc(maxlay)
real tt(maxlay)
END TYPE DFSIN_TYPE

TYPE (DFSIN_TYPE) dfsin

TYPE DFSOUT_TYPE
sequence
real ffd(maxlev)
real ffu(maxlev)
real ffdr(maxlev)
real ffdf(maxlev)
real bf(maxlev)
real bs
END TYPE DFSOUT_TYPE

TYPE (DFSout_TYPE) dfsout

integer isl


CONTAINS
!=================================================================
subroutine assigninputs
implicit none
real u0ce !added for curvedearth (06/05/2026)

nswbands = sw_misc%nswbands
nlwbands = lw_misc%nlwbands

nv= fi%nv
nv1=nv+1
u0=fi%u0
ss=fi%ss
pts=fi%pts
pp=fi%pp
pt=fi%pt
ph=fi%ph
po=fi%po
pco2=fi%pco2
pch4=fi%pch4

!umco2=fi%umco2 !single value old
ipy_model = fi%ipy_model

nac=fi%nac

!HG-20261218 ed5 add
call ed5_thicks

!!!!fi%aer_option='MATCH' ! default


!---added 06/05/2026 --!
if (fi%curvedearth) then !! 200609 Correct for curved earth airmass at low sun

  u0ce     =  1.0/airmass(fi%u0 ,6378. , 8. )    !!! AIRMASS Corrected u0
  ss       =  fi%ss *     fi%u0/u0ce
  u0       =  u0ce
endif
!---added 06/05/2026 --!

end subroutine assigninputs

!------------------------------------------------------------------
subroutine set_default_options_fu !brought from Fu4 by SHam  (02/12/2026)
implicit none

fi%sw_solver='FU4'
fi%lw_solver='FU4'
fi%aer_option='MATCH'
fi%wp_hgt_flag=3
!fi%curvedearth = .true.
 fi%curvedearth = .false.
fi%flx_by_g = .false.!use unit 107 to output flx by g.
          !(it is in a very premature way so future editions are needed)
          !(06/10/2026) SHam

 


end subroutine set_default_options_fu !brought from Fu4 by SHam  (02/12/2026)
!------------------------------------------------------------------

END MODULE FF_INPUT


