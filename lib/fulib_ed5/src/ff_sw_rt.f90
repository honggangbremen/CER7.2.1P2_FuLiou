MODULE FF_SW_RT

USE FLEX_CONFIGURATION_MODULE ,only : sw_misc,sw_bands

USE FF_INPUT
USE FF_OUTPUT
USE SW_K_LUT_MODULE ,only: get_sw_gasses_A, get_sw_gasses_B, tg
USE FF_RAYLEIGH , only: rayle_A,rayle_B ,tr
USE AEROSOL_SWLW_MODULE ,only : aerosol_SWLW_A,aerosol_SWLW_B, aerx,init_aer, dapi_SWLW_B
USE ZJIN_FF_MODULE
USE FF_EXTRAS ,only : getatmosphere ,aer_scale_hgt
USE CLOUDS_MODULE , only : ff_water,ff_ice,ff_cloud_init,optwat,optice,ipy_model,ff_cloud_init_tau_cor
USE FF_SW_LW_SOLVER, only: p_mle_seiji2,gwtsa_correction !added for GWTSA (12/19/2025)


contains
!============================================================
! Changes on 12/19/2025 (by SHam)
! - When the SW or LW solver is called, ib is not included anymore.
!   What these solvers need to know is whether is SW (F0 needed) or LW calculations.
!   This information can be identified based on the global variable isl, and therefore,
!   ib is dropped off from the solver subroutines (e.g., qfts_fu, qftsts_fu, .
! - 'GWT' and 'GWH' SW solver option became available.
!   'GWT' is all the time Seiji's solver scheme.
!   'GWH' is the hybrid scheme. For clear sky, 4-stream scheme is used.
!   For cloudy skies, if the shape factor < 10, Seiji's scheme is used.
!   Otherwise, 4-stream method is used.
! - The subroutine "assign_shape_fac" is added in this program for the use of GWTSA.
! - The subroutine "rapradgw_qftsts" is called from the module "FF_SW_LW_SOLVER".
!-----------------------------------------------------------------------------
subroutine Jin_Ocean
real cloud_frac,cloud_tau
!Jin Ocean surface albedo
jlut%mode='water'
!jlut%mode='snow'
!jlut%mode='ice'

jlut%u0    = fi%u0!1.0  !0.05
jlut%chlor = 0.1
jlut%wind  = 5.0   !m/sec

jlut%snowradius = 50. !um
jlut%soot       = 0.0

jlut%tice =273. !T K
jlut%aice = 1 ! 0=New 1=old

do icc = 0 , mccx

cloud_tau =0
cloud_frac=0

if ( icc > 0 ) cloud_tau = sum(fi%fc(icc)%tau_vis(1:fi%fc(icc)%novl))
if ( icc > 0 ) cloud_frac= fi%fc(icc)%cldfrac

if ( icc == 0 .or. cloud_frac > 0 )then
!print*,'SALB Cloud Cnd',icc

jlut%tau   = fi%a_taus(1,1)+cloud_tau
call jin_all_luts
!print'(a5,30f6.3)',jlut%mode,jlut%specalb
fi%sfcalb(1:sw_misc%nswbands,1,icc ) =jlut%specalb

jlut%tau   = cloud_tau !Pristine
call jin_all_luts
!print'(a5,30f6.3)',jlut%mode,jlut%specalb
fi%sfcalb(1:sw_misc%nswbands,2,icc ) =jlut%specalb
endif
enddo

end subroutine Jin_Ocean
!====================================================================
!====================================================================
subroutine ff_sw_rt_compute
implicit none

integer ib,ig
real hk1,ssr
integer idum ,icc !,icp
integer:: ib0_taucor,ib0_notaucor !init band
real:: center_wl
!integer output_ib,iz !by SH

!output_ib=24!by SH


isl= 1 ! We run SW here

!----! (06/02/2025)------------
!fi%sw_solver = 'FU4'  !original way
!fi%sw_solver = 'FU2' 
!fi%sw_solver = 'GWT'  ! GWTSA for cloudy and clear
!fi%sw_solver = 'GWH'  ! Gamma-weighted Hybrid! FU4 for clear, GWTSA for cloudy
!-------------------------------
If (fi%sw_solver == 'GWH'.or. fi%sw_solver == 'GWT') then 
  call assign_shape_fac !shape factor is assigned

 ib0_taucor = -1
 ib0_notaucor = -1
 do ib = 1 ,sw_misc%nswbands
   center_wl=0.5*(sw_misc%BND_UM(1,ib)+sw_misc%BND_UM(2,ib))
   if (center_wl < 1.9 .and. ib0_taucor == -1) ib0_taucor = ib
   if (center_wl >= 1.9 .and. ib0_notaucor == -1) ib0_notaucor=ib
 enddo

!print*,'we initialize cloud_init wi tau cor for SW ',ib0_taucor
!print*,'we initialize cloud_init wo tau cor for SW ',ib0_notaucor
endif


ssr = fi%ss / real(sw_misc%solcon) ! Ratio solar constants (actual to default)

!print*,'ssr',ssr,fi%ss,real(sw_misc%solcon)

!print*,ssr,isl

call rayle_A

!print*,'fi%aer_option in ff_sw_rt',fi%aer_option
if (fi%aer_option == 'MATCH') then
 call aerosol_SWLW_A
elseif (fi%aer_option == 'DIRCT') then
 ! do nothing
else 
 stop 'check fi%aer_option'
endif

call get_sw_gasses_A


!open(32,file='tau.txt',status='unknown') !by SH
print*,'sw_misc%nswbands',sw_misc%nswbands

 BAND :do ib = 1 ,sw_misc%nswbands
!BAND :do ib = 21 ,21 !SH

call init_aer !aerx is initiated.

call rayle_B( isl, ib )
!print*,'fi%aer_option in ff_sw_rt.f90',fi%aer_option

if (fi%aer_option == 'MATCH') then
call aerosol_SWLW_B ( ib )
elseif (fi%aer_option == 'DIRCT') then
call dapi_SWLW_B ( isl, ib )
else
 stop 'check fi%aer_option'
endif

!! print'(I4,2f8.2,ES10.3)',ib,misc%bnd_um(1:2,ib),sum(tr(1:nv))


CLOUDCND: do icc = 1,mccx
if ( icc > 0 ) then
if(fi%fc(icc)%cldfrac >0 ) then

 if (fi%sw_solver .ne. 'GWT' .and. fi%sw_solver .ne. 'GWH') then ! no tau cor all the time.
   if ( ib == 1 ) call ff_cloud_init(icc) ! one time lwc and iwc assignment wo tau cor to log_tau
 else ! GWT or GWH: Correction needed for wavelength < 1.9um
     if (ib == ib0_taucor ) call ff_cloud_init_tau_cor(icc)   !for < 1.9um
     if (ib == ib0_notaucor) call ff_cloud_init(icc)          !for => 1.9um
 endif

call ff_water ( ib,icc )
call ff_ice ( ib,icc )
else
cycle
endif
endif
enddo CLOUDCND

!optice =0.0
!if ( ib == 11) then
! print*,'OptWat'
! print'(40F8.1)',sum(optwat(1:nv,1,1))
! print'(40es8.1)',optwat(1:nv,2,1)
! print'(40f8.1)',optwat(1:nv,3,1)

! print*,'OptIce'
!print'(40F8.1)',sum(optice(1:nv,1,1))
!print'(40es8.1)',optice(1:nv,2,1)
!print'(40f8.1)',optice(1:nv,3,1)
!endif


GQB: do ig = 1,sw_bands%ngq(ib)

 call get_sw_gasses_B(ib,ig,hk1) !SH Note: hk1 is weighted insolation
!   print'(2I4,f8.2,ES10.3,a3)',ib,ig,hk1 ,sum(tg(1:nv)),'GAS'
! write(104,'(2I4,100E12.4)')ib,ig,tg(1:nv)

!print*,'ib,ig,hk1',ib,ig,hk1

!SH
!if (ib==21) then 
!  print*,'print after get_sw_gasses_B'
!  print*,ib,ig,tg(1:nv)
 ! pause
  
!Endif

!if (ib.le.output_ib) then  !by SH
!if (ib.le.output_ib) then  !by SH
!   write(32,*) ig,ib
!   write(32,*) tg(1:nv)
!Endif

!print*,'-------------------------------------------'
!print*,'SW ib,ig',ib,ig,'out of ',sw_bands%ngq(ib)
!print*,'-------------------------------------------'

call ff_combine_scat(0,idum) !SH Note: one time calculation every pixel
                             !         for all 4 conditions (clr/tot/pri/noa).
                             ! The output variables are
                             ! wc1_c,wc2_c,wc3_c,wc4_c,wc_c,tt_c
                             ! wc1_t,wc2_t,wc3_t,wc4_t,wc_t,tt_t
                             ! wc1_p,wc2_p,wc3_p,wc4_p,wc_p,tt_p
                             ! wc1_n,wc2_n,wc3_n,wc4_n,wc_n,tt_n.

call SW_solver_configuration(ib,hk1,ssr)
! SH Note: In SW_solver_configuration,a loop (icmf=1,..,4) is considered.
! For icmf=1 (clr) and icmf=3 (pri), icc=0 is only considered for calculations.
! For icmf=2 (tot) and icmf=4 (noa), icc=1,..,mccx is considered.
! Note that the flux variables are focc(icc,icp) or foscc(icc,icp).
! For icp=1 (aerosol), icc=0 from icmf=1. icc=1,mccx is from icmf=2 for focc and foscc.
! For icp=2 (no aerosol), icc=0 from icmf=3. icc=1,mccx is from icmf=4 for focc and foscc.

! For more information, check the subroutine "flx_cloudcombine" in ff_output.f90.
! In this subroutine, focc(icc,icp) or foscc(icc,icp) are used to output variables.
! The variables focc and foscc are used to reconstruct the output variables 
! for four (clr/tot/pri/noa) conditions using relevant weighting factors.
! For clear condition, icc=0 and icp=1 is used for clear sky fraction = 100%.
! For total condition, icc=0,1,..,mccx and icp=1 is used for actual cloud fraction and clear fractions.
! For pristine condition, icc=0 and icp=2 is used for clear sky fraction = 100%.
! For noa condition, icc=0,1,..,mccx and icp=1 is used for actual cloud fraction and clear fractions.
                                      

enddo GQB

enddo BAND


!close(32) !by SH

!pause



call flx_cloudcombine(1,1)  ! Clear w/Aerosols 
                            ! SH Note:  icc=0 and icp=1 are only used for clr frac=100%
call flx_cloudcombine(2,1)  ! CLOUDY With Aerosols 
                            ! SH Note: icc=0,mccx and icp=1 are used for actual clr/cld fracs.
                            !          Note that icc=0,icp=1 is acutally from icmf=1 (clr sky runs)
call flx_cloudcombine(3,2)  ! Pristine ,Clear wo/Aerosols 
                            ! SH Note: icc=0 and icp=2 are used with clr frac=100%
call flx_cloudcombine(4,2)  ! CLOUDY NO Aerosols   
                            ! SH Note: icc=0,mccx and icp=2 are used with actual clr/cld fracs.
                            !          Note that icc=0,icp=2 is acutally from icmf=3 (pristine sky runs).

call only_toa_sfc


END subroutine ff_sw_rt_compute
!================================================================================
subroutine SW_solver_configuration(ib,hk,ssr)

USE FF_INPUT
USE FF_OUTPUT
!USE RAPRAD_2STREAM        ,only : qftsts_raprad
!USE RAPRAD_4STREAM        ,only : qfts_raprad
!USE  ,only : qfts_fu
!USE Fu_Two_stream_solver ,only : qftsts_fu

! to use common module including 2str and 4str (06/02/2025)
USE FF_SW_LW_SOLVER ,only: qftsts_fu,qfts_fu,rapradgw_qftsts

implicit none
integer ib
real hk,ssr
real asx !,eeband,omeeband
integer icmf,iccb,icce
integer icc,icp
logical iok
real f0


SOLVER_CONFIG : do icmf = 1,nscm

if (icmf == 1 .or. icmf == 2 ) icp=1 !SH aerosol o
if (icmf == 3 .or. icmf == 4 ) icp=2 !SH aerosol 

if (fi%lscm(icmf) ) then

if (  icmf == 1 .or. icmf == 3 ) then
iccb = 0   ;  icce = 0  !SH no cloud
else
iccb = 1   ;  icce = mccx !SH clouds
endif

CLOUD_CONDITION2 : do icc=iccb,icce

iok=.false.
if ( icc == 0 ) iok= .true.
if ( icc > 0 ) then
if( fi%fc(icc)%cldfrac > 0.0 ) iok=.true.
endif

if ( iok)  then
!print*,'CSP',icmf,icp,icc

call ff_combine_scat(icmf,icc)

asx = fi%sfcalb(ib,icp,icc)

if(     fi%sw_solver == 'RR4') then
!write(22,*)ib,ig,icp,icc
!call qfts_raprad(asx)
  stop ' NO RR4'
elseif( fi%sw_solver == 'RR2') then
 !call qftsts_raprad(asx)
  stop ' NO RR2'

elseif( fi%sw_solver == 'FU4') then
 f0     = 1.0 / 3.14159
!call qfts_fu ( ib, asx, f0 )  !! FOUR STREAM 
 call qfts_fu (     asx, f0 )  !! ib is dropped (12/19/2025) by SHam

elseif( fi%sw_solver == 'FU2') then

  f0     = 1.0 / 3.14159
! call qftsts_fu ( ib, asx, f0 ) ! TWO STREAM SW FULIOU
  call qftsts_fu (     asx, f0 ) !! ib is dropped (12/19/2025) by SHam

else if(fi%sw_solver == 'GWT') then !Gamma-weighted Two-stream approximation all the time
  f0     = 1.0 / 3.14159
 print*,'before rapradgw_qftsts',ib,isl,asx,icc
  call rapradgw_qftsts( asx,icc )

else if(fi%sw_solver == 'GWH') then ! Hybrid of 4-stream and GWTSA
  f0     = 1.0 / 3.14159            
  if (icc == 0) then                ! For clr, 4-stream 
!    call qfts_fu ( ib, asx, f0 )   
     call qfts_fu (     asx, f0 )   
  else                              ! For cloudy, shape<10, GWTSA. If shape=>10, 4-stream
     if (shapefactor(icc,1) < 10 ) call rapradgw_qftsts(asx,icc )
!    if (shapefactor(icc,1) .ge. 10) call qfts_fu ( ib, asx, f0 ) 
     if (shapefactor(icc,1) .ge. 10) call qfts_fu (     asx, f0 )  !ib is dropped (12/19/2025) by SHam
  endif

else

  STOP 'check fi%sw_solver'

endif


call sw_spectral_integration_ff(icc,icp,ib,hk,ssr)

endif

enddo CLOUD_CONDITION2

endif
enddo SOLVER_CONFIG

end subroutine SW_solver_configuration
!=================================================================
subroutine sw_spectral_integration_ff(icc,icp,ibx,hk1,ssr)

!USE FF_INPUT ,only : dfsout
 USE FF_INPUT ,only : dfsout, fi
USE FF_OUTPUT

implicit none
integer , intent(in) :: icc,icp,ibx
real , intent(in) :: hk1,ssr

real hk
integer i
!----------------------------------------------------------

hk=hk1*ssr ! TOA Insolation in GQ bin

if (fi%flx_by_g ) write(107,'(5I5,f12.4)') icc,icp,ibx,fi%isl,nv1,hk

!print*,'SWBand:',ibx,icc,icp,hk1,hk
INTEGRATION : do  i = 1, nv1
!print'(2i4,4Es10.3)',ibx,i,dfsout%ffd(i),dfsout%ffu(i),dfsout%ffdr(i),dfsout%ffdf(i)
focc(icc,icp)%fds(i)   = focc(icc,icp)%fds(i)   + dfsout%ffd(i) * hk
focc(icc,icp)%fus(i)   = focc(icc,icp)%fus(i)   + dfsout%ffu(i) * hk
focc(icc,icp)%fdsdr(i) = focc(icc,icp)%fdsdr(i) + dfsout%ffdr(i) * hk
focc(icc,icp)%fdsdf(i) = focc(icc,icp)%fdsdf(i) + dfsout%ffdf(i) * hk

foscc(icc,icp)%rswfu(i,ibx)  = foscc(icc,icp)%rswfu(i,ibx) +dfsout%ffu(i)  * hk
foscc(icc,icp)%rswfd(i,ibx)  = foscc(icc,icp)%rswfd(i,ibx) +dfsout%ffd(i)  * hk
foscc(icc,icp)%rswdir(i,ibx) = foscc(icc,icp)%rswdir(i,ibx)+dfsout%ffdr(i) * hk
foscc(icc,icp)%rswdif(i,ibx) = foscc(icc,icp)%rswdif(i,ibx)+dfsout%ffdf(i) * hk

if(fi%flx_by_g ) write(107,'(2(es14.5,1x))') &
  dfsout%ffd(i) * hk, dfsout%ffu(i) * hk
enddo INTEGRATION

end subroutine sw_spectral_integration_ff
!============================================================
 subroutine assign_shape_fac
 implicit none
 integer icc,j

 do icc = 1,mccx

  if ( fi%fc(icc)%cldfrac > 0.0 ) then

     do j=1,fi%fc(icc)%novl
!       if( fi%fc(icc)%sc(j)%shapef > 0 ) then
!         shapefactor(icc,j) = fi%fc(icc)%sc(j)%shapef
!       else
           shapefactor(icc,j)=          &
           p_mle_seiji2( fi%fc(icc)%sc(j)%mn_lin_tau ,&
           log(fi%fc(icc)%tau_vis(j) ) )

               print*,'shapef',icc,shapefactor(icc,j)
           if ( shapefactor(icc,j) > 1E+3)  shapefactor(icc,j) = 1E+3


!       endif

        call gwtsa_correction(icc)
        !print*,'after call gwtsa_correction,taucorrection',icc,j,shapefactor(icc,j),taucorrection(icc,j)
      enddo !j
  endif! cldfrc(icc)>0
enddo !icc
end subroutine assign_shape_fac
!============================================================

END MODULE FF_SW_RT
