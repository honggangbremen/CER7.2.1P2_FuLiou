MODULE FF_LW_RT


USE FLEX_CONFIGURATION_MODULE ,only: sw_misc,sw_bands,sw_aer,sw_hu,sw_py,&
                                     lw_misc,lw_bands,lw_aer,lw_hu,lw_py,&
                                     READ_Flex_Configration

USE FF_INPUT
USE FF_OUTPUT

USE FF_EXTRAS   ,only : getatmosphere ,aer_scale_hgt
USE FF_RAYLEIGH , only: rayle_A,rayle_B ,tr
USE AEROSOL_SWLW_MODULE ,only : aerosol_swlw_A,aerosol_swlw_B,aerx, init_aer, dapi_swlw_B
USE LW_K_LUT_MODULE ,only: get_lw_gasses_A, get_lw_gasses_B, tg_lw => tg
USE CLOUDS_MODULE , only : ff_water,ff_ice,ff_cloud_init,optwat,optice,ipy_model
USE ZJIN_FF_MODULE

!USE FF_LW_SOLVER
!to use common module including 2str and 4str (06/02/2025)
 USE FF_SW_LW_SOLVER ,only:  qftisf,qfti,qftits,plnk,planck

contains

!====================================================================
! Important note: 12/19/2025 (by SHam)
! - When the SW or LW solver is called, ib is not included anymore.
!   What these solvers need to know is whether is SW (F0 needed) or LW calculations.
!   This information can be identified based on the global variable isl, and therefore,
!   ib is not needed anymore.
!-----------------------------------------------------------------------------

subroutine ff_lw_rt_compute
implicit none

integer ibl ,igl
real hk1
integer idum ,icc !,icp

isl =2 !We Run LW HERE

call get_Lw_gasses_A

call rayle_A

!print*,'fi%aer_option in ff_lw_rt',fi%aer_option

if (fi%aer_option == 'MATCH') then
 call aerosol_SWLW_A
elseif (fi%aer_option == 'DIRCT') then
 ! do nothing
else
 stop 'check fi%aer_option in ff_lw_rt'
endif


LW_BAND :do ibl = 1 ,lw_misc%nlwbands

call init_aer !aerx is initiated.

call planck(ibl)

!write(105,'(a6,I4,100E12.4)')'PLANCK',ibl,plnk%bf(1:nv+1)

call rayle_B( isl, ibl )

if (fi%aer_option == 'MATCH') then
 call aerosol_SWLW_B ( ibl )
elseif (fi%aer_option == 'DIRCT') then
 call dapi_SWLW_B ( isl, ibl )
else
 stop 'check fi%aer_option'
endif
! print'(I4,2f8.2,ES10.3,f10.4)',&
! ibl,lw_misc%bnd_um(1:2,ibl),sum(tr(1:nv)),sum(aerx%tae(1:nv,1))


 CLOUDCND: do icc = 1,mccx
if ( icc > 0 ) then
 if(fi%fc(icc)%cldfrac >0 ) then

  if ( ibl == 1 ) call ff_cloud_init(icc)

   call ff_water ( ibl,icc )
   call ff_ice ( ibl,icc )
  else
   cycle
  endif
 endif
enddo CLOUDCND


GQB: do igl = 1,lw_bands%ngq(ibl)

   call get_Lw_gasses_B(ibl,igl,hk1)
   !write(105,'(2I4,100E12.4)')ibl,igl,tg_lw(1:nv)

  ! print'(2I4,f8.4,f10.3,a10,i4,100es9.2)',ibl,igl,hk1 ,sum(tg_lw(1:nv)), ' LWGAS',&
  ! lw_bands%table_type(ibl),tg_lw(1:nv)

   call ff_combine_scat(0,idum)

   call LW_solver_configuration(ibl,hk1)

enddo GQB
enddo LW_BAND



call flx_cloudcombine(1,1)  ! CLEARWith Aerosols
call flx_cloudcombine(2,1)  ! CLOUDY With Aerosols
call flx_cloudcombine(3,2)  ! Pristine CLEAR w/o Aerosols
call flx_cloudcombine(4,2)  ! CLOUDY NO Aerosols

call only_toa_sfc



end subroutine ff_lw_rt_compute
!================================================================================================
subroutine LW_solver_configuration(ib,hk)

!USE FF_INPUT
!USE FF_OUTPUT
!USE FF_LW_SOLVER
!USE RAPRAD_2STREAM        ,only : qftsts_raprad
!USE RAPRAD_4STREAM        ,only : qfts_raprad
!USE Fu_Four_stream_solver ,only : qfts_fu
!USE Fu_Two_stream_solver ,only : qftsts_fu


implicit none
integer ib
real hk
!real asx
integer icmf,iccb,icce
integer icc,icp
logical iok
real eex , omeex


! print*,'LW_solver_configuration:' ,ib,hk



SOLVER_CONFIG : do icmf = 1,nscm

if (icmf == 1 .or. icmf == 2 ) icp=1
if (icmf == 3 .or. icmf == 4 ) icp=2

if (fi%lscm(icmf) ) then

if (  icmf == 1 .or. icmf == 3 ) then
iccb = 0   ;  icce = 0
else
iccb = 1   ;  icce = mccx
endif

CLOUD_CONDITION2 : do icc=iccb,icce

iok=.false.
if ( icc == 0 ) iok= .true.
if ( icc > 0 ) then
if( fi%fc(icc)%cldfrac > 0.0 ) iok=.true.
endif

if ( iok)  then
!print*,'TT CSP',icmf,icp,icc

 focc(icc,icp)%exist=.true.
 fos(icmf)%exist = .true.

call ff_combine_scat(icmf,icc) ! Fix Clouds and Aerosol for LW

  eex = fi%ee(ib)
  omeex = 1.0 -eex
!print*,'eex,ommex',eex,omeex,'ib',ib

!  call qfti ( ib, eex , omeex)

!fi%lw_solver='FU4'
!fi%lw_solver='FU2'
 fi%lw_solver='FUc' !original way

if(  fi%lw_solver == 'FUc') then !two-stream and 4-stream combined

 !call qftisf ( ib, eex , omeex )
  call qftisf (     eex , omeex )  !ib is dropped (12/19/2025) by SHam

else if (fi%lw_solver == 'FU4') then

! call qfti ( ib, eex , omeex)
  call qfti (     eex , omeex)    !ib is dropped (12/19/2025) by SHam

else if (fi%lw_solver == 'FU2') then

! call qftits ( ib, eex , omeex)
  call qftits (     eex , omeex) !ib is dropped (12/19/2025) by SHam

else 
  stop 'CHECK fi%lw_solver'
endif

call Spectral_integration_ff_lw(icc,icp,ib,hk)

endif

enddo CLOUD_CONDITION2

endif
enddo SOLVER_CONFIG

end subroutine LW_solver_configuration
!=================================================================
subroutine Spectral_integration_ff_lw(icc,icp,ibx,hk1)

USE FF_INPUT ,only : dfsout
USE FF_OUTPUT

implicit none
integer , intent(in) :: icc,icp,ibx
real , intent(in) :: hk1

real hk
integer i
!----------------------------------------------------------

!hk=hk1*ssr! TOA Insolation in GQ bin
hk=hk1  ! \ GQ bin

if (fi%flx_by_g ) write(108,'(5I5,f12.4)') icc,icp,ibx,fi%isl,nv1,hk
! print*,'LWBand:',ibx,icc,icp,hk1,hk
LW_INTEGRATION : do  i = 1, nv1
 !print'(2i4,4f10.3)',ibx,i,dfsout%ffd(i),dfsout%ffu(i)
 focc(icc,icp)%fdir(i)   = focc(icc,icp)%fdir(i)   + dfsout%ffd(i) * hk
 focc(icc,icp)%fuir(i)   = focc(icc,icp)%fuir(i)   + dfsout%ffu(i) * hk

 foscc(icc,icp)%rlwfu(i,ibx)  = foscc(icc,icp)%rlwfu(i,ibx) +dfsout%ffu(i)  * hk
 foscc(icc,icp)%rlwfd(i,ibx)  = foscc(icc,icp)%rlwfd(i,ibx) +dfsout%ffd(i)  * hk
 foscc(icc,icp)%sbf(i,ibx)    = foscc(icc,icp)%sbf(i,ibx) + plnk%bf(i) *hk

if(fi%flx_by_g ) write(108,'(2(es12.4,1x))') &
  dfsout%ffd(i) * hk, dfsout%ffu(i) * hk

 enddo LW_INTEGRATION

foscc(icc,icp)%sbs(ibx)    = foscc(icc,icp)%sbs(ibx) + plnk%bs *hk


end subroutine Spectral_integration_ff_lw

END MODULE FF_LW_RT
