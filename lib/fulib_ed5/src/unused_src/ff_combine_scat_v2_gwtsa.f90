!===============================================================================
subroutine ff_combine_scat( isolve_config,icc)
!  *********************************************************************
!  This subroutine is used to  COMbine Single-Scattering Properties  due
!  to  ice crystals,  water droplets, and  Rayleigh molecules along with
!  H2O continuum absorption and nongray gaseous absorption.  See Section
!  3.4 of Fu (1991). wc, wc1, wc2, wc3, and wc4, are total (or combined)
!  single - scattering  albedo,  and   expansion   coefficients  of  the
!  phase function ( 1, 2, 3, and 4 ) in nv layers. tt(nv) are the normal
!  optical depth ( from the top of the atmosphere to a given level ) for
!  level 2 - level nv1( surface ). The single-scattering  properties  of
!  rain and graupel are also incorporated in ( Jan. 19, 1993 ).
!  The single-scattering properties of aerosols are incorporated in
!  (10/29/96) based on earlier version (5/17/95).
!  *********************************************************************
!  (01/07/2026) SHam: Implementing GWTSA features
!  - wc1_tot,wc2_tot,wc3_tot,wc4_tot,wc_tot,tt_tot are not needed anywhere.
!    Therefore, these variables are removed.
!  - In contrast, wc1_clr,wc2_clr,wc3_clr,wc4_clr,wc_clr,and tt_clr are still
!    needed if GWTSA is used. Therefore, these variables are retained.
!  - IF statement is added to check wc_clr is > ssamax or not. In the 
!    previous version, wc is only checked.
!  *********************************************************************
USE Aerosol_SWLW_module ,only :  aerx
USE FF_Rayleigh , only: tr, wwr
 USE SW_K_LUT_MODULE ,only: sw_tg => tg
 USE LW_K_LUT_MODULE ,only: lw_tg => tg

USE FF_INPUT ,only :fi, nv,maxlay ,mccx,mxac,nac ,dfsin,ssamax,isl
USE CLOUDS_MODULE ,only : optwat, optice !need to revise for LW

implicit none
real,parameter ::taumaxgas = 200.0
integer isolve_config

integer i,j,iac,icc
real ,dimension(maxlay):: ti,wi,tw,ww
real ,dimension(maxlay,4):: www,wwi

real tg(maxlay)
!real tgm
real tis,tws,sat
real fw_t,fw_c,fw_p,fw_n
real taes(0:4)


real tc_c,tc_p
real tc_t,tc_n
common /LWETAUS/ tc_t(maxlay,mccx),tc_n(maxlay,mccx), tc_c(maxlay),tc_p(maxlay)
!common /con/ tgm(maxlay)


real wc1_clr  ,wc2_clr  ,wc3_clr  ,wc4_clr ,wc_clr  ,tt_clr
!real wc1_tot  ,wc2_tot  ,wc3_tot  ,wc4_tot ,wc_tot  ,tt_tot

common /toseiji/ wc1_clr(maxlay), wc2_clr(maxlay), wc3_clr(maxlay), wc4_clr(maxlay), &
wc_clr(maxlay),  tt_clr(maxlay)!, &
!wc1_tot(maxlay), wc2_tot(maxlay), wc3_tot(maxlay), wc4_tot(maxlay), &
!wc_tot(maxlay),  tt_tot(maxlay)

real,dimension(maxlay),save:: wc1_p, wc2_p, wc3_p, wc4_p, wc_p,  tt_p
real,dimension(maxlay),save:: wc1_c, wc2_c, wc3_c, wc4_c, wc_c,  tt_c
real,dimension(maxlay,mccx),save:: wc1_t, wc2_t, wc3_t, wc4_t, wc_t,  tt_t
real,dimension(maxlay,mccx),save:: wc1_n, wc2_n, wc3_n, wc4_n, wc_n,  tt_n

!-------------------------------------------------------------------------------------
! TOTAL SKY 		: GAS + AEROSOL + CLOUD
! CLEAR SKY 		: GAS + AEROSOL
! PRISTINE SKY		: GAS
! NoAEROSOL CLD SKY	: GAS + CLOUD

if ( isolve_config == 0 ) then !GENERATE COMBINED PROPERTIES

if (isl == 1) tg(1:nv) = sw_tg(1:nv)
if (isl == 2) tg(1:nv) = lw_tg(1:nv)

LEVELS0 : do  i = 1, nv

if ( tg(i) > taumaxgas ) tg(i) = taumaxgas ! Limit Gas Optical depth...
sat = sum ( aerx%tae(i,1:nac) ) ! Sum AOT of aerosol constit.

tc_p(i) =  tr(i)  + tg(i)  !+ tgm(i)! Rayleigh ,Gasses!continuumn in lut
tc_c(i) =  tc_p(i) + sat   ! Add sum of Aersol taus


taes(0:4) = 0.0
do iac = 1,nac
taes(0)=taes(0)+aerx%tae(i,iac)*aerx%wae(i,iac) !sum of tau_s
do j=1,4
taes(j)=taes(j)+aerx%tae(i,iac)*aerx%wae(i,iac)*aerx%wwae(i,j,iac) !sum of tau_s* p_l
enddo
enddo

fw_c = tr(i) + taes(0) !+ trns + tgrs  !sum of tau_s
fw_p = tr(i)                           !sum of tau_s

wc_c(i) = fw_c/tc_c(i)
wc_p(i) = fw_p/tc_p(i)

!----- CLEAR SKY ------------------------------------------------->
if ( fw_c .lt. 1.0e-20 ) then
wc1_c(i) = 0.0 ; wc2_c(i) = 0.0 ; wc3_c(i) = 0.0 ; wc4_c(i) = 0.0
else
wc1_c(i) = ( tr(i) * wwr(i,1) + taes(1) )/fw_c !sum of taus*p_l/sum_of tau_s
wc2_c(i) = ( tr(i) * wwr(i,2) + taes(2) )/fw_c
wc3_c(i) = ( tr(i) * wwr(i,3) + taes(3) )/fw_c
wc4_c(i) = ( tr(i) * wwr(i,4) + taes(4) )/fw_c
endif
!----- CLEAR SKY -------------------------------------------------<
!----- PRISTINE SKY ------------------------------------------------->
if ( fw_p .lt. 1.0e-20 ) then
wc1_p(i) = 0.0 ; wc2_p(i) = 0.0 ; wc3_p(i) = 0.0 ; wc4_p(i) = 0.0
else
wc1_p(i) = ( tr(i) * wwr(i,1)  )/fw_p  ! sum of taus*pl / sum of tau_s = wwr(i,1)
wc2_p(i) = ( tr(i) * wwr(i,2)  )/fw_p
wc3_p(i) = ( tr(i) * wwr(i,3)  )/fw_p
wc4_p(i) = ( tr(i) * wwr(i,4)  )/fw_p
endif
!print*,'i,tc_p(i),tr(i),tg(i)',i,tc_p(i),tr(i),tg(i),fw_p,wc_p(i),wc1_p(i),wc2_p(i),wc3_p(i),wc4_p(i)
!----- PRISTINE SKY -------------------------------------------------<

enddo LEVELS0

!print*,'inside  ff_combine_scat'
!print*,'tg=',tg(1:nv)
!print*,'tr=',tr(1:nv)
!print*,'tc_p ',tc_p(1:nv) !ray+gas
!print*,'tc_c (rayleigh+gas+aer)',tc_c(1:10)
!print*,'end inside  ff_combine_scat'

tt_c(1)     = tc_c(1)
tt_p(1)     = tc_p(1)


do  i = 2, nv
tt_c(i)     = tt_c(i-1) + tc_c(i)  !cumulative tau
tt_p(i)     = tt_p(i-1) + tc_p(i)
enddo

!++++++++++++++++++++++++++++++++++++++++++++++++++++++++++


!STOP ' combine_scat'
!print'(a4,40es9.2)','tt_p',tt_p(1:nv)

if ( fi%lscm(2) .or. fi%lscm(4)  ) then !! ONLY COMPUTE FOR CLOUDYSKY MODES
else
return
endif


!---------------------------------------------------------

CLOUD_CONDITIONS : do icc = 1, mccx


if ( fi%fc(icc)%cldfrac > 0.0 ) then

tw(1:nv)      =  optwat(1:nv,  1,icc)
ww(1:nv)      =  optwat(1:nv,  2,icc)
www(1:nv,1:4) =  optwat(1:nv,3:6,icc)

ti(1:nv)      =  optice(1:nv,  1,icc)
wi(1:nv)      =  optice(1:nv,  2,icc)
wwi(1:nv,1:4) =  optice(1:nv,3:6,icc)



LEVELS : do  i = 1, nv

if ( tg(i) > taumaxgas ) tg(i) = taumaxgas ! Limit Gas Optical depth...
sat = sum ( aerx%tae(i,1:nac) ) ! Sum AOT of aerosol constit.

tc_n(i,icc) = ti(i) + tw(i) + tr(i)  + tg(i)  !!+ tgm(i) !continuumn in lut
tc_t(i,icc) = tc_n(i,icc)   + sat ! Add Aerosols

!!!
taes(0:4) = 0.0
do iac = 1,nac
taes(0)=taes(0)+aerx%tae(i,iac)*aerx%wae(i,iac)  !sum of taus
 do j=1,4
  taes(j)=taes(j)+aerx%tae(i,iac)*aerx%wae(i,iac)*aerx%wwae(i,j,iac) !sum of taus*p_l
 enddo
enddo


tis = ti(i) * wi(i)  ! ice taus
tws = tw(i) * ww(i)  ! wat taus

fw_t = tis + tws + tr(i) + taes(0) !+ trns + tgrs ! sum of taus
fw_n = tis + tws + tr(i)           !+ trns + tgrs ! sum of taus

wc_t(i,icc)   =  fw_t / tc_t(i,icc)  ! sum of taus/ sum of tau = ssa
wc_n(i,icc)   =  fw_n / tc_n(i,icc)  ! sum of taus/ sum of tau = ssa


!----- CLOUDY SKY ------------------------------------------------->
!23456789012345678901234567890123456789012345678901234567890123456789012
if ( fw_t .lt. 1.0e-20 ) then
wc1_t(i,icc) = 0.0 ; wc2_t(i,icc) = 0.0
wc3_t(i,icc) = 0.0 ; wc4_t(i,icc) = 0.0
else
wc1_t(i,icc) = ( tis * wwi(i,1) + tws * www(i,1) + &  !sum of taus*p_l / sum of taus
tr(i) * wwr(i,1) + taes(1) )/fw_t

wc2_t(i,icc) = ( tis * wwi(i,2) + tws * www(i,2) + &
tr(i) * wwr(i,2) + taes(2) )/fw_t

wc3_t(i,icc) = ( tis * wwi(i,3) + tws * www(i,3) + &
tr(i) * wwr(i,3) + taes(3) )/fw_t

wc4_t(i,icc) = ( tis * wwi(i,4) + tws * www(i,4) + &
tr(i) * wwr(i,4) + taes(4) )/fw_t
endif
!----- CLOUDY SKY -------------------------------------------------<

!----- NO AEROSOL CLOUD  SKY ------------------------------------------------->

if ( fw_n .lt. 1.0e-20 ) then
wc1_n(i,icc) = 0.0 ; wc2_n(i,icc) = 0.0
wc3_n(i,icc) = 0.0 ; wc4_n(i,icc) = 0.0
else
wc1_n(i,icc) = ( tis * wwi(i,1) + tws * www(i,1) +  &
tr(i) * wwr(i,1)  )/fw_n

wc2_n(i,icc) = ( tis * wwi(i,2) + tws * www(i,2) +  &
tr(i) * wwr(i,2)  )/fw_n

wc3_n(i,icc) = ( tis * wwi(i,3) + tws * www(i,3) +  &
tr(i) * wwr(i,3)  )/fw_n

wc4_n(i,icc) = ( tis * wwi(i,4) + tws * www(i,4) +  &
tr(i) * wwr(i,4)  )/fw_n
endif
!----- NO AEROSOL CLOUD  SKY -------------------------------------------------<
enddo LEVELS


tt_t(1,icc) = tc_t(1,icc)
tt_n(1,icc) = tc_n(1,icc)

do  i = 2, nv
tt_t(i,icc) = tt_t(i-1,icc) + tc_t(i,icc)
tt_n(i,icc) = tt_n(i-1,icc) + tc_n(i,icc)
!print'(I4,4(4f8.3,3x))',i &
!  ,tc_t(i,icc),tt_t(i),wc_t(i),wc1_t(i)/3.0 	&
!  ,tc_c(i),tt_c(i),wc_c(i),wc1_c(i)/3.0 	&
!  ,tc_p(i),tt_p(i),wc_p(i),wc1_p(i)/3.0		&
!  ,tc_n(i,icc),tt_n(i),wc_n(i),wc1_n(i)/3.0
enddo

endif !cloud Frac >0

enddo CLOUD_CONDITIONS

!print*,'   Clear tt_c',tt_c(nv)
!print*,'Total tt_t(1)',tt_t(nv,1)
!print*,'Pristine tt_p',tt_p(nv),isl
!print*,'  TNA tt_n(1)',tt_n(nv,1)
!!!return 

!------------------------------------------------------------------------------
!USE PRECOMPUTED Properties----FuMode------------------------------------------
!------------------------------------------------------------------------------

elseif ( isolve_config == 1 ) then !CLEAR SKY
dfsin%wc(1:nv)  =  wc_c(1:nv)
dfsin%wc1(1:nv) = wc1_c(1:nv)
dfsin%wc2(1:nv) = wc2_c(1:nv)
dfsin%wc3(1:nv) = wc3_c(1:nv)
dfsin%wc4(1:nv) = wc4_c(1:nv)
dfsin%tt(1:nv)  =  tt_c(1:nv)

!!Clear Sky for Seiji's Solver
wc_clr(1:nv) =   wc_c(1:nv)
wc1_clr(1:nv) =  wc1_c(1:nv)
!wc3_clr(1:nv) =  wc2_c(1:nv)
 wc2_clr(1:nv) =  wc2_c(1:nv) !SHam (03/19/2025)
wc3_clr(1:nv) =  wc3_c(1:nv)
wc4_clr(1:nv) =  wc4_c(1:nv)
tt_clr(1:nv) =   tt_c(1:nv)

elseif ( isolve_config == 2 ) then !TOTAL SKY
dfsin%wc1(1:nv) = wc1_t(1:nv,icc)
dfsin%wc2(1:nv) = wc2_t(1:nv,icc)
dfsin%wc3(1:nv) = wc3_t(1:nv,icc)
dfsin%wc4(1:nv) = wc4_t(1:nv,icc)
dfsin%wc(1:nv)  =  wc_t(1:nv,icc)
dfsin%tt(1:nv)  =  tt_t(1:nv,icc)

!!Clear Sky for Seiji's Solver
wc_clr(1:nv) =   wc_c(1:nv)
wc1_clr(1:nv) =  wc1_c(1:nv)
!wc3_clr(1:nv) =  wc2_c(1:nv)
 wc2_clr(1:nv) =  wc2_c(1:nv) !SHam (03/19/2025)
wc3_clr(1:nv) =  wc3_c(1:nv)
wc4_clr(1:nv) =  wc4_c(1:nv)
tt_clr(1:nv) =   tt_c(1:nv)

!print'(40f8.2)',tt_clr(1:nv)

elseif ( isolve_config == 3 ) then !PRISTINE SKY
dfsin%wc(1:nv)  =  wc_p(1:nv)
dfsin%wc1(1:nv) = wc1_p(1:nv)
dfsin%wc2(1:nv) = wc2_p(1:nv)
dfsin%wc3(1:nv) = wc3_p(1:nv)
dfsin%wc4(1:nv) = wc4_p(1:nv)
dfsin%tt(1:nv)  =  tt_p(1:nv)

!!Pristine Sky for Seiji's Solver
wc_clr(1:nv) =   wc_p(1:nv)
wc1_clr(1:nv) =  wc1_p(1:nv)
!wc3_clr(1:nv) =  wc2_p(1:nv)
 wc2_clr(1:nv) =  wc2_p(1:nv) !SHam (03/19/2025)
wc3_clr(1:nv) =  wc3_p(1:nv)
wc4_clr(1:nv) =  wc4_p(1:nv)
tt_clr(1:nv) =   tt_p(1:nv)
elseif ( isolve_config == 4 ) then !NOAEROSOL CLOUDY SKY
dfsin%wc(1:nv)  =  wc_n(1:nv,icc)
dfsin%wc1(1:nv) = wc1_n(1:nv,icc)
dfsin%wc2(1:nv) = wc2_n(1:nv,icc)
dfsin%wc3(1:nv) = wc3_n(1:nv,icc)
dfsin%wc4(1:nv) = wc4_n(1:nv,icc)
dfsin%tt(1:nv)  =  tt_n(1:nv,icc)

!!Pristine Sky for Seiji's Solver
wc_clr(1:nv) =   wc_p(1:nv)
wc1_clr(1:nv) =  wc1_p(1:nv)
!wc3_clr(1:nv) =  wc2_p(1:nv)
 wc2_clr(1:nv) =  wc2_p(1:nv) ! SHam (03/19/2025)
wc3_clr(1:nv) =  wc3_p(1:nv)
wc4_clr(1:nv) =  wc4_p(1:nv)
tt_clr(1:nv) =   tt_p(1:nv)
endif

where( dfsin%wc > ssamax ) dfsin%wc = ssamax
where( wc_clr > ssamax ) wc_clr = ssamax !by SHam (12/23/2025)

!do i=1,nv
! if ( dfsin%tt(i) > 128. )then
!
!!!  print*,i,dfsin%tt(i) ,'tau >128'
! dfsin%tt(i) = 128.+i*0.01
! endif
!enddo

return
end subroutine  ff_combine_scat
!==========================================================================
