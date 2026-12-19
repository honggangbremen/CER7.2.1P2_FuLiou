MODULE CLOUDS_MODULE
USE FF_INPUT ,only : maxlay,mccx,maxswbands,fi ,nv ,dz,ssamax ,isl,ipy_model,taucorrection



USE FLEX_CONFIGURATION_MODULE ,only : lw_hu,lw_py, sw_hu, sw_py,sw_misc

!integer ,parameter :: nre=38 ! Need to add to a HU%nre
!integer ,parameter :: nde=150 ! Need to add MISC%nice_de, MISC%nwat_re

real ,dimension(maxlay,mccx) :: pre , plwc ,pde,piwc

real, dimension(maxlay,6,mccx):: optwat , optice
integer:: icld_ret_band

!integer ipy_model !(Smooth,Rough,THM)
!integer ,parameter :: icld_ret_band = 8 !!! SW @~ 0.5 um Need to make flexible using misc%bnd_um
!integer ,parameter :: icld_ret_band = 12 !!! SW @~ 0.65 um Need to make flexible using misc%bnd_um
CONTAINS
!=======================================================================
subroutine ff_cloud_init(icc)

!-------------------
!(02/12/2026) Introducing the option fi%wp_hgt_flag
 !fi%wp_hgt_flag=0 ; homo for water and ice
 !fi%wp_hgt_flag=1 ; homo for water and increasing prof for ice
 !fi%wp_hgt_flag=2 ; homo for water and decreasing prof for ice
 !fi%wp_hgt_flag=3 ; homo for water and decreasing prof for ice based on Ham et al. (2013)
 !fi%wp_hgt_flag=4 ; increasing prof for water and decreasing prof for ice based on Ham et al. (2013)
!-------------------

implicit none
integer ,intent(IN) :: icc

integer io,ire,ide ,itop_lev,ibot_lev
real  zt,zb ,dz1,tau1
real  re1,de1, Beta1w,Beta1i ,lwc1,iwc1 ,wpf,ipf , Qext1 
!integer ire1,ire2,ide1,ide2 !(02/28/2025)
!real rr1,rr2,dd1,dd2 !(02/28/2025)
integer nre,nde

real lwp1,iwp1 ![gm-2] !by SHam (02/12/2026) to consider fi%wp_hgt_flag



!(SHam 11/15/2024)---------------------------------------------------------------------
!Select icld_ret_band when the Fu-Liou band includes 0.65 um (MODIS).
!Need further attention if a different wavelength is used for the cloud optical depth.
!Note that for aerosol, 0.55 um is conventionally used.


do icld_ret_band=1,sw_misc%NSWBANDS
   if (  0.65 .ge. sw_misc%BND_UM(1,icld_ret_band) .and. &
    &    0.65 .le. sw_misc%BND_UM(2,icld_ret_band) ) exit
enddo

!print*,'selected icld_ret_band',icld_ret_band,&
!  &  sw_misc%BND_UM(1,icld_ret_band),sw_misc%BND_UM(2,icld_ret_band)
!pause
!---------------------------------------------------------------------------------------


 pre(1:maxlay,icc) =0.0
plwc(1:maxlay,icc) =0.0
 pde(1:maxlay,icc) =0.0
piwc(1:maxlay,icc) =0.0

lwp1=0.
iwp1=0.

nre=sw_misc%nwat_Re
nde=sw_misc%nice_De

!print*,isl,icc,fi%fc(icc)%cldfrac,fi%fc(icc)%novl,'ff_water_cloud_init, fi%wp_hgt_flag=',fi%wp_hgt_flag

if ( fi%fc(icc)%cldfrac > 0.) then
 OVERLAP: do io = 1,fi%fc(icc)%novl
 if ( fi%fc(icc)%rphase(io) >= 1.0 .and. fi%fc(icc)%rphase(io) <= 2.0 ) then
 wpf = 2.0-fi%fc(icc)%rphase(io) ! Water Phase Fraction phase=1 wpf=1 / phase = 2 wpf=0
 ipf = fi%fc(icc)%rphase(io) -1.0  ! ICE Phase Fraction phase=1 wpf=1 / phase = 2 wpf=0

 itop_lev = fi%fc(icc)%icld_top(io)
 ibot_lev = fi%fc(icc)%icld_bot(io)+1

 zt =fi%zz(itop_lev) !Meters
 zb =fi%zz(ibot_lev) !Meters

 dz1 = (zt-zb)/1000.  ! Thickness in KM

 tau1 = fi%fc(icc)%tau_vis(io)
 re1 =  fi%fc(icc)%re(io)
 de1 =  fi%fc(icc)%de(io)

!print*,'tau1 in cloud_init',tau1,'dz in km',dz1


 if ( wpf > 0 ) then !Water==============

   !interpolation of beta1w over re (05/01/2025)
   ! Note that beta is proportional to (1/re)
   !  beta1w=rinterp2(nre,sw_hu%re(1:nre,icld_ret_band), sw_hu%beta(1:nre,icld_ret_band),re1)
   !print*,'re1',re1,'beta1w=',beta1w

  beta1w=1./rinterp2(nre,sw_hu%re(1:nre,icld_ret_band), 1./sw_hu%beta(1:nre,icld_ret_band),re1)
 !----
 !beta1w (1e+3 is multiplied to beta and thus unit contains 1e-3)
 !=1e+3*Qext/(2re)/rho*1.5 ;Note - the unit of beta1w is [1e-3 m2 g-1]
 !----

!print*,'re1',re1,'beta1w=',beta1w

  lwp1=(tau1*wpf)/beta1w*1e+3 !by SHam (02/12/2026)
! [1e+3 gm-2]                 !The vis COT is partitioned into wat/ice and then
                              !liquid portion is converted into LWP.


!HG-20261218  
!if (icc == 6 .or. icc == 7) then
!   print *, 'CLOUD GEOM icc/io, top/bot=', icc, io, itop_lev, ibot_lev
!   print *, '  p top/bot=', fi%pp(itop_lev), fi%pp(ibot_lev)
!   print *, '  z top/bot=', zt, zb, ' dz1=', dz1
!   print *, '  tau1,wpf,beta1w,lwp1=', tau1, wpf, beta1w, lwp1
!endif


!print*,'beta1w=',beta1w,'tau1',tau1,'lwp1',lwp1
                         
if (fi%wp_hgt_flag == 0 .or.  & !for wp_hgt_flg = 0,1,2,3, homo wat is assumed
    fi%wp_hgt_flag == 1 .or.  &
    fi%wp_hgt_flag == 2 .or.  &
    fi%wp_hgt_flag == 3 ) then
   lwc1 = lwp1/dz1*1e-3   !  gm-2 km-1 
                          !  gm-2 1e-3 m-1
                          !  1e-3 gm-3 
   plwc( itop_lev:ibot_lev-1,icc ) = lwc1  ![gm-3]
else if (fi%wp_hgt_flag == 4) then
   
   plwc( 1:maxlay,icc) = linear_clc(itop_lev,ibot_lev-1,1,lwp1) !lwp [gm-2], lwc output [gm-3], dz[km]

endif

!   print*,'WATER',zt,zb,dz1 ,tau1,beta1w,ire,re1,lwc1

   pre(  itop_lev:ibot_lev-1,icc )  = re1


 endif !Water

!print*,'wpf>0',icc,itop_lev,ibot_lev-1,fi%wp_hgt_flag
!print*,'lwc profile',plwc( itop_lev:ibot_lev-1 ,icc)
!print*,'liq re',pre(  itop_lev:ibot_lev-1 ,icc )
!print*,'total integrated lwp',sum(plwc( itop_lev:ibot_lev-1 ,icc)*dz(itop_lev:ibot_lev-1)*1e+3),'orig',lwp1
                                    !gm-3                            m


 if ( ipf > 0 ) then !ICE===============

 !interpolation of Qext over de (05/01/2025)
  Qext1=rinterp2(nde,sw_py%de(1:nde,ipy_model,icld_ret_band),&
                sw_py%ext(1:nde,ipy_model,icld_ret_band),de1)
! print*,'de1=',de1,'Qext1',Qext1
! pause

! Qext to Beta/IWC
  Beta1i = Qext1 /(de1*0.9167)*1.5 *1000.  ![1e-3 m2 g-1]
  iwp1 = (tau1 * ipf)/beta1i*1e+3          ![1e+3 gm-2]

!print*,'ipf=',ipf,'beta1i=',beta1i,'tau1',tau1,'iwp1',iwp1,'dz1 (km)',dz1

 if (fi%wp_hgt_flag == 0)  then !homo prof for ice
  iwc1 = iwp1 / dz1*1e-3  ! gm-2 km-1
                          ! gm-2 1e-3 m-1
                          ! 1e-3 gm-3                     
  piwc( itop_lev:ibot_lev-1 ,icc) = iwc1  ![gm-3]

 else if (fi%wp_hgt_flag == 1) then !increasing prof for ice
   
  piwc( 1:maxlay ,icc) = linear_clc(itop_lev,ibot_lev-1,1,iwp1)! iwp [gm-2], iwc [gm-3], dz[km]
 else if (fi%wp_hgt_flag == 2) then !decreasing prof for ice
  piwc( 1:maxlay ,icc) = linear_clc(itop_lev,ibot_lev-1,2,iwp1)! iwp [gm-2], iwc [gm-3], dz[km]
 else if (fi%wp_hgt_flag == 3) then !decreasing prof for ice based on Ham et al. (2013)
  piwc( 1:maxlay ,icc) = linear_clc(itop_lev,ibot_lev-1,3,iwp1) ! iwp [gm-2], iwc [gm-3], dz[km]
 else if (fi%wp_hgt_flag == 4) then !decreasing prof for ice based on Ham et al. (2013)
  piwc( 1:maxlay ,icc) = linear_clc(itop_lev,ibot_lev-1,3,iwp1) ! iwp [gm-2], iwc [gm-3], dz[km]
 endif
  
!  print*,'ICE',zt,zb,dz1 ,tau1,beta1i ,ide,de1,iwc1

  pde(  itop_lev:ibot_lev-1 ,icc ) = de1

!print*,'ipf>0',icc,itop_lev,ibot_lev-1,fi%wp_hgt_flag
!print*,'iwc profile',piwc( itop_lev:ibot_lev-1 ,icc)
!print*,'ice de',pde(  itop_lev:ibot_lev-1 ,icc )
! print*,'total integrated iwp',sum(piwc( itop_lev:ibot_lev-1 ,icc)*dz(itop_lev:ibot_lev-1)*1e+3),'orig',iwp1

 endif !ICE


 endif
 enddo OVERLAP
endif


end subroutine ff_cloud_init
!=======================================================================
subroutine ff_cloud_init_tau_cor(icc)
implicit none
integer ,intent(IN) :: icc

integer io,ire,ide ,itop_lev,ibot_lev
real  zt,zb ,dz1,tau1
real  re1,de1, Beta1w,Beta1i ,lwc1,iwc1 ,wpf,ipf , Qext1 
!integer ire1,ire2,ide1,ide2 !(02/28/2025)
!real rr1,rr2,dd1,dd2 !(02/28/2025)
integer nre,nde
real lwp1,iwp1 !by SHam (02/12/2026) to consider fi%wp_hgt_flag



!(SHam 11/15/2024)---------------------------------------------------------------------
!Select icld_ret_band when the Fu-Liou band includes 0.65 um (MODIS).
!Need further attention if a different wavelength is used for the cloud optical depth.
!Note that for aerosol, 0.55 um is conventionally used.


do icld_ret_band=1,sw_misc%NSWBANDS
   if (  0.65 .ge. sw_misc%BND_UM(1,icld_ret_band) .and. &
    &    0.65 .le. sw_misc%BND_UM(2,icld_ret_band) ) exit
enddo

!print*,'selected icld_ret_band',icld_ret_band,&
!  &  sw_misc%BND_UM(1,icld_ret_band),sw_misc%BND_UM(2,icld_ret_band)
!pause
!---------------------------------------------------------------------------------------


 pre(1:maxlay,icc) =0.0
plwc(1:maxlay,icc) =0.0
 pde(1:maxlay,icc) =0.0
piwc(1:maxlay,icc) =0.0

nre=sw_misc%nwat_Re
nde=sw_misc%nice_De

!print*,isl,icc,fi%fc(icc)%cldfrac,fi%fc(icc)%novl,'ff_water_cloud_init'

if ( fi%fc(icc)%cldfrac > 0.) then
 OVERLAP: do io = 1,fi%fc(icc)%novl
 if ( fi%fc(icc)%rphase(io) >= 1.0 .and. fi%fc(icc)%rphase(io) <= 2.0 ) then
 wpf = 2.0-fi%fc(icc)%rphase(io) ! Water Phase Fraction phase=1 wpf=1 / phase = 2 wpf=0
 ipf = fi%fc(icc)%rphase(io) -1.0  ! ICE Phase Fraction phase=1 wpf=1 / phase = 2 wpf=0

 itop_lev = fi%fc(icc)%icld_top(io)
 ibot_lev = fi%fc(icc)%icld_bot(io)+1

 zt =fi%zz(itop_lev) !Meters
 zb =fi%zz(ibot_lev) !Meters

 dz1 = (zt-zb)/1000.  ! Thickness in KM

!!HG-20261218
!if (dz1 <= 0.0) then
!   print *, 'CLOUD GEOM: icc, io, top, bottom=', &
!        icc, io, itop_lev, ibot_lev
!   print *, '  pressure top, bottom=', fi%pp(itop_lev), fi%pp(ibot_lev)
!   print *, '  height top, bottom=', zt, zb, ' dz1=', dz1
!endif

!HG-20261219 
if (fi%fc(icc)%sc(io)%mn_lin_tau >0 ) then
 !print*,'icc=',icc,'io=',io
 !print*,'lin_tau',fi%fc(icc)%sc(io)%mn_lin_tau
 !print*,'log tau',fi%fc(icc)%tau_vis(io)
 !print*,'cor tau fact',taucorrection(icc,io) 
  tau1 = exp( log( fi%fc(icc)%sc(io)%mn_lin_tau ) + taucorrection(icc,io) ) 
 !print*,'corrected tau',tau1
else 
  !print*,'GWT or GWH and wavelength < 1.9um but no linear mean available.',icc,io
 ! print*,'use log tau as it is ',fi%fc(icc)%tau_vis(io)
  tau1 = fi%fc(icc)%tau_vis(io)
endif
  re1 =  fi%fc(icc)%re(io)
  de1 =  fi%fc(icc)%de(io)




 if ( wpf > 0 ) then !Water==============


   !interpolation of beta1w over re (05/01/2025)
   ! Note that beta is proportional to (1/re)
   !  beta1w=rinterp2(nre,sw_hu%re(1:nre,icld_ret_band), sw_hu%beta(1:nre,icld_ret_band),re1)
   !print*,'re1',re1,'beta1w=',beta1w

  beta1w=1./rinterp2(nre,sw_hu%re(1:nre,icld_ret_band), 1./sw_hu%beta(1:nre,icld_ret_band),re1)
 !----
 !beta1w (1e+3 is multiplied to beta and thus unit contains 1e-3)
 !=1e+3*Qext/(2re)/rho*1.5 ;Note - the unit of beta1w is [1e-3 m2 g-1]
 !----

!print*,'re1',re1,'beta1w=',beta1w

  lwp1=(tau1*wpf)/beta1w*1e+3 !by SHam (02/12/2026)
! [1e+3 gm-2]                 !The vis COT is partitioned into wat/ice and then
                              !liquid portion is converted into LWP.


! print*,'beta1w=',beta1w,'tau1',tau1,'lwp1',lwp1

if (fi%wp_hgt_flag == 0 .or.  & !for wp_hgt_flg = 0,1,2,3, homo wat is assumed
    fi%wp_hgt_flag == 1 .or.  &
    fi%wp_hgt_flag == 2 .or.  &
    fi%wp_hgt_flag == 3 ) then
   lwc1 = lwp1/dz1*1e-3   !  gm-2 km-1 
                          !  gm-2 1e-3 m-1
                          !  1e-3 gm-3 
   plwc( itop_lev:ibot_lev-1,icc ) = lwc1  ![gm-3]
else if (fi%wp_hgt_flag == 4) then

   plwc( 1:maxlay,icc) = linear_clc(itop_lev,ibot_lev-1,1,lwp1) !lwp [gm-2], lwc output [gm-3], dz[km]

endif

!   print*,'WATER',zt,zb,dz1 ,tau1,beta1w,ire,re1,lwc1

   pre(  itop_lev:ibot_lev-1,icc )  = re1

 endif !Water


 if ( ipf > 0 ) then !ICE===============


 !interpolation of Qext over de (05/01/2025)
  Qext1=rinterp2(nde,sw_py%de(1:nde,ipy_model,icld_ret_band),&
                sw_py%ext(1:nde,ipy_model,icld_ret_band),de1)
! print*,'de1=',de1,'Qext1',Qext1
! pause

! Qext to Beta/IWC
  Beta1i = Qext1 /(de1*0.9167)*1.5 *1000.  ![1e-3 m2 g-1]
  iwp1 = (tau1 * ipf)/beta1i*1e+3          ![1e+3 gm-2]

  !HG-20261219
 !print*,'ipf=',ipf,'beta1i=',beta1i,'tau1',tau1,'iwp1',iwp1,'dz1 (km)',dz1

 if (fi%wp_hgt_flag == 0)  then !homo prof for ice
  iwc1 = iwp1 / dz1*1e-3  ! gm-2 km-1
                          ! gm-2 1e-3 m-1
                          ! 1e-3 gm-3                     
  piwc( itop_lev:ibot_lev-1 ,icc) = iwc1  ![gm-3]

 else if (fi%wp_hgt_flag == 1) then !increasing prof for ice

  piwc( 1:maxlay ,icc) = linear_clc(itop_lev,ibot_lev-1,1,iwp1)! iwp [gm-2], iwc [gm-3], dz[km]
 else if (fi%wp_hgt_flag == 2) then !decreasing prof for ice
  piwc( 1:maxlay ,icc) = linear_clc(itop_lev,ibot_lev-1,2,iwp1)! iwp [gm-2], iwc [gm-3], dz[km]
 else if (fi%wp_hgt_flag == 3) then !decreasing prof for ice based on Ham et al. (2013)
  piwc( 1:maxlay ,icc) = linear_clc(itop_lev,ibot_lev-1,3,iwp1) ! iwp [gm-2], iwc [gm-3], dz[km]
 else if (fi%wp_hgt_flag == 4) then !decreasing prof for ice based on Ham et al. (2013)
  piwc( 1:maxlay ,icc) = linear_clc(itop_lev,ibot_lev-1,3,iwp1) ! iwp [gm-2], iwc [gm-3], dz[km]
 endif

!  print*,'ICE',zt,zb,dz1 ,tau1,beta1i ,ide,de1,iwc1

  pde(  itop_lev:ibot_lev-1 ,icc ) = de1

!HG-20261219  
! print*,'ipf>0',icc,itop_lev,ibot_lev-1,fi%wp_hgt_flag
! print*,'iwc profile',piwc( itop_lev:ibot_lev-1 ,icc)
! print*,'ice de',pde(  itop_lev:ibot_lev-1 ,icc )
! print*,'total integrated iwp',sum(piwc( itop_lev:ibot_lev-1 ,icc)*dz(itop_lev:ibot_lev-1)*1e+3),'orig',iwp1

 endif !ICE

 endif
 enddo OVERLAP
endif

end subroutine ff_cloud_init_tau_cor

subroutine ff_water ( ib,icc)
! ******************************************************************
! tw, ww, and www are the optical depth, single scattering albedo,
! and expansion coefficients of the phase function ( 1, 2, 3, and
! 4) due to the Mie scattering of water clouds for a given layer.
! By using the mean single scattering properties of the eight drop
! size distributions in each spectral band, the single scattering
! properties of a water cloud with the given liquid water content
! and effective radius are obtained from Hu-Stamnes(1992)
! ******************************************************************
!

!HG-20261218  
use, intrinsic :: ieee_arithmetic, only: ieee_is_finite

  
implicit none
integer ,intent(IN) :: icc ,ib
integer i,ii ,ire

real x1,x2,x3,x4
real ,dimension(maxlay):: tw,ww
real www(maxlay,4)
!integer ire1,ire2 !(02/28/2025)
!real rr1,rr2 !(02/28/2025)
real re1 !(02/28/2025)
real tau,omega,asy !(02/28/2025)
real f,fw !(02/28/2025)
integer nre
real beta,beta2


tw=0.
ww=0.
www=0.0
nre=sw_misc%nwat_Re

LAYERS : do i = 1, nv

if ( plwc(i, icc) >= 1.0e-5 ) then
re1=pre(i ,icc)
x1=0. ! Please Compiler
!---sw----

 if (isl == 1) then


!tw(i),ww(i),x1;removed
   !beta2=rinterp2(nre,sw_hu%re(1:nre,ib), sw_hu%beta(1:nre,ib),re1)
   beta=1./rinterp2(nre,sw_hu%re(1:nre,ib), 1./sw_hu%beta(1:nre,ib),re1)
   !print*,'beta,beta2',beta,beta2,dz(i) * plwc(i ,icc)*beta,dz(i) * plwc(i ,icc)*BETA2  
   tau = dz(i) * plwc(i ,icc) *  & !! dz(KM) .. lwc(g/m3) ..beta/lwc (Km-1 m3/g) ..so tw()
           beta
   omega = 1.0- rinterp2(nre,sw_hu%re(1:nre,ib), sw_hu%omssa(1:nre,ib),re1)
   asy =  rinterp2(nre,sw_hu%re(1:nre,ib), sw_hu%asy(1:nre,ib),re1)


!print*,'isl,ib',isl,ib
!print*,'target re',re1
!print*,'intrp beta',rinterp2(nre,sw_hu%re(1:nre,ib), sw_hu%beta(1:nre,ib),re1)
!print*,'intrp coalb',rinterp2(nre,sw_hu%re(1:nre,ib), sw_hu%omssa(1:nre,ib),re1)
!print*,'intrp asy',asy
!pause
!---lw----
 elseif (isl == 2) then

  beta=1./rinterp2(nre,lw_hu%re(1:nre,ib),1./lw_hu%beta(1:nre,ib),re1)
  tau  = dz(i) * plwc(i ,icc) *  & !! dz(KM) .. lwc(g/m3) ..beta/lwc (Km-1 m3/g) ..so tw()
          beta
  omega = 1.0-rinterp2(nre,lw_hu%re(1:nre,ib),lw_hu%omssa(1:nre,ib),re1)
  asy =   rinterp2(nre,lw_hu%re(1:nre,ib),lw_hu%asy(1:nre,ib),re1)

!print*,'isl,ib',isl,ib
!print*,'target re',re1
!print*,'intrp beta',rinterp2(nre,lw_hu%re(1:nre,ib),lw_hu%beta(1:nre,ib),re1)
!print*,'intrp coalb',rinterp2(nre,lw_hu%re(1:nre,ib),lw_hu%omssa(1:nre,ib),re1)
!print*,'intrp asy',rinterp2(nre,lw_hu%re(1:nre,ib),lw_hu%asy(1:nre,ib),re1)
!pause
 endif!lw
!---------


 x1 = asy

!option1: HG option ------------------
! x2 = x1 * x1
! x3 = x2 * x1
! x4 = x3 * x1
!option2: actual phase function-------
 if (isl==1) then
  x2=rinterp2(nre,sw_hu%re(1:nre,ib),sw_hu%PF(2,1:nre,ib),re1)
  x3=rinterp2(nre,sw_hu%re(1:nre,ib),sw_hu%PF(3,1:nre,ib),re1)
  x4=rinterp2(nre,sw_hu%re(1:nre,ib),sw_hu%PF(4,1:nre,ib),re1)
 else if (isl==2) then
  x2=rinterp2(nre,lw_hu%re(1:nre,ib),lw_hu%PF(2,1:nre,ib),re1)
  x3=rinterp2(nre,lw_hu%re(1:nre,ib),lw_hu%PF(3,1:nre,ib),re1)
  x4=rinterp2(nre,lw_hu%re(1:nre,ib),lw_hu%PF(4,1:nre,ib),re1)
 endif
!----------------------------------
! We decided to remove any delta-scaling in this part. (03/05/2025) SHam
! The reason is that
! 1) adjust4 or adjust2 in ff_sw_solver or ff_lw_solver
!    arealdy takes care of delta-scaling method.
!    The duplicated process in here should not affect that much
!    but the delta-scaling performed here is only for cloud scattering
!    phase function, while the delta-scaling performed in solver code
!    is applied for aer+cld+gas combined scattering phase function.
! 2) In the ff_sw_solver.f90 code, the unscaled original tau is kept as
!    tt(i). This is needed for computing SW direct component using
!    exp(-tau/mu0). If the delat-scaling is performed, tau gets smaller
!    and direct component can be overestimated if the scaled tau is used.
!    For total (dif+dir) components, delta-scaling will give consistent
!    answer. 
!    Therefore, we should not scale tau here since it will reduce the tt(i),
!    affecting direct SW component.
!----------------------------------
if (isl==1) then !no scaling
 f=0.
 fw=f*omega
 tw(i)=( 1.0 - fw ) * tau
 ww(i) = ( 1.0 - f ) * omega / ( 1.0 - fw )
 x1=( x1 - f ) / ( 1.0 - f )
 x2=( x2 - f ) / ( 1.0 - f )
 x3=( x3 - f ) / ( 1.0 - f )
 x4=( x4 - f ) / ( 1.0 - f )
else if ( isl == 2 ) then ! no scaling
 tw(i) = tau
 ww(i) = omega
else
 STOP ' isl SW=1 LW=2'
endif
!----------------------------------
  www(i,1) = 3.0 * x1
  www(i,2) = 5.0 * x2
  www(i,3) = 7.0 * x3
  www(i,4) = 9.0 * x4

!print*,'water cld: ib',ib,'ire',ire
!print*,'HG',x1,x1**2,x1**3,x1**4
!print*,'actual Water PF',x1,x2,x3,x4
!pause


!HG-20261218
!if (isl == 2 .and. .not. ieee_is_finite(tw(i))) then
!   print *, 'BAD WATER: isl=', isl, ' band=', ib, &
!        ' icc=', icc, ' layer=', i, ' nre=', nre
!   print *, '  dz=', dz(i), ' lwc=', plwc(i,icc), &
!        ' re=', re1, ' beta=', beta, ' omega=', omega, &
!        ' tau=', tau, ' tw=', tw(i)
!
!   !if (isl == 2 .and. ib == 14) then
!      print *, '  pressure top, bottom:', fi%pp(i), fi%pp(i+1)
!      print *, '  height top, bottom:', fi%zz(i), fi%zz(i+1)
!      print *, '  temperature top, bottom:', fi%pt(i), fi%pt(i+1)
!   !endif
!   
!endif
  
 endif !plwc

enddo LAYERS
!print*,'tau:',ib,sum(tw(1:nv))
optwat(1:nv,1,icc)   = tw(1:nv)
optwat(1:nv,2,icc)   = ww(1:nv)
optwat(1:nv,3:6,icc) = www(1:nv,1:4)

if (isl == 1 .and. ib == icld_ret_band) then
  !print*,'total tau (wat) =',sum(tw(:))
endif

where ( tw(1:nv) > 0 .and. optwat(1:nv,2,icc) > ssamax ) optwat(1:nv,2,icc) = ssamax


return
end subroutine ff_water

!=======================================================================
subroutine ff_ice ( ib,icc)

implicit none
integer ,intent(IN) :: icc ,ib
integer i,ii,ide

real x1,x2,x3,x4
real ,dimension(maxlay):: tw,ww
real www(maxlay,4)
real Beta1,Qext1,de1

real fd,omega,f,fw,tau,asy

real tau_unscaled, omega_unscaled, asy_unscaled
!integer ide1,ide2 !(02/28/2025)
!real dd1,dd2 !(02/28/2025)
integer nde

tau_unscaled=0.
omega_unscaled=0. !(02/12/2026)
asy_unscaled=0.   !(02/12/2026)

tw=0.
ww=0.
www=0.0

nde=sw_misc%nice_De

LAYERS : do i = 1, nv
tau=0.
de1=0.


if ( piwc(i ,icc) >= 1.0e-5 ) then

 de1=pde(i,icc)

!---sw-------------------------------
 if (isl == 1) then
   
     !Qext to Beta/IWC
     Qext1 = rinterp2(nde,sw_py%de(1:nde,ipy_model,ib),&
                      sw_py%ext(1:nde,ipy_model,ib),de1)
     Beta1 = Qext1 /(de1*0.9167)*1.5 *1000. !! (KM-1 m3/g)
     tau=dz(i) * piwc(i ,icc) * beta1
     omega=  rinterp2(nde,sw_py%de(1:nde,ipy_model,ib),&
                     sw_py%ssa(1:nde,ipy_model,ib),de1)
     asy=  rinterp2(nde,sw_py%de(1:nde,ipy_model,ib),&
                     sw_py%asy(1:nde,ipy_model,ib),de1)

!print*,'isl,ib',isl,ib
!print*,'target de',de1
!print*,'intrp asy',asy
!print*,'intrp omega',omega
!print*,'intrp Qext',Qext1
!pause
!---lw-------------------------------
 elseif (isl == 2) then


     !Qext to Beta/IWC
     Qext1 = rinterp2(nde,lw_py%de(1:nde,ipy_model,ib),&
                      lw_py%ext(1:nde,ipy_model,ib),de1)
     Beta1 = Qext1 /(de1*0.9167)*1.5 *1000. !! (KM-1 m3/g)
     tau=dz(i) * piwc(i ,icc) * beta1
     omega=  rinterp2(nde,lw_py%de(1:nde,ipy_model,ib),&
                      lw_py%ssa(1:nde,ipy_model,ib),de1)
     asy= rinterp2(nde,lw_py%de(1:nde,ipy_model,ib),&
                      lw_py%asy(1:nde,ipy_model,ib),de1)

!print*,'isl,ib',isl,ib
!print*,'target de',de1
!print*,'intrp asy',asy
!print*,'intrp omega',omega
!print*,'intrp Qext',Qext1
!pause
 endif!lw
!-----------------------------------

  x1=  asy
!-------------------------------------------
!option1: HG option ------------------
! x2 = x1 * x1
! x3 = x2 * x1
! x4 = x3 * x1
!option2: actual phase function-------
 if (isl==1) then
  x2=rinterp2(nde,sw_py%de(1:nde,ipy_model,ib),sw_py%pf(2,1:nde,ipy_model,ib),de1)
  x3=rinterp2(nde,sw_py%de(1:nde,ipy_model,ib),sw_py%pf(3,1:nde,ipy_model,ib),de1)
  x4=rinterp2(nde,sw_py%de(1:nde,ipy_model,ib),sw_py%pf(4,1:nde,ipy_model,ib),de1)
 else if (isl==2) then
  x2=rinterp2(nde,lw_py%de(1:nde,ipy_model,ib),lw_py%pf(2,1:nde,ipy_model,ib),de1)
  x3=rinterp2(nde,lw_py%de(1:nde,ipy_model,ib),lw_py%pf(3,1:nde,ipy_model,ib),de1)
  x4=rinterp2(nde,lw_py%de(1:nde,ipy_model,ib),lw_py%pf(4,1:nde,ipy_model,ib),de1)
 endif
!----------------------------------
!print*,'ice cld: ib',ib,'ire',ide,'ipy_model',ipy_model
!print*,'HG',x1,x1**2,x1**3,x1**4
!print*,'actual ice PF',x1,x2,x3,x4
!pause

!print*,'x1,x2,x3,x4',x1,x2,x3,x4


!----------------------------------
! We decided to remove any delta-scaling in this part. (03/05/2025) SHam
! The reason is that
! 1) adjust4 or adjust2 in ff_sw_solver or ff_lw_solver
!    arealdy takes care of delta-scaling method.
!    The duplicated process in here should not affect that much
!    but the delta-scaling performed here is only for cloud scattering
!    phase function, while the delta-scaling performed in solver code
!    is applied for aer+cld+gas combined scattering phase function.
! 2) In the ff_sw_solver.f90 code, the unscaled original tau is kept as
!    tt(i). This is needed for computing SW direct component using
!    exp(-tau/mu0). If the delat-scaling is performed, tau gets smaller
!    and direct component can be overestimated if the scaled tau is used.
!    For total (dif+dir) components, delta-scaling will give consistent
!    answer. 
!    Therefore, we should not scale tau here since it will reduce the tt(i),
!    affecting direct SW component.
!----------------------------------
if (isl==1) then  !no scaling
  f=0.
  fw=f*omega
  tw(i)=( 1.0 - fw ) * tau
  ww(i) = ( 1.0 - f ) * omega / ( 1.0 - fw )
  x1=( x1 - f ) / ( 1.0 - f )
  x2=( x2 - f ) / ( 1.0 - f )
  x3=( x3 - f ) / ( 1.0 - f )
  x4=( x4 - f ) / ( 1.0 - f )
else if ( isl == 2 ) then ! no scaling
  tw(i) = tau
  ww(i) = omega 
else
 STOP ' isl SW=1 LW=2'
endif

!print*,'final x1,x2,x3,x4',x1,x2,x3,x4
 tau_unscaled=tau_unscaled+tau
 omega_unscaled=omega !the last vertical grid value, no accumulation
 asy_unscaled=asy !the last vertical grid value, no accumulation
 
www(i,1) = 3.0 * x1
www(i,2) = 5.0 * x2
www(i,3) = 7.0 * x3
www(i,4) = 9.0 * x4
endif !lwc>0

 !if (isl == 1 .and. ib == icld_ret_band) print*,'i=',i,tau,piwc(i ,icc),beta1,dz(i),omega,asy
enddo LAYERS
!print*,'tau:',ib,sum(tw(1:nv))
optice(1:nv,1,icc)   = tw(1:nv)
optice(1:nv,2,icc)   = ww(1:nv)
optice(1:nv,3:6,icc) = www(1:nv,1:4)


!if (isl == 1 .and. ib == icld_ret_band) then
 if (isl == 1 .and. (ib == icld_ret_band) ) then
  !print*,'total tau (ice) =',tau_unscaled,tau,omega_unscaled,asy_unscaled,'ib=',ib,'isl=',isl
endif

 where ( tw(1:nv) > 0 .and. optice(1:nv,2,icc) > ssamax ) optice(1:nv,2,icc) =ssamax


!if (sum(fi%fc(icc)%tau_vis(:))>0  .and.isl==1 .and. ib ==13) then
! print*,'fi%fc(icc)%tau_vis(:)',fi%fc(icc)%tau_vis(:)
! print*,'sum(fi%fc(icc)%tau_vis(:))=',sum(fi%fc(icc)%tau_vis(:))
! print*,'total tw',sum(tw(1:nv))
!pause
!endif

return
end subroutine ff_ice

!==============================================
real function rinterp(n,x,y,xi)
integer ,intent(in) :: n
real ,intent(in) :: x(n ) ,y(n ) ,xi
real dydx
real yi
integer i

if ( xi <= x(1) ) then
 yi=y(1)
elseif ( xi >= x(n ) ) then
yi = y(n)
else

 do i =1,n-1
  if ( xi > x(i) .and. xi < x(i+1) ) then
   dydx =  ( y(i+1) -y(i) ) / ( x(i+1) -x(i) )
   yi = y(i) + dydx * ( xi-x(i) )
   exit

  endif
 enddo
endif

rinterp = yi

END function rinterp
!==============================================
real function rinterp2(n,x,y,xi)
integer ,intent(in) :: n
real ,intent(in) :: x(n ) ,y(n ) ,xi
real dydx
real yi
integer i



if ( xi <= x(1) ) then
 yi=y(1)
elseif ( xi >= x(n ) ) then
 yi = y(n)
else

 i = minloc(abs(x - xi),dim=1)
 if (xi < x(i) ) then 
   dydx =  ( y(i) -y(i-1) ) / ( x(i) -x(i-1) )
   yi = y(i-1) + dydx * ( xi-x(i-1) )
 else if (xi >= x(i) ) then 
   dydx =  ( y(i+1) -y(i) ) / ( x(i+1) -x(i) )
   yi = y(i) + dydx * ( xi-x(i) )

 endif
endif

rinterp2 = yi

END function rinterp2
!==============================================
!===========================================================
! Note by SHam (02/12/2026)
! The original k1 index in input paramters was removed since we 
! can get the entire profile between kb and ke, instead of specific k1.
!===========================================================
!real function linear_clc(kb,ke,k1,mode,wp1)
 function linear_clc(kb,ke,mode,wp1) result(wpx)
 !                              gm-2
!===========================================================
implicit none
real,intent(IN):: wp1
integer,intent(IN):: kb,ke,mode
real:: wpx(maxlay)

integer:: k,kk
real ss0(maxlay),zmid(maxlay)
integer ibx,iex,idx
real ztot,dkm

wpx(:)=0.

if ( mode == 1 ) then
 ibx=ke
 iex=kb
 idx=-1
elseif( mode >= 2 ) then
 ibx=kb
 iex=ke
 idx=1
endif

ztot=sum( dz(kb:ke) ) !dz and ztot in km
!print*,'dz(1:maxlay)',dz(1:maxlay)
!print*,'kb:ke',kb,ke,'ztot (km)',ztot 
!print*,'dz(kb:ke)=',dz(kb:ke)

 kk=0
 zmid=0
 do k = ibx,iex,idx
  kk=kk+1
  if ( kk == 1 ) zmid(kk) = dz(k)*0.5
  if ( kk >  1 ) zmid(kk)=zmid(kk-1)+ dz(k)*0.5 +dz(k-(1*idx))*0.5
 enddo

if ( idx == -1 ) zmid(1:kk) = zmid(kk:1:-1)

zmid(1:kk) =   zmid(1:kk) / ztot

!print*,'Zmid',zmid(1:kk)

!!! ss0(1:kk) ! becomes the linearly increasing with depth, fractional water path per layer 

if ( mode <= 2 ) ss0(1:kk) =  float(kk)*zmid(1:kk) /  sum(zmid(1:kk))

if ( mode == 3 ) then
 DKM=ztot
 if ( DKM > 11.5 ) DKM= 11.5
 if ( DKM < 0.0 )  DKM= 0.0
  ss0(1:kk) =  ( 1.0- ABS( zmid(1:kk) - DKM *0.05-0.425) )
  ss0(1:kk) =    float(kk)* ss0(1:kk) / sum( ss0(1:kk) )
endif

 wpx(kb:ke) = wp1* (ss0(1:kk) ) / (ztot*1000.) 
 wpx(kb:ke) = wpx(kb:ke)  * wp1/ ( sum(wpx(kb:ke)*(dz(kb:ke))*1000.) ) !! Normalize to insure consistent IWP

end function linear_clc



!=======================================================================
END MODULE CLOUDS_MODULE
