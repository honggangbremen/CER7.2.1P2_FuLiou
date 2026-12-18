MODULE Aerosol_SWLW_Module
USE FF_INPUT ,only : fi,nv,maxswbands,maxlwbands,maxlay,mxac,nac,ssamax,isl
USE FLEX_CONFIGURATION_MODULE , only : sw_misc ,sw_aer ,lw_misc ,lw_aer
USE FF_EXTRAS,only: sh_rh
USE CLOUDS_MODULE , only: rinterp2

implicit none

TYPE AERX_TYPE
 real tae(maxlay,mxac)
 real wae(maxlay,mxac)
 real wwae(maxlay,4,mxac)
 END TYPE AERX_TYPE

TYPE (AERX_TYPE) aerx

real ,save,dimension(maxlay,maxswbands,mxac) :: a_tau1,a_ssa1,a_asy1

real rhx(9)
!data rhx /-1.0E36 ,50.,70.,80.,90.,95.,98.,99., 1E+36/
 data rhx /0. ,50.,70.,80.,90.,95.,98.,99., 100./

!----added on 08/27/2025 to consider direct input option
integer:: dapi_nsw, dapi_nlw
real,allocatable,dimension(:):: dapi_sw_wl, dapi_lw_wl
!data dapi_sw_wl /0.311, 0.341, 0.402, 0.468, 0.546, 0.641, 0.740, 0.839, 0.961, 1.206, 1.621, 2.154, 2.900, 3.734/
!data dapi_lw_wl /4.9043,    5.5728,    6.5126,    7.5714,   &
!                 8.5455,    9.6475,   11.3520,   13.7127,   &
!                 16.7219,   21.7593,   30.3571,   60./


TYPE DAPI_TYPE
sequence
real tau
real ssa
real asy
end type DAPI_TYPE

TYPE (DAPI_TYPE), allocatable,dimension(:,:):: dapi_sw ,dapi_lw
!----added on 08/27/2025 to consider direct input option

CONTAINS
!========================================================================
subroutine aerosol_SWLW_A
implicit none
integer i,k ,irh,ib,iac, irh1,irh2
real rha,rhb ,rh1
real p1,tp,h1 !Ed4 approach

real d1,d2



!print*,'fi%nac',fi%nac
!print*,'fi%itps',fi%itps(1:fi%nac)
!print*,'fi%a_wli',fi%a_wli
!print*,'fi%a_taus',fi%a_taus(1:fi%n_atau,1:fi%nac)
!print'(a15,100f7.3)','misc%um_bnd',misc%bnd_um(1,:)
!print'(a15,100f7.3)','misc%um_bnd',misc%bnd_um(2,:)



where ( fi%itps .GE. 4 .AND. fi%itps .LE. 8) fi%itps = fi%itps + 15 ! Map Old Lacis to New Lacis Dust Types.



LAYERS: do i = 1,nv

! find RH bin-->
 !---Ed5--
 rha = sh_rh(fi%pt(i),fi%pp(i),fi%ph(i))
 rhb = sh_rh(fi%pt(i+1),fi%pp(i+1),fi%ph(i+1))
 rh1 = (rha+rhb) *0.5
 !----
 
 !---Ed4---
!p1=(fi%pp(i)+fi%pp(i+1))*0.5
!tp=(fi%pt(i)+fi%pt(i+1))*0.5
!h1=(fi%ph(i)+fi%ph(i+1))*0.5
!rh1=sh_rh(tp,p1,h1)
 !---------

! print*,'i',i,'fi%pt(i),fi%pp(i),fi%ph(i)',fi%pt(i),fi%pp(i),fi%ph(i)
! print*,'rha,rhb',rha,rhb,rh1

 if (rh1 > 100.) rh1=99.99
 if (rh1 < 0.) rh1=0.01

 do k =1,8
 irh = k
 if ( rh1 > rhx(k) .and. rh1 < rhx(k+1) ) exit
 enddo

!if(i==1) print*,'RH bins',rhx(1:8)
!if(i==1) print*,'i     P     T     H2O    RH    RHidx'
!print'(I3,f6.1,1x,f6.1,1x,e8.1,1x,f6.1,1x,I3)',i,p1,tp,h1,rh1,irh

! print*,'rh index ',irh
!if (i==nv) pause

! find RH bin--<

 irh1=irh
 irh2=irh+1
 if (irh1 == 8) irh2=8
 if (irh1 == irh2) then
   d1=1.
   d2=0.
 else 
   d1=(rhx(irh2)-rh1)/(rhx(irh2)-rhx(irh1) )
   d2=(rh1-rhx(irh1))/(rhx(irh2)-rhx(irh1) )
   
 endif

 if( abs(d1+d2-1.) > 0.01) stop 'strange d1,d2 in lw_aerosol.f90'

Constituent: do iac = 1,nac
if ( isl == 1 ) then
SW_Band :do ib=1,sw_misc%nswbands
!a_ssa1(i,ib,iac) = sw_aer%SSA(irh,ib,fi%itps(iac))
!a_asy1(i,ib,iac) = sw_aer%ASY(irh,ib,fi%itps(iac))
!a_tau1(i,ib,iac) = sw_aer%EXT(irh,ib,fi%itps(iac)) &
!* fi%a_taus(1,iac) * fi%aprofs(i,iac) / 100.
!---
 a_ssa1(i,ib,iac) = sw_aer%SSA(irh1,ib,fi%itps(iac))*d1 + &
                    sw_aer%SSA(irh2,ib,fi%itps(iac))*d2
 a_asy1(i,ib,iac) = sw_aer%ASY(irh1,ib,fi%itps(iac))*d1 + &
                    sw_aer%ASY(irh2,ib,fi%itps(iac))*d2
 a_tau1(i,ib,iac) = ( sw_aer%EXT(irh1,ib,fi%itps(iac))*d1 + &
                       sw_aer%EXT(irh2,ib,fi%itps(iac))*d2 ) &
                      * fi%a_taus(1,iac) * fi%aprofs(i,iac) / 100.

if ( a_ssa1(i,ib,iac) > ssamax ) a_ssa1(i,ib,iac)= ssamax ! Limit SSA

!--temporary--
!if((ib==20).and. iac == 1 ) then
! if (i == 1) print*,'total column',fi%a_taus(1,iac),sum(fi%a_taus(1,:)),sum(fi%aprofs(1:nv,iac)),fi%nv,nv
! print*,irh,i,ib,iac,fi%itps(iac),sw_aer%EXT(irh,ib,fi%itps(iac)),a_tau1(i,ib,iac),a_ssa1(i,ib,iac),fi%aprofs(i,iac)/100.
! print*,irh,i,fi%itps(iac),fi%a_taus(1,iac),sw_aer%EXT(irh,ib,fi%itps(iac)),fi%aprofs(i,iac)/100.,a_tau1(i,ib,iac)
! print*,sum(a_tau1(1:i,ib,iac)),sum(fi%aprofs(1:i,iac))

! if (i == nv) print*,'sum of a_tau1(1:nv,ib,iac)',sum(a_tau1(1:nv,ib,iac))

!endif
!--temporary--

enddo SW_Band
endif
if ( isl == 2 ) then
LW_Band :do ib=1,lw_misc%nlwbands
!a_ssa1(i,ib,iac) = lw_aer%SSA(irh,ib,fi%itps(iac))
!a_asy1(i,ib,iac) = lw_aer%ASY(irh,ib,fi%itps(iac))
!a_tau1(i,ib,iac) = lw_aer%EXT(irh,ib,fi%itps(iac)) &
!                    * fi%a_taus(1,iac) * fi%aprofs(i,iac) / 100.

 a_ssa1(i,ib,iac) =  lw_aer%SSA(irh1,ib,fi%itps(iac))*d1 + &
                     lw_aer%SSA(irh2,ib,fi%itps(iac))*d2
 a_asy1(i,ib,iac) = lw_aer%ASY(irh1,ib,fi%itps(iac))*d1 + &
                    lw_aer%ASY(irh2,ib,fi%itps(iac))*d2
 a_tau1(i,ib,iac) = ( lw_aer%EXT(irh1,ib,fi%itps(iac))*d1 + &
                      lw_aer%EXT(irh2,ib,fi%itps(iac))*d2) &
                     * fi%a_taus(1,iac) * fi%aprofs(i,iac) / 100.

 if ( a_ssa1(i,ib,iac) > ssamax ) a_ssa1(i,ib,iac)= ssamax ! Limit SSA

! print*,i,ib,ibx,iac,fi%itps(iac),a_tau1(i,ib,iac),a_ssa1(i,ib,iac),fi%aprofs(i,iac)/100.
 enddo LW_Band
endif

enddo Constituent

!print'(I3,2f9.3,3f8.2,3x,f8.1,i3)',i,fi%pp(i:i+1),fi%aprofs(i,1:fi%nac),rh1,irh
enddo LAYERS



! STOP ' aersol_A'

end subroutine aerosol_SWLW_A
!===========================================================================
subroutine aerosol_SWLW_B ( ib )
! *********************************************************************
! tae, wae, and wwae are the optical depth, single scattering albedo,
! and expansion coefficients of the phase function ( 1, 2, 3, and 4 )
! due to the Mie scattering of aerosols for a given layer.
! *********************************************************************
implicit none
integer ,intent(IN) :: ib

integer i,iac
real x1,x2,x3,x4,y1,y2,y3,y4 
real taus(nac),taus_asy(nac), ave_ssa,ave_asy !just for printing!

AEROSOL_CONSTITUENTS  : do iac=1,nac

LEVELS : do  i = 1, nv
 aerx%tae(i,iac) = a_tau1(i,ib,iac)
 aerx%wae(i,iac) = a_ssa1(i,ib,iac)

 x1     = a_asy1(i,ib,iac)

 x2 = x1 * x1
 x3 = x2 * x1
 x4 = x3 * x1
 y1 = 3.0 * x1
 y2 = 5.0 * x2
 y3 = 7.0 * x3
 y4 = 9.0 * x4

 aerx%wwae(i,1,iac) = y1
 aerx%wwae(i,2,iac) = y2
 aerx%wwae(i,3,iac) = y3
 aerx%wwae(i,4,iac) = y4

!if(isl==1 .and. (ib == 1 .or. ib == 11) .and. (iac == 1) ) then
!if(isl==1 .and. (ib == 20) .and. (iac == 1) ) then
!   print*,'i,ib,iac,tae,wae,wwae',i,ib,iac,aerx%tae(i,iac),aerx%wae(i,iac),aerx%wwae(i,1,iac)/3.

!   if (i == nv) print*,'sum of tae',ib,iac,sum(aerx%tae(1:nv,iac))
!endif


 ! crude mean of ssa, asy (including as 0)
if (iac==nac) then
  taus(1:nac)=aerx%tae(i,1:nac)*aerx%wae(i,1:nac)
  taus_asy(1:nac)=taus(1:nac)*aerx%wwae(i,1,1:nac)/3.
!  print*,'aerx%tae(i,1:nac)',aerx%tae(i,1:nac)
!  print*,'taus=',taus(1:nac)
!  print*,'taus_asy',taus_asy(1:nac)
   ave_asy=0.
   ave_ssa=0.

   if(sum(aerx%tae(i,1:nac)) > 0) then
    ave_ssa=sum(taus)/sum(aerx%tae(i,1:nac))
    ave_asy=sum(taus_asy)/sum(taus)
   endif
! print*,'MATCH Aer',isl,ib,i,sum(aerx%tae(i,1:nac)),ave_ssa,ave_asy
endif
!if (iac==nac .and. i == nv) print*,'total sum',sum(aerx%tae(1:nv,1:nac))
enddo LEVELS
enddo AEROSOL_CONSTITUENTS




return
end subroutine aerosol_SWLW_B
!----------------------------------------------------------------
subroutine init_dapi (nsw,nlw,sw_wl,lw_wl)
!----------------------------------------------------------------
integer,intent(IN):: nsw,nlw
real:: sw_wl(nsw), lw_wl(nlw)

dapi_nsw=nsw
dapi_nlw=nlw

allocate(dapi_sw_wl(dapi_nsw))
allocate(dapi_lw_wl(dapi_nlw))
allocate(dapi_sw(maxlay,dapi_nsw))
allocate(dapi_lw(maxlay,dapi_nlw))

dapi_sw_wl(1:dapi_nsw)=sw_wl(1:dapi_nsw)
dapi_lw_wl(1:dapi_nlw)=lw_wl(1:dapi_nlw)

return
end subroutine init_dapi
!----------------------------------------------------------------
subroutine dapi_SWLW_B(isl,ib)
  
implicit none
integer,intent(IN):: ib,isl
real:: wl_target
integer:: iac,i
real x1,x2,x3,x4,y1,y2,y3,y4

!print*,'maxlay in dapi_SWLW_B',maxlay

AEROSOL_CONSTITUENTS  : do iac=1,1 !only one type

LEVELS : do  i = 1, nv
!print*,'iac,i,isl,ib',iac,i,isl,ib
 if (isl==1) then
  wl_target= 0.5*(sw_misc%BND_UM(1,ib)+sw_misc%BND_UM(2,ib))
  aerx%tae(i,iac)=rinterp2(dapi_nsw,dapi_sw_wl(1:dapi_nsw),dapi_sw(i,1:dapi_nsw)%tau,wl_target)
  aerx%wae(i,iac) = rinterp2(dapi_nsw,dapi_sw_wl(1:dapi_nsw),dapi_sw(i,1:dapi_nsw)%ssa,wl_target)
  x1 = rinterp2(dapi_nsw,dapi_sw_wl(1:dapi_nsw),dapi_sw(i,1:dapi_nsw)%asy,wl_target)

!print*,'isl,ib',isl,ib,'layer',i
!print*,'wl_target',wl_target
!print*,'dapi sw',dapi_sw_wl(1:dapi_nsw)
!print*,'dapi sw tau',dapi_sw(i,1:dapi_nsw)%tau
!print*,'interpolated tau',aerx%tae(i,iac)
!print*,'dapi sw ssa',dapi_sw(i,1:dapi_nsw)%ssa
!print*,'interpolated ssa',aerx%wae(i,iac)
!print*,'dapi sw asy',dapi_sw(i,1:dapi_nsw)%asy
!print*,'interpolated asy',x1

 else if (isl==2) then
  wl_target= 0.5*(lw_misc%BND_UM(1,ib)+lw_misc%BND_UM(2,ib))
  if (wl_target > 50. ) wl_target=60.

  aerx%tae(i,iac)=rinterp2(dapi_nlw,dapi_lw_wl(1:dapi_nlw),dapi_lw(i,1:dapi_nlw)%tau,wl_target)
  aerx%wae(i,iac) = rinterp2(dapi_nlw,dapi_lw_wl(1:dapi_nlw),dapi_lw(i,1:dapi_nlw)%ssa,wl_target)
  x1 = rinterp2(dapi_nlw,dapi_lw_wl(1:dapi_nlw),dapi_lw(i,1:dapi_nlw)%asy,wl_target)

!print*,'isl,ib',isl,ib,'layer',i
!print*,'wl_target',wl_target
!print*,'dapi lw',dapi_lw_wl(1:dapi_nlw)
!print*,'dapi lw tau',dapi_lw(i,1:dapi_nlw)%tau
!print*,'interpolated tau',aerx%tae(i,iac)
!print*,'dapi lw ssa',dapi_lw(i,1:dapi_nlw)%ssa
!print*,'interpolated ssa',aerx%wae(i,iac)
!print*,'dapi lw asy',dapi_lw(i,1:dapi_nlw)%asy
!print*,'interpolated asy',x1

 else
  stop 'invalid isl in dapi_SWLW_B'
 endif


 x2 = x1 * x1
 x3 = x2 * x1
 x4 = x3 * x1
 y1 = 3.0*x1
 y2 = 5.0 * x2
 y3 = 7.0 * x3
 y4 = 9.0 * x4


 aerx%wwae(i,1,iac) = y1
 aerx%wwae(i,2,iac) = y2
 aerx%wwae(i,3,iac) = y3
 aerx%wwae(i,4,iac) = y4

!if (iac==nac) print*,'DIRCT Aer',isl,ib,i,sum(aerx%tae(i,1:nac)),aerx%wae(i,1),aerx%wwae(i,1,1)/3.
!if (iac==nac .and. i == nv) print*,'total sum',sum(aerx%tae(1:nv,1:nac))

enddo LEVELS
enddo AEROSOL_CONSTITUENTS

!print*,'make sure other components are zero',isl,ib
!print*,'aerx%tae(1,:)',aerx%tae(1,:)

end subroutine dapi_SWLW_B
!----------------------------------------------------------------
subroutine init_aer

aerx%tae(:,:)=0.
aerx%wae(:,:)=0.
aerx%wwae(:,:,:)=0.

end subroutine init_aer

END MODULE Aerosol_SWLW_Module
