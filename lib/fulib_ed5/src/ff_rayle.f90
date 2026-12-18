
Module FF_RAYLEIGH
!  *************************************************************
!  ri is the coefficient in Eq.(4.8) of Fu (1991) to compute the 
!  optical depth due to Rayleigh scattering in the solar bands.
!  *************************************************************
USE FF_INPUT ,only: nv,pp ,maxlay

use FLEX_CONFIGURATION_MODULE, only: lw_bands,sw_bands
implicit none

real ,dimension(maxlay)   :: trp ,tr,wr
real ,dimension(maxlay,4) :: wwr

Contains
!=======================================================================
      subroutine rayle_B( isl, ib )
!  ****************************************************************
!  tr, wr, and wwr are the optical depth, single scattering albedo,
!  and expansion coefficients of the phase function ( 1, 2, 3, and
!  4 ) due to the Rayleigh scattering for a given layer.
!  ****************************************************************
implicit none
integer,intent(IN) :: isl,ib

if ( ISL == 1) then ! Shortwave
 tr(1:nv) = trp(1:nv) * sw_bands%rayleigh(ib)
elseif( ISL == 2) then! Longwave
 tr(1:nv) = trp(1:nv) * lw_bands%rayleigh(ib)
else
stop 'ISL NE 1 or 2'
endif

wr(1:nv)      = 1.0
wwr(1:nv,1)   = 0.0
wwr(1:nv,2)   = 0.5
wwr(1:nv,3:4) = 0.0



return
end   subroutine rayle_B
!=======================================================================
subroutine rayle_A
!  *******************************************************************
!  trp is P(mb)/T(K)*DZ(m) and the constant 14.6337=R(287)/g(9.806)/2.
!  *******************************************************************
implicit none
integer i

!trp(1:nv) = 14.6337 * ( pp(1:nv) + pp(2:nv+1) ) * alog( pp(2:nv+1) / pp(1:nv) )
!trp(1:nv) = 14.6337/2. * ( pp(2:nv+1) - pp(1:nv) ) 

do i=1,nv
!if (pp(i) < 0.1 ) then 
  trp(i) = 14.6337*2. * ( pp(i+1) - pp(i) ) 
!else 
! trp(i)=14.6337 * ( pp(i) + pp(i+1) ) * alog( pp(i+1) / pp(i) )
!endif
!print*,'i,trp(i)=',i,trp(i),pp(i),pp(i+1)
enddo

!pause


return
end subroutine rayle_A

END Module FF_RAYLEIGH
