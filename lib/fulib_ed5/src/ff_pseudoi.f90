MODULE Pseudo_dimension
 USE CLOUDS_MODULE, only: rinterp2
 implicit none
 integer istate
 real px
contains
!================================================================================
real function pseudoi(np,nc,pp,cc,cnodes,p1,c1)
implicit none
integer,intent(IN):: np,nc
real,dimension(np,nc),intent(IN):: cc
real,dimension(np) :: pp
real,dimension(nc) :: cnodes 
real,dimension(nc) :: cx,cx_fine
real,intent(IN) :: p1,c1
integer ip,ic
real:: p_tmp

!(04/17/2023)
!In the earlier version, p1 was updated if p1 is out of range of pp.
! HOwever, this can result to increase p1 a lot if p1 << pp(1) 
! When p1 was updated, it also resulted in the optical depth calculation.
! Therefore, p_tmp is newly introduced and saved the updated value there.

p_tmp=p1

!print*,pp(:)
!print*,cc(:)

if ( p_tmp < pp(1) )  p_tmp = pp(1)
if ( p_tmp > pp(np) ) p_tmp = pp(np)
!print*,'org p',p1,'truncated p',p_tmp
!print*,'target o3',c1
!print*,'cnodes',cnodes
px=p_tmp

do ip=1,np-1 
if( p_tmp >= pp(ip) .and. p_tmp < pp(ip+1) ) exit
enddo
if ( ip > np-1) ip=ip-1 

!print*,'ip',ip,'p_tmp',p_tmp

if ( ip .lt. 0      ) ip=0
if ( ip .gt. np-1   ) ip=np-1


!print*,'truncted ip',ip,'p_tmp',p_tmp,'pp(ip:ip+1)',pp(ip:ip+1)

!print*,'pp(ip:ip+1',pp(ip:ip+1)  
!print*,'cc(ip,:)',cc(ip,:)
!print*,'cc(ip+1,:)',cc(ip+1,:)
!print*,alog(pp(ip:ip+1)),'interp p',alog(p_tmp)

do ic=1,nc
!cx_fine(ic) = exp(interpol(2,  alog(cc(ip:ip+1,ic)),  alog(pp(ip:ip+1)),alog(p_tmp)))
 cx_fine(ic) = exp(rinterp2(2,  alog(pp(ip:ip+1)), alog(cc(ip:ip+1,ic)),  alog(p_tmp)))
! print*,ic ,cx_fine(ic)
enddo

!pseudoi = interpol(nc, cnodes ,cx_fine ,c1)
!pseudoi = interpol(nc, cnodes ,log(cx_fine) ,log(c1))
 pseudoi = rinterp2(nc, log(cx_fine),cnodes ,log(c1))

!print*,'nc',nc,'cnodes',cnodes
!print*,'cx_fine',cx_fine
!print*,'c1=',c1
!print*,'pseudo=',pseudoi

return
end function pseudoi
!=================================================================================
real function interpol(nn,yyy,xxx,x1)
implicit none
integer :: nn
real ,dimension(nn) :: yyy ,xxx
real :: x1,y1
integer :: i

!print*,'interpol===='
!print*,'nn',nn
!print*,'yyy',yyy
!print*,'xxx',xxx
!print*,'x1=',x1
!print*,'interpol===='

if ( x1 <= xxx( 1) ) then
 istate = -1
 interpol = yyy(1)
!print*,'x1 <= xxx( 1)',x1,xxx(1),interpol
 return
elseif ( x1 >= xxx(nn) ) then
 istate =1
 interpol = yyy(nn)
!print*,'x1 >= xxx( nn)',x1,xxx(nn),interpol
 return
else


y1 = 0.0
Internal: do i=1,nn-1

  if ( x1 >= xxx(i) .and. x1 < xxx(i+1) ) then
    y1 = yyy(i)   + (x1-xxx(i)) / (xxx(i+1)-xxx(i))    * (yyy(i+1)-yyy(i))
 !   print*,i ,x1 ,xxx(i:i+1) ,yyy(1:i+1),y1
    istate =0
    exit
  endif

 enddo Internal
endif

interpol=y1
return
end function interpol
End MODULE Pseudo_dimension
