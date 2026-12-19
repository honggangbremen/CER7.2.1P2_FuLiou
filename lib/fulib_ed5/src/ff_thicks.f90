!============================================================================
! HG-20261218 add ed5
subroutine ed5_thicks
! **********************************************
! dz is the thickness of a layer in units of km.
! **********************************************
USE FF_INPUT ,only : fi, nv,pp,pt,ph,dz

implicit none
integer i
real rho1,rho2,rho_ave !g m-3
real R_star, gravity,Mair

R_star=8.3143!Jmol-1K-1
gravity =9.81 !ms-2
Mair=28.996!gmol-1


do  i = 1, nv
 rho1=100.*pp(i)/R_star/pt(i)*Mair
            ![Pa] (J-1 mol K) [K-1] [g mol-1]
            ![Pa] (J-1  )  [g]
            ![kg m-1s-2 ] [kg-1 m-2s2] [g]
            ![ m-1 ] [ m-2] [g]
            ![ gm-3]
 rho2=100.*pp(i+1)/R_star/pt(i+1)*Mair
 rho_ave=(rho1+rho2)*0.5

 dz(i)=100.*(pp(i+1)-pp(i))/(gravity*rho_ave)
      !     ;[Pa ] [m-1 s2] [g-1 m3]
     ![Pa ] [m-1 s2] [g-1 m3]
     ![N m-2][m-1 s2] [g-1 m3]
     ![kg m s-2  m-2][m-1 s2] [g-1 m3]
     ![kg m   ] ] [g-1 ]
     ![1e+3  m   
     ! km

!print*,i,pp(i),pp(i+1),dz(i)

enddo

!pause

fi%zz(nv+1) = fi%hsfc
do i = nv,1,-1
fi%zz(i) = fi%zz(i+1)+ dz(i)*1000. !! fi%zz in [Meters]
enddo

fi%dz = dz


!print'(A10,40f4.1)','THICKS',dz(1:nv)
return
end
