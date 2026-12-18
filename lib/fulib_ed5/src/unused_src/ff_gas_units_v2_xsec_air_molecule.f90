MODULE GAS_UNITS
implicit none
real ,parameter :: N0    = 6.02214076E+23 ! Avagodro' # per mole 
real ,parameter :: MwH2O = 18.016 !g/mole
real ,parameter :: MwO3  = 47.998 !g/mole
real ,parameter :: Rd    = 287.058 ! J/(kg·K)
real, parameter :: R_star= 8.3143 !J/mol/K


CONTAINS
!------------------------------------------------
real function den_dry_gcm3(T,P)
! air mass per volume [g cm-3]
!P[hPa],T[K]
real ,intent(IN):: T,P

 den_dry_gcm3 = 0.1 * P  / ( T * Rd ) !density gcm-3
!                  hPa  K-1 J-1 kg K
!                  hPa  K-1 kg-1 m-2 s2 kg K (1J=1kg ms-2 m)
!                  100 kg ms-2 m-2  K-1 kg-1 m-2 s2 kg K 
!                  100  m-3   kg 
!                  100  1e-6 cm-3   1e+3 g 
!                  0.1  g cm-3   

end function den_dry_gcm3
!------------------------------------------------
real function air_conc_cm3(T,P) ![cm-3]
!P[hPa],T[K]
real ,intent(IN):: T,P

 air_conc_cm3 =  P  / ( T * R_star ) * N0 * 1e-4
              ! hPa     K-1 J-1 mol K  mol-1  (1J=1kg m2 s-2)
              ! 100 Nm-2     K-1 kg-1 m-2 s2 mol K  mol-1    (1N = kg ms-2)
              ! 100 kg ms-2  m-2     K-1 kg-1 m-2 s2 mol K  mol-1   
              ! 100  m-3  
              ! 100*1e-6  cm-3  
              ! 1e-4  cm-3  


end function air_conc_cm3
!------------------------------------------------
real function den_moist_gcm3(T,P,Q)
!P[hPa],T[K], Q[g/g]
real ,intent(IN):: T,P,Q
real ::Tv

Tv= T* (1.0 +0.61* Q )

 den_moist_gcm3 = 0.1 * P  / ( Tv * Rd ) !density gcm-3

end function den_moist_gcm3
!===========================================================
real function o3_mmr_conc(T,P)
! a scaling factor to the mass mixing ratio[g/g]
! to get a concentration of O3 molecule

real ,intent(IN):: T,P
o3_mmr_conc = den_dry_gcm3(T,P)*N0/MwO3 ![# cm-3]

end  function o3_mmr_conc
!------------------------------------------------
real function o3_ext_xsec(T,P,o3_mmr,o3_ext)
!Convert ozone extinction(m-1) to cross-section(cm2)
real ,intent(IN):: T,P,o3_mmr,o3_ext
 
o3_ext_xsec = o3_ext / ( o3_mmr*o3_mmr_conc(T,P) *100.)

end function o3_ext_xsec
!------------------------------------------------
real function o3_xsec_ext(T,P,o3_mmr,o3_xsec)
!Convert ozone  cross-section(cm2) to extinction(m-1) 
real ,intent(IN):: T,P,o3_mmr,o3_xsec

o3_xsec_ext = o3_xsec * ( o3_mmr*o3_mmr_conc(T,P) *100.)

end function o3_xsec_ext
!============================================================
real function h2o_mmr_conc(T,P)
real ,intent(IN):: T,P

h2o_mmr_conc = den_dry_gcm3(T,P)*N0/MwH2O

end  function h2o_mmr_conc
!------------------------------------------------
real function h2o_ext_xsec(T,P,h2o_mmr,h2o_ext)
!Convert water vapor extinction(m-1) to cross-section(cm2)
real ,intent(IN):: T,P,h2o_mmr,h2o_ext
 
h2o_ext_xsec = h2o_ext / ( h2o_mmr*h2o_mmr_conc(T,P) *100.)

end function h2o_ext_xsec
!------------------------------------------------
real function h2o_xsec_ext(T,P,h2o_mmr,h2o_xsec)
!Convert water vapor  cross-section(cm2) to extinction(m-1) 
real ,intent(IN):: T,P,h2o_mmr,h2o_xsec
real ::h2o_conc

h2o_conc = h2o_mmr*h2o_mmr_conc(T,P)

!if ( h2o_conc < 1.5E+13) h2o_conc = 1.5E+13 !!!!$$$$$
!if ( h2o_conc < 1.0E+13) h2o_conc = 1.0E+13 !!!!$$$$$
!print*,'MinH2o_conc', P,T,h2o_mmr,h2o_conc

h2o_xsec_ext = h2o_xsec * ( h2o_conc *100.) !per M?

end function h2o_xsec_ext

!------------------------------------------------
real function air_xsec2ext(T,P,air_xsec)
! cross-section (cm2/g) to extinction (m-1)
real ,intent(IN):: T,P,air_xsec
real ::air_conc

air_conc = den_dry_gcm3(T,P)  !g cm-3

air_xsec2ext = air_xsec * ( air_conc *100.) !per M?
             !  cm2 g-1  * g cm-3 
             !  cm-1 
             !  100 m-1 

end function air_xsec2ext
!------------------------------------------------
real function air_ext2xsec(T,P,air_ext)
! extinction (m-1) to cross-section (cm2 g-1)
real ,intent(IN):: T,P,air_ext
real ::air_conc

air_conc = den_dry_gcm3(T,P) ! g cm-3

air_ext2xsec = air_ext / (air_conc * 100.)
             ! m-1         g-1 cm3
             ! m-1         g-1 cm3
             ! 100 cm-1  g-1 cm3
             ! 100 cm2  g-1 

end function air_ext2xsec
!------------------------------------------------
real function air_molecule_xsec2ext(T,P,air_xsec)
! cross-section (cm2) to extinction (m-1)
real ,intent(IN):: T,P,air_xsec
real ::air_conc

air_conc = air_conc_cm3(T,P)  !cm-3

air_molecule_xsec2ext = air_xsec * ( air_conc *100.) !per M?
             !  cm2  * cm-3 
             !  cm-1 
             !  100 m-1 

end function air_molecule_xsec2ext
!------------------------------------------------
real function air_ext2molecule_xsec(T,P,air_ext)
! extinction (m-1) to cross-section (cm2 )
real ,intent(IN):: T,P,air_ext
real ::air_conc

air_conc = air_conc_cm3(T,P) ! cm-3

air_ext2molecule_xsec = air_ext / (air_conc * 100.)
             ! m-1          cm3
             ! m-1          cm3
             ! 100 cm-1  cm3
             ! 100 cm2  

end function air_ext2molecule_xsec


END MODULE GAS_UNITS
!============================================================
!============================================================
subroutine tkunits
USE GAS_UNITS
real pres(17),temp(11), h2o(13),o3p0(3*17),o3p1(3,17)


pres = (/0.01,0.10,1.00,10.60,16.80,26.60,42.20,66.90,106.00,168.00,264.00,332.00,418.00,526.00,662.00,834.00,1050.00/)
temp = (/120.0,140.0,160.0,180.0,200.0,220.0,240.0,260.0,280.0,300.0,320.0/)
h2o = (/1.50E+19,4.70E+18,1.50E+18,4.70E+17,1.50E+17,4.70E+16,1.50E+16,4.70E+15,1.50E+15,4.70E+14,1.50E+14,4.70E+13,1.50E+13/)
o3p0= (/&
4.3970E+08,6.8471E+08,9.5365E+08,&
4.3970E+09,6.8471E+09,9.5365E+09,&
8.6710E+10,1.7748E+11,2.6857E+11,&
1.9694E+12,4.6280E+12,6.3242E+12,&
2.8388E+12,6.3906E+12,8.2632E+12,&
2.7805E+12,7.6413E+12,9.6418E+12,&
2.0321E+12,7.5355E+12,1.0887E+13,&
7.2097E+11,5.7781E+12,1.1541E+13,&
2.8383E+11,3.6551E+12,1.0748E+13,&
4.5099E+11,2.5960E+12,9.1118E+12,&
5.2883E+11,1.7587E+12,6.0019E+12,&
6.3454E+11,1.3638E+12,4.0708E+12,&
7.5682E+11,1.4193E+12,3.2242E+12,&
8.6860E+11,1.4587E+12,2.1477E+12,&
8.5013E+11,1.6299E+12,2.4217E+12,&
7.8411E+11,1.5966E+12,2.6510E+12,&
7.0980E+11,1.4964E+12,2.9279E+12/)

o3p1= reshape(o3p0,(/3,17/) )
do ip=1,17 
!print*,o3p1(:,ip)
enddo

do it=1,11
T = temp(it)

do ip=1,17 
P=pres(ip)

den0 =den_dry_gcm3(T,P)
den1 =den_moist_gcm3(T,P,Q)
!print'(2i6,2f9.2,es12.4,2x,3es12.2)',ip,it,P,T, den0 , o3p1(:,ip) / o3_mmr_conc(T,P) 
!print'(2i6,2f9.2,es12.4,2x,13f12.2)',ip,it,P,T, den0 , 1000*h2o(13:1:-1) / h2o_mmr_conc(T,P) 
enddo
print*,' '
enddo

End subroutine tkunits
!=============================================
!call tkunits ;end


