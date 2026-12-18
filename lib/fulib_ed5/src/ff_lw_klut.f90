MODULE LW_K_LUT_MODULE

 USE FF_INPUT , only: maxlay,nv,nv1,pp,pt,ph,po,pco2,pch4,dz,fi
 USE FLEX_CONFIGURATION_MODULE ,only :lw_misc ,lw_bands ,print_diag

 USE generic_lut,ONLY : LT_TYPE, lut_guts, lut_init , LUT => KLUTS_LW
 USE Pseudo_dimension , only : pseudoi,istate,px
USE GAS_UNITS ,only: o3_xsec_ext,h2o_xsec_ext, h2o_mmr_conc,air_ext2xsec,air_xsec2ext,&
                     air_molecule_xsec2ext,air_ext2molecule_xsec

 IMPLICIT NONE

 logical,save :: klutinit_lw = .false.

 real*4 ,save, pointer ,dimension(:,:,:) :: abco
 real*4 tg(maxlay) ! Gas Optical depth profile

!logical , save :: reinitk  = .false.

CONTAINS
!====================================================================
subroutine get_Lw_gasses_A
implicit none

integer ibx,IGX ,i ,iv
real qbar, density , mmr_to_conc_h2o
integer:: iq,it,ip,ig2

if ( .not. klutinit_lw ) then!-----------Once per execution LW LUT initalization 


 ALLOCATE ( abco(maxlay,lw_bands%maxlwq, lw_misc%nlwbands))

Band_klut: do  ibx = 1,lw_misc%nlwbands
!(-------we convert extinction coeff (m-1) into cross section (cm2) using air molecule conc (cm-3)
do IGX=1,lw_bands%ngq(ibx)
   do iq=1,lw_bands%tpop(1,ibx) !Q
    do it=1,lw_bands%tpop(2,ibx)!T
     do ip=1,lw_bands%tpop(3,ibx) !P  
      do ig2=1,lw_bands%tpop(4,ibx)!g2

           lw_bands%TBL(iq,it,ip,ig2,igx,ibx) = &
             air_ext2molecule_xsec( lw_misc%T_K(it), lw_misc%P_MB(ip), lw_bands%TBL(iq,it,ip,ig2,igx,ibx))
      enddo!g2
     enddo!p
    enddo!T
   enddo!Q
enddo!iGX
!if ( lw_bands%maxlwq > maxlwq) stop ' REDIMENSION Fuinput maxlwq'
!-------we convert extinction coeff (m-1) into cross section (cm2) using air molecule density (cm-3)


!if(print_diag) print*,'LW KLUT initalize:',ibx

if ( lw_bands%table_type(ibx) .eq. 1 ) LUT(ibx)%nv   =  3
if ( lw_bands%table_type(ibx) .GT. 1 ) LUT(ibx)%nv   =  4


 LUT(ibx)%mxn  = MAX(lw_bands%tpop(1,ibx),lw_bands%tpop(2,ibx),lw_bands%tpop(3,ibx),lw_bands%tpop(4,ibx),lw_bands%tpop(5,ibx))

 LUT(ibx)%nrec =  lw_bands%tpop(1,ibx)*lw_bands%tpop(2,ibx)*lw_bands%tpop(3,ibx)*lw_bands%tpop(4,ibx) !!!    Max= nQ*nT*nP*,3!

 LUT(ibx)%initalization_status =.false.

  call lut_init( LUT(ibx) )

  LUT(ibx)%nva(1:LUT(ibx)%nv) = lw_bands%tpop(1:LUT(ibx)%nv, ibx) !  )(/nQ,nT,nP,ng2,nk/)

!print*,'LUT(ibx)%nva(1:LUT(ibx)%nv)',LUT(ibx)%nva(1:LUT(ibx)%nv)
!pause

!print*,'KLUT',ibx,LUT(ibx)%nrec, LUT(ibx)%nva(1:LUT(ibx)%nv)


! Q T P (O3,Co2,Ch4)
! Q T P (O3(tt2),Co2(tt3),Ch4(tt4))

LUT(ibx)%anodes( 1:LUT(ibx)%nva(1) ,1) =  log(lw_misc%H2O_CM1 ) !cm-3 to CM-3
 LUT(ibx)%anodes(1:LUT(ibx)%nva(2) ,2) =  log(lw_misc%T_K(1:LUT(ibx)%nva(2))) ! Temp
 LUT(ibx)%anodes(1:LUT(ibx)%nva(3) ,3) =  log(lw_misc%P_MB(1:LUT(ibx)%nva(3))) !  Pressure


!print*,LUT(ibx)%anodes(1:LUT(ibx)%nva(1)  ,1)
!print*,LUT(ibx)%anodes(1:LUT(ibx)%nva(2)  ,2)
!print*,LUT(ibx)%anodes(1:LUT(ibx)%nva(3)  ,3)

 if ( lw_bands%table_type(ibx) .eq. 2 )LUT(ibx)%anodes(1:LUT(ibx)%nva(4) ,4) = (/-100,0,100/) !O3 vary w/pressure
 if ( lw_bands%table_type(ibx) .eq. 3 )LUT(ibx)%anodes(1:LUT(ibx)%nva(4) ,4) = log(lw_misc%co2_ppmv) !CO2 constant
 if ( lw_bands%table_type(ibx) .eq. 4 )LUT(ibx)%anodes(1:LUT(ibx)%nva(4) ,4) = (/-1,0,1/) !Ch4 vary w/pressure


! if(print_diag) print'(a12,I2,A5,10I4)','LWBand/K:',ibx,'Dim:',LUT(ibx)%nva

  do iv=1,LUT(ibx)%nv
!  if(print_diag) print'(i3,20G10.3)',iv, LUT(ibx)%anodes(1:LUT(ibx)%nva(iv) ,iv)
!  if(print_diag) print'(i3,100G10.3)',iv, LUT(ibx)%anodes(1:LUT(ibx)%nva(iv) ,iv) !for larger dimension of Q (08/28/2024)(By SHam)
 enddo

!stop 'klut b'


 enddo Band_klut

klutinit_lw = .true.
! stop ' klutinit'
endif ! Complete once per execution Iniatalization === === === === === === === == == == == == == == == == == == == ==

! The following is run each time an atmosphere is changed



 abco =0.0

 BANDINIT  : do ibx=1,lw_misc%nlwbands
! print*,'lw ibx',ibx,lw_misc%nlwbands,lw_bands%ngq(:)
!if(print_diag)  print*,'Look-Up LW Gas Absorption profiles for nLwbands',lw_misc%nlwbands,ibx
  KINIT    : do IGX=1,lw_bands%ngq(ibx)



!Full Table
LUT(ibx)%itable = &
reshape(lw_bands%tbl(1:lw_bands%tpop(1,ibx),&
1:lw_bands%tpop(2,ibx),&
1:lw_bands%tpop(3,ibx),&
1:lw_bands%tpop(4,ibx), IGX,ibx), (/LUT(ibx)%nrec/) ) ! Fill LUT Table for Band and K



LUT(ibx)%itable = log(LUT(ibx)%itable) ! Natural Log Interpolation ****






!if(print_diag) print*,'LW tblrec',ibx,LUT(ibx)%nrec ,lw_bands%tpop(1:5,ibx) ,lw_bands%table_type(ibx)

   LEVEL   : do i=1,nv1

   qbar = ph(i)
!--termporarily removed by SHam since Q min is much lower in Hogan's new
!database 
!  if (qbar < 1E-08) qbar=1E-08
!--termporarily removed by SHam since Q min is much lower in Hogan's new

   density         =  0.1 * pp(i) /( pt(i) * 287.8 * (1.0+0.61*ph(i)) ) ! g/cm^3 Seiji Moist air density (20190510)
   mmr_to_conc_h2o =  (density * 6.02214E+23  ) / 18.0         !!! g/g --> #/cm^3

!print*,'method1 mmr_to_conc_h2o=',mmr_to_conc_h2o,'qbar',qbar
!print*,'method2 ',h2o_mmr_conc(pt(i),pp(i))


    LUT(ibx)%val(1) =  log(qbar * h2o_mmr_conc(pt(i),pp(i)) )
    LUT(ibx)%val(2) =  log(pt(i))
    LUT(ibx)%val(3) =  log(pp(i))

!Variable second gas ( 1:only h20(null) / 2:Ozone /3:CO2  /  4 Ch4/

!print*,'val(1:3)',LUT(ibx)%val(1:3)

     if (lw_bands%table_type(ibx) == 3  )LUT(ibx)%val(4)  =  log(pco2(i)) ! !Co2 from fi%co2

!    if (lw_bands%table_type(ibx) == 3  ) then 
!      print*,'table type 3, co2'
!      print*,'anodes',LUT(ibx)%anodes(1:LUT(ibx)%nva(4) ,4)
!      print*,'val(4)',LUT(ibx)%val(4)
!    endif


     if (lw_bands%table_type(ibx) == 4  )then !METHANE CH4
      LUT(ibx)%val(4) = pseudoi( LUT(ibx)%nva(3),LUT(ibx)%nva(4),&
                                 lw_misc%P_MB ,lw_misc%CH4_ppmv, &
                                 LUT(ibx)%anodes( 1:LUT(ibx)%nva(4) ,4) ,pp(i) ,pch4(i) )

!     print*,'LUT(ibx)%nva(3),LUT(ibx)%nva(4)',LUT(ibx)%nva(3),LUT(ibx)%nva(4)
!     print*,' lw_misc%P_MB'
!     print*, lw_misc%P_MB
!     print*,'lw_misc%CH4_ppmv'
!     print*,lw_misc%CH4_ppmv(:,1)
!     print*,lw_misc%CH4_ppmv(:,2)
!     print*,lw_misc%CH4_ppmv(:,3)
!     print*,'LUT(ibx)%anodes( 1:LUT(ibx)%nva(4) ,4)',LUT(ibx)%anodes( 1:LUT(ibx)%nva(4) ,4)
!     print*,'pp(i),pch4(i)',pp(i) ,pch4(i)
!     print*,'index =',LUT(ibx)%val(4)
!     pause
     endif !CH4

!    if (lw_bands%table_type(ibx) == 4  ) then 
!      print*,'table type 4, ch4'
!      print*,'lw_misc%P_MB',lw_misc%P_MB
!      print*,'lw_misc%CH4_ppmv',lw_misc%CH4_ppmv
!      print*,'pch4(i) ',pch4(i) 
!      print*,'anodes',LUT(ibx)%anodes(1:LUT(ibx)%nva(4) ,4)
!      print*,'val(4)',LUT(ibx)%val(4)
!    endif


     if (lw_bands%table_type(ibx) == 2  ) then !OZONE
     LUT(ibx)%val(4) = pseudoi(LUT(ibx)%nva(3),LUT(ibx)%nva(4),& 
                               lw_misc%P_MB ,lw_misc%o3_ppmv, &
     LUT(ibx)%anodes( 1:LUT(ibx)%nva(4) ,4) ,pp(i) ,po(i)/ (47.9982 /( 28.9644*1.0E+6)) ) !mmr(g/g) tp ppmv
     endif !OZONE

!    if (lw_bands%table_type(ibx) == 2  ) then
!      print*,'table type 2, o3'
!      print*,'lw_misc%P_MB',lw_misc%P_MB
!      print*,'lw_misc%o3_ppmv',lw_misc%o3_ppmv
!      print*,'po(i)/ (47.9982 /( 28.9644*1.0E+6))',po(i)/ (47.9982 /( 28.9644*1.0E+6))
!      print*,'pp(i),po(i)',pp(i),po(i)
!      print*,'anodes',LUT(ibx)%anodes(1:LUT(ibx)%nva(4) ,4)
!      print*,LUT(ibx)%val(4)
!      print*,'val(4)',LUT(ibx)%val(4)
!    endif


       call lut_guts( LUT(ibx) )


!      print*,ibx,LUT(ibx)%val,LUT(ibx)%result

       ABCO(i,IGX,ibx) =exp( LUT(ibx)%result ) ! ln abco h2o[cm2]
!      ABCO(i,IGX,ibx) =air_xsec2ext(pt(i),pp(i),LUT(IBX)%result)
!      ABCO(i,IGX,ibx) =air_molecule_xsec2ext(pt(i),pp(i),LUT(IBX)%result)

! if (ibx.eq.1) then 
!print*,'i=',i
!print*,'qbar,mmr_to_conc_h2o',qbar * mmr_to_conc_h2o,log(qbar * mmr_to_conc_h2o)
!print*,'log(lw_misc%H2O_CM1 )=',log(lw_misc%H2O_CM1 )
!print*,'lw_misc%H2O_CM1',lw_misc%H2O_CM1
!print*,'LUT(ibx)%val(1:4)',LUT(ibx)%val(1:4)
!print*,'anodes 1',LUT(ibx)%anodes(1:LUT(ibx)%nva(1),1)
!print*,'anodes 2',LUT(ibx)%anodes(1:LUT(ibx)%nva(2),2)
!print*,'anodes 3',LUT(ibx)%anodes(1:LUT(ibx)%nva(3),3)
!print*,'anodes 4',LUT(ibx)%anodes(1:LUT(ibx)%nva(4),4)
!print*,'LUT(ibx)%result',LUT(ibx)%result
!print*,'ABCO(i,IGX,ibx)',i,igx,ibx,ABCO(i,IGX,ibx)
!endif

! Correct for limited range of Q number concentration ( 20200228)
!   if (ibx .ge. 12 .or. ibx .eq. 3 .or. ibx .eq. 4 .or. ibx .eq. 5 .or. ibx .eq. 6) &
!   ABCO(i,IGX,ibx)=stratq(qbar*mmr_to_conc_h2o,&
!                          ABCO(i,IGX,ibx),minval(lw_misc%H2O_CM1) )


   enddo LEVEL

  enddo KINIT

 enddo BANDINIT

 if(print_diag)  print*,'Look-Up LW Gas Absorption profiles Complete'

!  stop ' klutinit plus'
end subroutine get_Lw_gasses_A

!====================================================================
!Crude adjustment of LW H2O bands for Stratopheric H2O number concentrations < 1.5E+13
!real function stratq(q1,e1)

!-----
! Modified by SHam (08/29/2024)
!-----
! Note that Q vlaues for Fred's last version (Early Ed5 from Lusheng)
! actually includes Q values smaller than 1.5E+13.
! For example, Q values starts at 1.5E+12.
! Therefore, when the Q value between 1.5E+12 and 1.5E+13,
! a proper e1 can be retrieved from a k table.

! Even though e1 is properly calculated, since qmin was set as 1.5E+13,
! e1 would be reduced by the ratio of q1/qmin, resulting too small qstraq.
! The small ABCO seems to produce NaN flux value.

! To avoid excessive reducing, qmin is assigned as the actual minimum value
! of lw_misc%H2O_CM1.
!-----


 real function stratq(q1,e1,qmin)
!real,parameter::  qmin = 1.5E+13 !removed by SHam (08/28/2024)
real::qmin
real :: q1,e1
stratq = e1
if ( q1 .ge. qmin ) return
stratq =  (q1/qmin) * e1
return
end function stratq

!====================================================================
subroutine get_Lw_gasses_B(ib,ig,skhk1)
implicit none

integer ,intent(IN):: ib,ig
real  , intent(OUT):: skhk1
integer i
real:: dp, gravity, N0,Mair

gravity=9.8 !ms-2
N0=6.02214076E+23 ! Avagodro' # per mole
Mair=28.9 !g mol-1


if ( ig .gt. lw_bands%maxlwq )  stop 'Redimension lwbands%maxlwq LW'



skhk1 = lw_bands%wgts(ig,ib)
!if(print_diag) print'(40es9.1)',abco(1:nv,ig,ib)

if ( lw_bands%table_type(ib) < 1 .or. lw_bands%table_type(ib) > 4 ) STOP 'bad table'

tg=0.0

LAYER1 : do i=1,nv
!tg(i)=(abco(i,ig,ib)+abco(i+1,ig,ib))*0.5 * dz(i)*1000.  ! TAU PROFILE :: abscoef[meter-1] * dz(km) * 1000meter/Km
!print*,'inside get_Lw_gasses_B',ib,ig,skhk1,'hgt i=',i,tg(i),abco(i,ig,ib),abco(i+1,ig,ib)
 dp = pp(i+1)-pp(i)
 tg(i) =  (abco(i,ig,ib)+abco(i+1,ig,ib))*0.5* 1./Mair*N0*dp/gravity*10.
 ![cm2] [g-1 mol] [Mol-1] [hPa] [ m-1 s2]
 ![cm2] [g-1 mol] [Mol-1] [100 N m-2] [ m-1 s2] ; 1 N = 1 kg ms-2
 ! [cm2] [g-1 mol] [Mol-1] [100 kg ms-2 m-2] [ m-1 s2]
 ![cm2] [g-1] [100 1e+3 g ms-2 m-2] [ m-1 s2]
 !1e+5 [1e-4] [] [] = 10 

enddo LAYER1

end subroutine get_Lw_gasses_B
!====================================================================

END MODULE LW_K_LUT_MODULE
