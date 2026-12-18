MODULE SW_K_LUT_MODULE
USE FF_INPUT , only: maxlay,nv,nv1,pp,pt,ph,po,dz,pco2
USE flex_configuration_module ,only : sw_misc,sw_bands,print_diag
USE generic_lut,ONLY : LT_TYPE, lut_guts, lut_init , LUT => KLUTS_SW
USE Pseudo_dimension , only : pseudoi,istate,px
USE GAS_UNITS ,only: o3_xsec_ext,h2o_xsec_ext, h2o_mmr_conc,air_ext2xsec,air_xsec2ext,&
                     air_molecule_xsec2ext,air_ext2molecule_xsec
IMPLICIT NONE

logical,save :: klutinit = .false.


real*4 ,save, pointer ,dimension(:,:,:) :: abco
real*4 tg(maxlay) ! Gas Optical depth profile

!logical , save :: reinitk  = .false.
CONTAINS
!===================================================
        integer function ff_bot(x,nn,x1)
        integer::nn,i
        real ::x(nn),x1
        integer::i1
     
     
        ff_bot=1

        !SH Note: If NN==1, the following loop does not run, and ff_bot=1

         DO I =1,NN-1
          IF ( x1 >= X(i)  .and. x1 < X(i+1) ) then
          ! print*,i,x(i)
           i1=i
         
           ff_bot=i1
           exit
          endif
           if (i == nn-1) print*,'error ff_bottop'
           if (i == nn-1) then  ! it occurs if x1<x(1) or x1=>x(nn)
     !         print*,nn,x
     !         print*,x1
!              stop 'ff_bot=nn-1' !by SH! it may occur if x1 => x(nn)
           endif
         enddo
   
        end function ff_bot
!=====================================================
!====================================================================
!====================================================================
subroutine get_sw_gasses_A
implicit none

integer ibx,igx ,i ,iv
real qbar 
integer iqx1,iqx2,iq2,nqq,nqpass
real qxx
real x1,x2,y1,y2
integer ibx_test
integer:: iq,it,ip,io3,ico2

!ibx_test=21
!print*,'sw klutinit=',klutinit

if ( .not. klutinit ) then!-----------Once per execution

!!if ( sw_bands%maxswq > maxswq) stop ' REDIMENSION Fuinput maxswq'

 ALLOCATE ( abco(maxlay,sw_bands%maxswq,sw_misc%nswbands))

!print*,'SH sw_misc%nswbands=',sw_misc%nswbands
 Band_klut: do  ibx = 1,sw_misc%nswbands
!Band_klut: do  ibx = ibx_test,ibx_test

!print*,'SH sw_bands%table_type(ibx)=',sw_bands%table_type(ibx)

 
!(-------we convert extinction coeff (m-1) into cross section (cm2) using air molecule conc (cm-3)
 do igx=1,sw_bands%ngq(ibx)
   do iq=1,sw_bands%tpop(1,ibx) !Q
    do it=1,sw_bands%tpop(2,ibx)!T
     do ip=1,sw_bands%tpop(3,ibx) !P  
      do io3=1,sw_bands%tpop(4,ibx)!O3
        do ico2=1,sw_bands%tpop(5,ibx)!CO2

         !print*,'iq,it,ip,io3,ico2',iq,it,ip,io3,ico2
         !print*,'T=',sw_misc%T_K(it)
         !print*,'P=',sw_misc%P_MB(ip)

          !-- For table taype 11, the table value is provided 
          !as a cross-section using O3 conc. 
          ! To have more consistency with other table types, 
          !we convert this into extinction (m-1)
           IF (sw_bands%table_type(IBX) == 11) then ! we transfer into ext
            sw_bands%TBL(iq,it,ip,io3,ico2,IGX,ibx) = &        
             o3_xsec_ext( sw_misc%T_K(it), sw_misc%P_MB(ip), sw_misc%o3_mmr(ip,io3), sw_bands%TBL(iq,it,ip,io3,ico2,IGX,ibx))
           Endif!itype=11; transfer to ext
          
          !-we convert extinction coeff (m-1) into 
          !cross section (cm2) using air molecule conc (cm-3)
           sw_bands%TBL(iq,it,ip,io3,ico2,IGX,ibx) = &
             air_ext2molecule_xsec( sw_misc%T_K(it), sw_misc%P_MB(ip), sw_bands%TBL(iq,it,ip,io3,ico2,IGX,ibx))

        enddo!co2
      enddo!o3
     enddo!p
    enddo!T
   enddo!Q
 Enddo!igx
!(-------we convert extinction coeff (m-1) into cross section (cm2) using air molecule conc (cm-3)


 if ( sw_bands%table_type(ibx) < 11 .or. sw_bands%table_type(ibx) > 14 ) then 
! print* ,'sw_bands%table_type',ibx,sw_bands%table_type(ibx)
  STOP 'bad table type Get_sw_gasses_A'
 endif

 LUT(IBX)%nv   = 5
 LUT(IBX)%mxn  =  sw_misc%nswbands
 LUT(IBX)%nrec =  sw_bands%tpop(1,ibx)*sw_bands%tpop(2,ibx)*sw_bands%tpop(3,ibx)*sw_bands%tpop(4,ibx)*sw_bands%tpop(5,ibx) 
   !Max= nQ*nT*nP*ng2

!print*,'SH tpop',sw_bands%tpop(1:5,ibx)

!print*,'NRECset',ibx,sw_bands%tpop(1:5,ibx),LUT(IBX)%nrec
 call lut_init( LUT(IBX) ) !SH Note: initialize ichoose,itop,ibase parameter with nv=5, but not touching nva,nrec

 LUT(IBX)%nva(1:LUT(IBX)%nv) = sw_bands%tpop(1:LUT(IBX)%nv, ibx) !  )(/nQ, nT,nP /)


!print*,'SH lut%nv',LUT(IBX)%nva(1:5)
!print*,'SH lut%mxn',LUT(IBX)%mxn
!print*,'SH lut%nrec',LUT(IBX)%nrec
 


 if ( sw_bands%table_type(ibx) .eq. 11 ) LUT(IBX)%anodes( 1:LUT(IBX)%nva(1) ,1) = 1.0
 if ( sw_bands%table_type(ibx) .ne. 11 ) LUT(IBX)%anodes( 1:LUT(IBX)%nva(1) ,1) =  log(sw_misc%H2O_CM1 ) !cm-3 

!print*,'SH lut%anodes(*,1) Q',LUT(IBX)%anodes( 1:LUT(IBX)%nva(1) ,1)

  LUT(IBX)%anodes(1:LUT(IBX)%nva(2) ,2) =  log(sw_misc%T_K)

!print*,'SH lut%anodes(*,2) T',LUT(IBX)%anodes( 1:LUT(IBX)%nva(2) ,2)

  LUT(IBX)%anodes(1:LUT(IBX)%nva(3) ,3) =  log(sw_misc%P_MB)

!print*,'SH lut%anodes(*,3) P',LUT(IBX)%anodes( 1:LUT(IBX)%nva(3) ,3)

   LUT(IBX)%anodes(LUT(IBX)%nva(4) ,4) = 1.0 
    if ( sw_bands%table_type(ibx) .eq. 11 .or. sw_bands%table_type(ibx) .eq.13 )&
    LUT(IBX)%anodes( 1:LUT(IBX)%nva(4) ,4) = (/1,2,3/) ! dummy O3

!print*,'SH lut%anodes(*,4) O3',LUT(IBX)%anodes( 1:LUT(IBX)%nva(4) ,4)

   LUT(IBX)%anodes(LUT(IBX)%nva(5) ,5) = 10.
   if ( sw_bands%table_type(ibx) .eq.14) LUT(IBX)%anodes( 1:LUT(IBX)%nva(5) ,5) = log(sw_misc%co2_ppmv(1,1:3))

!print'(13es9.2)',klut%itable(1:13)
!print'(11f5.2)',sw_bands%wgts

 if(print_diag) then
! print*,'ibx',ibx
!  do iv=1,LUT(IBX)%nv
!   print'(i3,100f8.2)',iv, LUT(IBX)%anodes(1:LUT(IBX)%nva(iv) ,iv)
!  enddo
 endif

 enddo Band_klut
 klutinit = .true.
! stop ' SW klutinit'

endif !-----------------------------------------------------




! if(print_diag)  print*,'initalize klut nswbands',sw_misc%nswbands

 abco =0.0

!print*,'SH ngq=',sw_bands%ngq(ibx_test)
!print*,'SH ngq all bds',sw_bands%ngq(:)

 BANDINIT  : do ibx=1,sw_misc%nswbands
!BANDINIT  : do ibx=ibx_test,ibx_test
  KINIT    : do igx=1,sw_bands%ngq(ibx)

!print*,'tblshape',igx,ibx,sw_bands%tpop(1:5,ibx),LUT(IBX)%nrec

LUT(IBX)%nrec =  sw_bands%tpop(1,ibx)*sw_bands%tpop(2,ibx)*sw_bands%tpop(3,ibx)*sw_bands%tpop(4,ibx)*sw_bands%tpop(5,ibx)

   LUT(IBX)%itable  = reshape( sw_bands%tbl(1:sw_bands%tpop(1,ibx),1:sw_bands%tpop(2,ibx), &
                                            1:sw_bands%tpop(3,ibx),1:sw_bands%tpop(4,ibx), &
                                            1:sw_bands%tpop(5,ibx), igx,ibx) ,(/LUT(IBX)%nrec/) )
!print*,'tblshapedone',igx,ibx
!print*,'SH sample table(1:10)',LUT(IBX)%itable(1:10)
!print*,'SH sample table(100:110)',LUT(IBX)%itable(100:110)
!print*,'SH sample table(57)',LUT(IBX)%itable(57)


 
!IF ( sw_bands%table_type(IBX) >= 12 .and. sw_bands%table_type(IBX) <= 14) LUT(IBX)%itable = ALOG(LUT(IBX)%itable) ! 20200910 ln(EXT m-1)
 LUT(IBX)%itable = log(LUT(IBX)%itable)

!!!march 4th linear ext test 
!!!IF ( sw_bands%table_type(IBX) >= 12 .and. sw_bands%table_type(IBX) <= 14) LUT(IBX)%itable =(LUT(IBX)%itable) 


!!IF ( sw_bands%table_type(IBX) >= 12 .and. sw_bands%table_type(IBX) <= 14) LUT(IBX)%itable = (LUT(IBX)%itable) ! 20200910 ln(EXT m-1)
!!!!2-2 22 ext coef see table_rescale h2o in ff_combined_config.f90 table as natural log abs xsec (cm-1)

!print*,'SW tblhere',ibx,igx
!print*,'SW tblrec',ibx,igx,LUT(IBX)%nrec ,sw_bands%tpop(1:5,ibx)

   LEVEL   : do i=1,nv1
   qbar = ph(i)
  ! if (qbar < 1E-08) qbar=1E-08

!---removed by SH ------!
!qxx= log( qbar * h2o_mmr_conc(pt(i),pp(i)) )
!print*,log(sw_misc%H2O_CM1)!SH Note: Note that this does not apply to nQ=1
!print*,'SH ','input ph',qxx

!nqq=14
!nqq=13
!iqx1= ff_bot(log(sw_misc%H2O_CM1),nqq, qxx) !SH Note: if nqq=1, iqx1=1, but somehow nqq is hardwired as 14
                                            !SH Note: if qxx < q(1), or qxx !=>q(n1) then iqx=1

!iqx2=iqx1+1

!nqpass=1
!if ( sw_bands%table_type(ibx) .ne. 11  ) nqpass=2
! QSCINIT  : do iq2= 1,nqpass

 !SH Note: lower bound value of WV for nQ=14
 !if ( sw_bands%table_type(ibx) .ne. 11  .and. iq2 .eq. 1 ) LUT(IBX)%val(1) = log(sw_misc%H2O_CM1(iqx1) ) 
 !SH Note: upper bound value of WV for nQ=14
! if ( sw_bands%table_type(ibx) .ne. 11  .and. iq2 .eq. 2 ) LUT(IBX)%val(1) = log(sw_misc%H2O_CM1(iqx2) )

!---removed by SH ------!


! 1) lnQ [#conc cm-3]..
! 2) Temperature [K]
! 3) lnPressure [hPa]
! 4) Ozone(pseudo) [1,2,3]
! 5) CO2(pseudo) [10,20,30]



  if ( sw_bands%table_type(ibx) .ne. 11  ) LUT(IBX)%val(1) = log( qbar * h2o_mmr_conc(pt(i),pp(i)) )
! if ( sw_bands%table_type(ibx) .ne. 11  ) LUT(IBX)%val(1) = ( qbar * h2o_mmr_conc(pt(i),pp(i)) )
 !SH Note: first index of Q for nQ=1
   if ( sw_bands%table_type(ibx) .eq. 11  ) LUT(IBX)%val(1) = 1.0 ! dummy H2O for O3 tables ABSCOEF(cm2)
  
   LUT(IBX)%val(2)     =  log(pt(i)) !SH Note: actual temperature
   LUT(IBX)%val(3)     =  log(pp(i)) ! SH Note: actual pressure
!  LUT(IBX)%val(3)     =  (pp(i)) ! SH Note: actual pressure
   LUT(IBX)%val(4)     = 1.0  !O3 dummy  ( 1,2,3) !SH Note: index 1 value for nO3=1
   LUT(IBX)%val(5)     = 10.0 !C02 dummy (10,20,30) !SH NOte: index 1 value for nCO2=1

   if ( sw_bands%tpop(4,ibx) > 1 ) then
   LUT(IBX)%val(4) = pseudoi(LUT(IBX)%nva(3),LUT(IBX)%nva(4), &
                       sw_misc%P_MB ,sw_misc%o3_mmr  , LUT(IBX)%anodes( 1:LUT(IBX)%nva(4) ,4) ,pp(i) ,po(i) ) !Ozone
!    print*, 'sw_misc%P_MB=', sw_misc%P_MB
!    print*,'sw_misc%o3_mmr=',sw_misc%o3_mmr
!    print*,'LUT(IBX)%val(4)',pp(i),po(i),LUT(IBX)%val(4)
    
    !if (i.eq.10) pause
   Endif

    if ( sw_bands%tpop(5,ibx) > 1 )  LUT(IBX)%val(5) =  log(pco2(i)) !CO2
 
 

!print*,'input to lut_guts'
!print*,'1=',LUT(IBX)%anodes(1:LUT(IBX)%nva(1),1),'>>',LUT(IBX)%val(1)
!print*,'2=',LUT(IBX)%anodes(1:LUT(IBX)%nva(2),2),'>>',LUT(IBX)%val(2)
!print*,'3=',LUT(IBX)%anodes(1:LUT(IBX)%nva(3),3),'>>',LUT(IBX)%val(3)
!print*,'4=',LUT(IBX)%anodes(1:LUT(IBX)%nva(4),4),'>>',LUT(IBX)%val(4)
!print*,'5=',LUT(IBX)%anodes(1:LUT(IBX)%nva(5),5),'>>',LUT(IBX)%val(5)


      call lut_guts(LUT(IBX) )

!---created by SH ------!
IF ( sw_bands%table_type(IBX) >= 12 .and. sw_bands%table_type(IBX) <= 14) &
   LUT(IBX)%result = (LUT(IBX)%result)
If (sw_bands%table_type(IBX) == 11)  LUT(IBX)%result = (LUT(IBX)%result)
!print*,LUT(IBX)%result
!--created by SH ------!

!---removed by SH ------!
!print*,'table sample',sw_bands%tbl(1,5,1,1,1:2,igx,ibx)
!print*,'result',LUT(IBX)%result


!     if ( igx .gt. sw_bands%maxswq ) STOP 'Redimension sw_bands%maxswq SW'

!     if ( sw_bands%table_type(ibx) .eq. 11  )  ABCO(i,igx,iq2,ibx) = LUT(IBX)%result ! abco [cm2 / molecule]

!      if ( sw_bands%table_type(ibx) .ne. 11  )  ABCO(i,igx,iq2,ibx) = LUT(IBX)%result ! abco [ln(Ext m-1)]

!       if ( sw_bands%table_type(ibx) .ne. 11  )  ABCO(i,igx,iq2,ibx) = exp(LUT(IBX)%result) ! abco [(Ext m-1)] !log interp

!      if ( sw_bands%table_type(ibx) .ne. 11  )  ABCO(i,igx,iq2,ibx) =    (LUT(IBX)%result) ! abco [(Ext m-1)] 20240304 linear
!  print'(3i3,5f9.2,es10.2)',i,igx,ibx,LUT(IBX)%val ,LUT(IBX)%result ! abs xsec(cm2)
!  print'(4i3,es10.2)',i,igx,ibx,iq2,LUT(IBX)%result ! abs xsec(cm2)
!  print*,LUT(IBX)%val

!enddo QSCINIT


!if ( sw_bands%table_type(ibx) .eq. 11  ) then
!ABCO(i,igx,3,ibx)= ABCO(i,igx,1,ibx)
!endif

 


! if ( sw_bands%table_type(ibx) .ne. 11  ) then
! x1=log(sw_misc%H2O_CM1(iqx1) )
! x2=log(sw_misc%H2O_CM1(iqx2) )
 
! y1=(ABCO(i,igx,1,ibx))
! y2=(ABCO(i,igx,2,ibx))

!pre jan24
  ! ABCO(i,igx,3,ibx)= exp (interp2(x1,x2,y1,y2,qxx))
 
!   ABCO(i,igx,3,ibx)=  (interp2(x1,x2,y1,y2,qxx))

!ABCO(i,igx,3,ibx)= ABCO(i,igx,1,ibx)

!ABCO(i,igx,3,ibx)= ABCO(i,igx,1,ibx)

! endif
!---removed by SH ------!


 ABCO(i,igx,ibx)=exp(LUT(IBX)%result) ![cm2]
!ABCO(i,igx,1:3,ibx)=air_xsec2ext(pt(i),pp(i),LUT(IBX)%result)
!ABCO(i,igx,1:3,ibx)=air_molecule_xsec2ext(pt(i),pp(i),LUT(IBX)%result)




! print*,i,LUT(IBX)%result

   enddo LEVEL

!pause
  enddo KINIT
!print*,'complete klut nswbands',ibx,igx
 enddo BANDINIT
!stop 'get_sw_gasses_A'
end subroutine get_sw_gasses_A

!====================================================================
subroutine get_sw_gasses_B(ib,ig,skhk1)
implicit none

integer ,intent(IN):: ib,ig
real  , intent(OUT):: skhk1
!real mmr_to_conc_o3_0 , density0 ,mmr_to_conc_o3_1 , density1
real ext0,ext1

!real :: wmo_o3xc(8:11)
!real :: mass_air

integer i
integer iqx1
real:: dp, gravity, N0,Mair

gravity=9.8 !ms-2
N0=6.02214076E+23 ! Avagodro' # per mole
Mair=28.9 !g mol-1



skhk1 = sw_bands%wgts(ig,ib) * sw_bands%toa_insol(ib)
!print'(40es9.1)',abco(1:nv,ig,iq2,ib)

if ( sw_bands%table_type(ib) < 11 .or. sw_bands%table_type(ib) > 14 ) STOP 'bad table'

tg=0.0

!wmo_o3xc(8:11)=(/4.6400e-22 ,   0.3083e-20  , 0.2996e-20 ,   5.2176e-22/) 



LAYER_TAU : do i=1,nv

!IF ( sw_bands%table_type(ib) == 11  ) then !Ozone Only
!iqx1=1
! ext0 = o3_xsec_ext( pt(i  ), pp(i  ), po(i  ) , abco(i   ,ig,iqx1,ib) )!Abs xsec[cm2] to Ext[m-1]
! ext1 = o3_xsec_ext( pt(i+1), pp(i+1), po(i+1) , abco(i+1 ,ig,iqx1,ib) )!Abs xsec[cm2] to Ext[m-1]
! tg(i) =     exp((alog(ext0)+alog(ext1))*0.5)   * dz(i)*1000. !Abs xsec[cm2] to Ext[m-1] to layer tau

!tg(i) =     ((ext0)+(ext1)*0.5)   * dz(i)*1000. !Abs xsec[cm2] to Ext[m-1] to layer tau !removed by SH
! tg(i) =     ((ext0 + ext1)*0.5)   * dz(i)*1000. !Abs xsec[cm2] to Ext[m-1] to layer tau !created by SH
!endif


!IF ( sw_bands%table_type(ib) == 12 .or.sw_bands%table_type(ib) == 13 .or.sw_bands%table_type(ib) == 14   )  then ! H20 or H2O+O3 or H2O+CO2
!IF (sw_bands%table_type(ib) == 11 .or. sw_bands%table_type(ib) == 12 .or.sw_bands%table_type(ib) == 13 .or.sw_bands%table_type(ib) == 14   )  then ! H20 or H2O+O3 or H2O+CO2
 
 !! ext0 = h2o_xsec_ext( pt(i  ), pp(i  ), ph(i  ) , abco(i   ,ig,ib) ) !Abs xsec[cm2] to Ext[m-1]
 !! ext1 = h2o_xsec_ext( pt(i+1), pp(i+1), ph(i+1) , abco(i+1 ,ig,ib) ) !Abs xsec[cm2] to Ext[m-1]
 
 ! ext0 = abco(i   ,ig,ib) !ln(Ext m-1)
 ! ext1 = abco(i+1 ,ig,ib)
 ! tg(i) =    exp( ( ext0 + ext1 )*0.5)   * dz(i)*1000. ! Ext[m-1] to layer tau. 


! pre jan 24
! ext0 = h2o_xsec_ext( pt(i  ), pp(i  ), ph(i  ) , (abco(i   ,ig,3,ib)) ) !Abs xsec[cm2] to Ext[m-1]
! ext1 = h2o_xsec_ext( pt(i+1), pp(i+1), ph(i+1) , (abco(i+1 ,ig,3,ib)) ) !Abs xsec[cm2] to Ext[m-1]


!  ext0 = abco(i   ,ig,3,ib) !ln(Ext m-1)
!  ext1 = abco(i+1 ,ig,3,ib)


!SHH Jan 2024

  ext0 = abco(i   ,ig,ib) !cross section [cm2]
  ext1 = abco(i+1 ,ig,ib)


! tg(i) =    ( ( ext0 + ext1 )*0.5)   * dz(i)*1000. ! Ext[m-1] to layer tau.

 dp = pp(i+1)-pp(i)
 tg(i) =  (ext0+ext1)*0.5* 1./Mair*N0*dp/gravity*10.
 ![cm2] [g-1 mol] [Mol-1] [hPa] [ m-1 s2]
 ![cm2] [g-1 mol] [Mol-1] [100 N m-2] [ m-1 s2] ; 1 N = 1 kg ms-2
 ! [cm2] [g-1 mol] [Mol-1] [100 kg ms-2 m-2] [ m-1 s2]
 ![cm2] [g-1] [100 1e+3 g ms-2 m-2] [ m-1 s2]
 !1e+5 [1e-4] [] [] = 10 


!if (ib.eq.8 ) then 
!print*,'tg(i)',ib,ig,tg(i),ext0,ext1,dz(i)
!Endif

!endif



if (ib .ge. 8 .and. ib .le. 11 ) then !SK ozone fix

!!ext0 =  o3_xsec_ext( pt(i  ), pp(i  ), po(i  )       , wmo_o3xc(ib) ) !Abs xsec[cm2] to Ext[m-1]
!!ext1 =  o3_xsec_ext( pt(i+1  ), pp(i+1  ), po(i+1  ) , wmo_o3xc(ib) )

!!tg(i) =   tg(i) +  ( ( ext0 + ext1 )*0.5) * dz(i)*1000. ! Ext[m-1] to layer tau.




!mass_air = 100.*( pp(i+1)-pp(i)) / 9.8 
!tg(i) = tg(i) + wmo_o3xc(ib)*1.0E-4 * mass_air * (po(i+1)+po(i))*0.5 * 6.02214076E+23 / (47.998 * 1.0e-3) ! 

endif






!print*,ib,ig,i,pp(i+1),tg(i)

enddo LAYER_TAU

!if (ib.eq.21) pause






end subroutine get_sw_gasses_B
!====================================================================

END MODULE SW_K_LUT_MODULE
