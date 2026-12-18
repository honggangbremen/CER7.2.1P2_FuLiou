Module FLEX_CONFIGURATION_MODULE
IMPLICIT NONE
Include 'hdf.f90'
Include 'dffunc.f90'

character*512 config_file
integer id
integer nsds,nglobal_attr
integer status,data_type
character*40 :: sds_name
integer :: sds_id,dimsizes(10),nsds_attr,rank


TYPE MY_SW_MISC_TYPE
 sequence
 integer nswbands

 real*8 SOLCON
 real*4,pointer, dimension(:,:) :: BND_WN,BND_UM
!real*4 H2O_CM1(14) !14
 real*4 ,pointer, dimension(:) :: H2O_CM1 !?? !(v5)
 real*4 ,pointer, dimension(:) ::T_K
 real*4 ,pointer, dimension(:) ::P_MB
 real*4 ,pointer, dimension(:,:) ::O3_mmr
 real*4 ,pointer, dimension(:,:)::co2_ppmv
 integer naer_typ
 integer naer_rh
 integer nwat_Re
 integer nice_De
 integer nice_typ
END TYPE MY_SW_MISC_TYPE

  TYPE (MY_SW_MISC_TYPE) sw_misc


TYPE MY_LW_MISC_TYPE
sequence
integer nlwbands
real*8 SOLCON
real*4,pointer, dimension(:,:) :: BND_WN,BND_UM
integer N_Q
integer N_T
integer N_P
real*4 ,pointer, dimension(:) :: H2O_CM1 !??
real*4 ,pointer, dimension(:) :: T_K !11
real*4 ,pointer, dimension(:) :: P_MB !17
real*4 ,pointer, dimension(:,:)::O3_ppmv
real*4 ,pointer, dimension(:) :: co2_ppmv
real*4 ,pointer, dimension(:,:) :: ch4_ppmv
integer naer_typ
integer naer_rh
integer nwat_Re
integer nice_De
integer nice_typ
END TYPE MY_LW_MISC_TYPE

TYPE (MY_LW_MISC_TYPE) lw_misc

!-------added 04/19/2025
TYPE MY_SPEC_TYPE
 sequence
 integer:: nPW
 integer:: nSFC
 integer:: nmu
 real*4,pointer, dimension(:):: PW
 real*4,pointer, dimension(:):: MU
 integer*2,pointer, dimension(:):: IGBP_to_SFC_idx
 real*4,pointer, dimension(:,:,:,:):: SWDN
 real*4,pointer, dimension(:,:):: Spec_IGBP_alb
 real*4,pointer, dimension(:,:):: Spec_IGBP_emis
END TYPE MY_SPEC_TYPE

TYPE (MY_SPEC_TYPE) spec_data
!-------



TYPE MY_SW_BANDS_TYPE
 sequence
 integer maxswq
 real*4,pointer, dimension(:) :: TOA_INSOL
 real*4,pointer, dimension(:) :: RAYLEIGH
 real*4,pointer, dimension(:,:) :: RAYLEIGH_G !(03/17/2025)
 integer,pointer, dimension(:) :: NGQ
 real*4,pointer, dimension(:,:) :: WGTS
 real*4,pointer, dimension(:,:,:,:,:,:,:) :: TBL
 integer,pointer,dimension(:) :: TABLE_TYPE
 integer,pointer,dimension(:,:) :: TPOP
END TYPE MY_SW_BANDS_TYPE

   TYPE (MY_SW_BANDS_TYPE) sw_bands

TYPE MY_LW_BANDS_TYPE
 sequence
integer maxlwq
 real*4,pointer, dimension(:) :: TOA_INSOL
 real*4,pointer, dimension(:) :: RAYLEIGH
 real*4,pointer, dimension(:,:) :: RAYLEIGH_G !(03/17/2025)
 integer,pointer, dimension(:) :: NGQ
 real*4,pointer, dimension(:,:) :: WGTS
 real*4,pointer, dimension(:,:,:,:,:,:) :: TBL
 integer,pointer,dimension(:) :: TABLE_TYPE
 integer,pointer,dimension(:,:) :: TPOP
 real*4,pointer,dimension(:,:) :: PLANCK
END TYPE MY_LW_BANDS_TYPE

   TYPE (MY_LW_BANDS_TYPE) lw_bands




TYPE MY_SW_AER_TYPE
 sequence
 real*4,pointer, dimension(:,:,:) :: EXT
 real*4,pointer, dimension(:,:,:) :: ASY
 real*4,pointer, dimension(:,:,:) :: SSA
END TYPE MY_SW_AER_TYPE

  TYPE (MY_SW_AER_TYPE) sw_aer


TYPE MY_LW_AER_TYPE
sequence
real*4,pointer, dimension(:,:,:) :: EXT
real*4,pointer, dimension(:,:,:) :: ASY
real*4,pointer, dimension(:,:,:) :: SSA
END TYPE MY_LW_AER_TYPE

TYPE (MY_LW_AER_TYPE) LW_aer





TYPE MY_SW_HU_TYPE
 sequence
 real*4,pointer, dimension(:,:) :: RE
 real*4,pointer, dimension(:,:) :: BETA
 real*4,pointer, dimension(:,:) :: OMSSA
 real*4,pointer, dimension(:,:) :: ASY
 real*4,pointer, dimension(:,:,:) :: PF !(v7)(02/26/2025)
END TYPE MY_SW_HU_TYPE

   TYPE (MY_SW_HU_TYPE) sw_hu


TYPE MY_LW_HU_TYPE
 sequence
 real*4,pointer, dimension(:,:) :: RE
 real*4,pointer, dimension(:,:) :: BETA
 real*4,pointer, dimension(:,:) :: OMSSA
 real*4,pointer, dimension(:,:) :: ASY
 real*4,pointer, dimension(:,:,:) :: PF !(v7)(02/26/2025)
END TYPE MY_LW_HU_TYPE

    TYPE (MY_LW_HU_TYPE) LW_hu



TYPE MY_SW_PY_TYPE
 sequence
 real*4,pointer, dimension(:,:,:) :: DE
 real*4,pointer, dimension(:,:,:) :: EXT
 real*4,pointer, dimension(:,:,:) :: SSA
 real*4,pointer, dimension(:,:,:) :: ASY
 real*4,pointer, dimension(:,:,:,:) :: PF !(v7)(02/26/2025)
END TYPE MY_SW_PY_TYPE

   TYPE (MY_SW_PY_TYPE) sw_py


TYPE MY_LW_PY_TYPE
 sequence
 real*4,pointer, dimension(:,:,:) :: DE
 real*4,pointer, dimension(:,:,:) :: EXT
 real*4,pointer, dimension(:,:,:) :: SSA
 real*4,pointer, dimension(:,:,:) :: ASY
 real*4,pointer, dimension(:,:,:,:) :: PF !(v7)(02/26/2025)
END TYPE MY_LW_PY_TYPE

   TYPE (MY_LW_PY_TYPE) LW_py


TYPE MY_SW_ZJIN_TYPE
 sequence
 real*4 OC_CHLOR(5)
 real*4 OC_WIND(7)
 real*4 OC_COSSZA(15)
 real*4 OC_TAU(16)
 real*4 SN_SOOT(4)
 real*4 SN_GRAINSZ(6)
 real*4 SN_COSSZA(13)
 real*4 SN_TAU(11)
 real*4 IC_COSSZA(11)
 real*4 IC_TAU(11)
 real*4 IC_TK(2)
 real*4 IC_AGE(2)
 real*4,pointer, dimension(:,:,:,:,:) :: Ocean_Table
 real*4,pointer, dimension(:,:,:,:,:) :: Snow_Table
 real*4,pointer, dimension(:,:,:,:,:) :: Ice_Table
END TYPE MY_SW_ZJIN_TYPE

   TYPE (MY_SW_ZJIN_TYPE) sw_zjin


logical :: print_diag = .false.
logical :: print_tbl  = .false.
logical :: print_aer  = .false.
logical :: print_jin  = .false.
logical :: print_hu  = .false.
logical :: print_py  = .false.
contains
!==========================================================
subroutine read_sw_flex_misc
IMPLICIT NONE

integer i,ierr

do i = 1,nsds
sds_id  = sfselect(id, i-1)
status  = sfginfo(sds_id , sds_name, rank, dimsizes, data_type,nsds_attr)
if ( sds_name(1:8) .ne. 'SW_MISC_') cycle
 if (print_diag) print'(I4,I2,3x,a40,7I6)',i,rank,sds_name, dimsizes(1:rank)

if ( trim(sds_name) == 'SW_MISC_NSWBANDS') status = sfrdata(sds_id,(/0/) ,(/1/),(/1/), sw_misc%NSWBANDS)
if ( trim(sds_name) == 'SW_MISC_SOLCON')   status = sfrdata(sds_id,(/0/) ,(/1/),(/1/), sw_misc%SOLCON)

if ( trim(sds_name) == 'SW_MISC_BND_WN')   then
 ALLOCATE ( sw_misc%BND_WN(  2, sw_misc%NSWBANDS ) ,STAT=ierr)
 status = sfrdata(sds_id,(/0,0/) ,(/1,1/),(/2,sw_misc%NSWBANDS/), sw_misc%BND_WN)
endif

if ( trim(sds_name) == 'SW_MISC_BND_UM')   then
 ALLOCATE ( sw_misc%BND_UM(  2, sw_misc%NSWBANDS ) ,STAT=ierr)
 status = sfrdata(sds_id,(/0,0/) ,(/1,1/),(/2,sw_misc%NSWBANDS/), sw_misc%BND_UM)
endif

!if ( trim(sds_name) == 'SW_MISC_H2O_CM1') status = sfrdata(sds_id,(/0/) ,(/1/),(/13/), sw_misc%H2O_CM1) !removed by SH
!if ( trim(sds_name) == 'SW_MISC_H2O_CM1') status = sfrdata(sds_id,(/0/) ,(/1/),(/14/), sw_misc%H2O_CM1) !removed by SH
 if ( trim(sds_name) == 'SW_MISC_H2O_CM1') then !(v5)  !created by SH
    ALLOCATE ( sw_misc%H2O_CM1( dimsizes(1))  ,STAT=ierr) 
    status = sfrdata(sds_id,(/0/) ,(/1/),(/dimsizes(1)/), sw_misc%H2O_CM1)
 Endif

 if ( trim(sds_name) == 'SW_MISC_H2O_CM1') then !(v5)  !created by SH
    ALLOCATE ( sw_misc%H2O_CM1( dimsizes(1))  ,STAT=ierr)
    status = sfrdata(sds_id,(/0/) ,(/1/),(/dimsizes(1)/), sw_misc%H2O_CM1)
 Endif

if ( trim(sds_name) == 'SW_MISC_T_K')    then 
   ALLOCATE (sw_misc%T_K(dimsizes(1)),STAT=ierr)
   status = sfrdata(sds_id,(/0/) ,(/1/),(/dimsizes(1)/), sw_misc%T_K)
endif

if ( trim(sds_name) == 'SW_MISC_P_MB')    then
  ALLOCATE (sw_misc%P_MB(dimsizes(1)),STAT=ierr)
  status = sfrdata(sds_id,(/0/) ,(/1/),(/dimsizes(1)/), sw_misc%P_MB)
endif
if ( trim(sds_name) == 'SW_MISC_O3_MMR')  then
  ALLOCATE (sw_misc%O3_MMR(dimsizes(1),dimsizes(2)),STAT=ierr)
   status = sfrdata(sds_id,(/0,0/) ,(/1,1/),(/dimsizes(1),dimsizes(2)/), sw_misc%O3_MMR)

!print*,'sw_misc%O3_MMR(:,1)',sw_misc%O3_MMR(:,1)
!print*,'sw_misc%O3_MMR(:,2)',sw_misc%O3_MMR(:,2)
!print*,'sw_misc%O3_MMR(:,3)',sw_misc%O3_MMR(:,3)
endif

if ( trim(sds_name) == 'SW_MISC_CO2_PPMV') then
   ALLOCATE (sw_misc%CO2_PPMV(   dimsizes(1) ,dimsizes(2)  ),STAT=ierr)
   status = sfrdata(sds_id,(/0,0/) ,(/1,1/),(/dimsizes(1) ,dimsizes(2)/), sw_misc%CO2_PPMV)
endif
if ( trim(sds_name) == 'SW_MISC_NAER_TYP')  status = sfrdata(sds_id,(/0/) ,(/1/),(/1/), sw_misc%NAER_TYP)
if ( trim(sds_name) == 'SW_MISC_NAER_RH')   status = sfrdata(sds_id,(/0/) ,(/1/),(/1/), sw_misc%NAER_RH)
if ( trim(sds_name) == 'SW_MISC_NWAT_RE')   status = sfrdata(sds_id,(/0/) ,(/1/),(/1/), sw_misc%nwat_Re)
if ( trim(sds_name) == 'SW_MISC_NICE_DE')   status = sfrdata(sds_id,(/0/) ,(/1/),(/1/), sw_misc%NICE_DE)
if ( trim(sds_name) == 'SW_MISC_NICE_TYP')  status = sfrdata(sds_id,(/0/) ,(/1/),(/1/), sw_misc%NICE_TYP)
if (status .ne. 0 ) STOP 'read_sw_flex_misc 1'
status = sfendacc(sds_id)
if (status .ne. 0 ) STOP 'read_sw_flex_misc 2'
enddo

!status = sfend(id)

end subroutine  read_sw_flex_misc
!==========================================================
subroutine read_lw_flex_misc
IMPLICIT NONE

integer i,ierr

do i = 1,nsds
sds_id  = sfselect(id, i-1)
status  = sfginfo(sds_id , sds_name, rank, dimsizes, data_type,nsds_attr)
if ( sds_name(1:8) .ne. 'LW_MISC_') cycle
if (print_diag) print'(I4,I2,3x,a40,7I6)',i,rank,sds_name, dimsizes(1:rank)

if ( trim(sds_name) == 'LW_MISC_NLWBANDS') status = sfrdata(sds_id,(/0/) ,(/1/),(/1/), lw_misc%NLWBANDS)
if ( trim(sds_name) == 'LW_MISC_SOLCON')   status = sfrdata(sds_id,(/0/) ,(/1/),(/1/), lw_misc%SOLCON)

if ( trim(sds_name) == 'LW_MISC_BND_WN')   then
ALLOCATE ( lw_misc%BND_WN(  2, lw_misc%NLWBANDS ) ,STAT=ierr)
status = sfrdata(sds_id,(/0,0/) ,(/1,1/),(/2,lw_misc%NLWBANDS/), lw_misc%BND_WN)
endif

if ( trim(sds_name) == 'LW_MISC_BND_UM')   then
ALLOCATE ( lw_misc%BND_UM(  2, lw_misc%nlwbands ) ,STAT=ierr)
status = sfrdata(sds_id,(/0,0/) ,(/1,1/),(/2,lw_misc%nlwbands/), lw_misc%BND_UM)
endif



if ( trim(sds_name) == 'LW_MISC_H2O_CM1') ALLOCATE ( lw_misc%H2O_CM1( dimsizes(1))  ,STAT=ierr)
if ( trim(sds_name) == 'LW_MISC_T_K')     ALLOCATE ( lw_misc%T_K(dimsizes(1))      ,STAT=ierr)
if ( trim(sds_name) == 'LW_MISC_P_MB')    ALLOCATE ( lw_misc%P_MB(dimsizes(1))     ,STAT=ierr)

if ( trim(sds_name) == 'LW_MISC_H2O_CM1') lw_misc%n_q = dimsizes(1)
if ( trim(sds_name) == 'LW_MISC_T_K')     lw_misc%n_t = dimsizes(1)
if ( trim(sds_name) == 'LW_MISC_P_MB')     lw_misc%n_p = dimsizes(1)


if ( trim(sds_name) == 'LW_MISC_H2O_CM1') status = sfrdata(sds_id,(/0/) ,(/1/),(/dimsizes(1)/), lw_misc%H2O_CM1)
if ( trim(sds_name) == 'LW_MISC_T_K')     status = sfrdata(sds_id,(/0/) ,(/1/),(/dimsizes(1)/), lw_misc%T_K)
if ( trim(sds_name) == 'LW_MISC_P_MB')    status = sfrdata(sds_id,(/0/) ,(/1/),(/dimsizes(1)/), lw_misc%P_MB)



if ( trim(sds_name) == 'LW_MISC_O3_PPMV')  then 
 ALLOCATE ( lw_misc%O3_PPMV(   dimsizes(1) ,dimsizes(2)  ),STAT=ierr)
 status = sfrdata(sds_id,(/0,0/) ,(/1,1/),(/dimsizes(1),dimsizes(2)/), lw_misc%O3_PPMV)
endif

if ( trim(sds_name) == 'LW_MISC_CO2_PPMV') then
ALLOCATE ( lw_misc%co2_ppmv(  ( dimsizes(1))  ) ,STAT=ierr)
status = sfrdata(sds_id,(/0/) ,(/1/),(/ dimsizes(1) /), lw_misc%CO2_PPMV)
endif


if ( trim(sds_name) == 'LW_MISC_CH4_PPMV') then
ALLOCATE ( lw_misc%ch4_ppmv(   dimsizes(1) ,dimsizes(2)  ) ,STAT=ierr)
status = sfrdata(sds_id,(/0,0/) ,(/1,1/),(/ dimsizes(1),dimsizes(2) /), lw_misc%CH4_PPMV)
endif



if ( trim(sds_name) == 'LW_MISC_NAER_TYP')  status = sfrdata(sds_id,(/0/) ,(/1/),(/1/), lw_misc%NAER_TYP)
if ( trim(sds_name) == 'LW_MISC_NAER_RH')   status = sfrdata(sds_id,(/0/) ,(/1/),(/1/), lw_misc%NAER_RH)

if ( trim(sds_name) == 'LW_MISC_NWAT_RE')   status = sfrdata(sds_id,(/0/) ,(/1/),(/1/), lw_misc%nwat_Re)
if ( trim(sds_name) == 'LW_MISC_NICE_DE')   status = sfrdata(sds_id,(/0/) ,(/1/),(/1/), lw_misc%NICE_DE)
if ( trim(sds_name) == 'LW_MISC_NICE_TYP')  status = sfrdata(sds_id,(/0/) ,(/1/),(/1/), lw_misc%NICE_TYP)


if (status .ne. 0 ) STOP 'read_lw_flex_misc 1'
status = sfendacc(sds_id)
if (status .ne. 0 ) STOP 'read_lw_flex_misc 2'
enddo


end subroutine  read_lw_flex_misc
!==========================================================
subroutine read_flex_sw_bands
IMPLICIT NONE


integer i,ierr

do i = 1,nsds
sds_id  = sfselect(id, i-1)
status  = sfginfo(sds_id , sds_name, rank, dimsizes, data_type,nsds_attr)
if ( sds_name(1:9) .ne. 'SW_BANDS_') cycle

if (print_diag) print'(I4,I2,3x,a40,10i6)',i,rank ,sds_name , dimsizes(1:rank)

if (trim(sds_name) == 'SW_BANDS_TOA_INSOL') then
 ALLOCATE ( sw_bands%TOA_INSOL( sw_misc%NSWBANDS ) ,STAT=ierr)
status = sfrdata(sds_id,(/0/),(/1/),(/sw_misc%NSWBANDS/),sw_bands%TOA_INSOL)
endif

if (trim(sds_name) == 'SW_BANDS_RAYLEIGH') then
 ALLOCATE ( sw_bands%RAYLEIGH( sw_misc%NSWBANDS ) ,STAT=ierr)
 status = sfrdata(sds_id,(/0/),(/1/),(/sw_misc%NSWBANDS/),sw_bands%RAYLEIGH)
endif

if (trim(sds_name) == 'SW_BANDS_RAYLEIGH_G') then !(03/17/2025)
 ALLOCATE ( sw_bands%RAYLEIGH_G( dimsizes(1),dimsizes(2)) ,STAT=ierr)
 status = sfrdata(sds_id,(/0,0/),(/1,1/),&
          (/dimsizes(1),dimsizes(2)/),sw_bands%RAYLEIGH_G)
!print*,'rayleigh_g'
!print*,'sw_bands%RAYLEIGH_G',sw_bands%RAYLEIGH_G(:,5)
!print*,'sw_bands%RAYLEIGH_G',sw_bands%RAYLEIGH_G(:,6)
!pause
endif !(03/17/2025)

if (trim(sds_name) == 'SW_BANDS_NGQ') then
 ALLOCATE ( sw_bands%NGQ( sw_misc%NSWBANDS ) ,STAT=ierr)
 status = sfrdata(sds_id,(/0/),(/1/),(/sw_misc%NSWBANDS/),sw_bands%NGQ)
endif

if (trim(sds_name) == 'SW_BANDS_WGTS') then
!ALLOCATE ( sw_bands%WGTS( 10,sw_misc%NSWBANDS ) ,STAT=ierr)
!status = sfrdata(sds_id,(/0,0/),(/1,1/),(/10,sw_misc%NSWBANDS/),sw_bands%WGTS)
 ALLOCATE ( sw_bands%WGTS( dimsizes(1),dimsizes(2) ) ,STAT=ierr)
 status = sfrdata(sds_id,(/0,0/),(/1,1/),(/dimsizes(1),dimsizes(2)/),sw_bands%WGTS) !V5 for larger wgts
endif

if (trim(sds_name) == 'SW_BANDS_TBL') then
sw_bands%maxswq= dimsizes(6)
 ALLOCATE ( sw_bands%TBL( dimsizes(1),dimsizes(2),dimsizes(3),dimsizes(4),dimsizes(5),dimsizes(6),dimsizes(7)) ,STAT=ierr)
 status = sfrdata(sds_id,(/0,0,0,0,0,0,0/),(/1,1,1,1,1,1,1/),&
(/dimsizes(1),dimsizes(2),dimsizes(3),dimsizes(4),dimsizes(5),dimsizes(6),dimsizes(7)/),sw_bands%TBL)

!print*,'maxswq',sw_bands%maxswq

endif

if (trim(sds_name) == 'SW_BANDS_TTYP') then
ALLOCATE ( sw_bands%table_type( sw_misc%NSWBANDS ) ,STAT=ierr)
status = sfrdata(sds_id,(/0/),(/1/),(/sw_misc%NSWBANDS/),sw_bands%table_type)
endif

if (trim(sds_name) == 'SW_BANDS_TPOP') then
ALLOCATE ( sw_bands%TPOP(6,sw_misc%NSWBANDS ) ,STAT=ierr)
status = sfrdata(sds_id,(/0,0/),(/1,1/),(/ 6, sw_misc%NSWBANDS/), sw_bands%tpop)
endif

if (status .ne. 0 ) STOP 'read_flex_sw_bands 1'
status = sfendacc(sds_id)
if (status .ne. 0 ) STOP 'read_flex_sw_bands 2'

enddo
! status = sfend(id)



end subroutine read_flex_sw_bands
!==========================================================
!==========================================================
subroutine read_flex_lw_bands
IMPLICIT NONE

integer i,ierr

SDS_LIST : do i = 1,nsds
dimsizes = -1
sds_id  = sfselect(id, i-1)
status  = sfginfo(sds_id , sds_name, rank, dimsizes, data_type,nsds_attr)
if ( sds_name(1:9) .ne. 'LW_BANDS_') cycle
if (print_diag) print'(I4,I2,3x,a40,7i6)',i,rank ,sds_name , dimsizes(1:rank)

if (trim(sds_name) == 'LW_BANDS_TOA_INSOL') then
ALLOCATE ( lw_bands%TOA_INSOL( lw_misc%nlwbands ) ,STAT=ierr)
status = sfrdata(sds_id,(/0/),(/1/),(/lw_misc%nlwbands/),lw_bands%TOA_INSOL)
endif

if (trim(sds_name) == 'LW_BANDS_RAYLEIGH') then
ALLOCATE ( lw_bands%RAYLEIGH( lw_misc%nlwbands ) ,STAT=ierr)
status = sfrdata(sds_id,(/0/),(/1/),(/lw_misc%nlwbands/),lw_bands%RAYLEIGH)
endif

if (trim(sds_name) == 'LW_BANDS_RAYLEIGH_G') then
 ALLOCATE ( lw_bands%RAYLEIGH_G( dimsizes(1),dimsizes(2)  ) ,STAT=ierr)
 status = sfrdata(sds_id,(/0,0/),(/1,1/)&
         ,(/ dimsizes(1),dimsizes(2) /),lw_bands%RAYLEIGH_G)
!print*,'rayleigh_g'
!print*,'lw_bands%RAYLEIGH_G',lw_bands%RAYLEIGH_G(:,:)
!pause
endif

if (trim(sds_name) == 'LW_BANDS_NGQ') then
ALLOCATE ( lw_bands%NGQ( lw_misc%nlwbands ) ,STAT=ierr)
status = sfrdata(sds_id,(/0/),(/1/),(/lw_misc%nlwbands/),lw_bands%NGQ)
endif

!if (trim(sds_name) == 'LW_BANDS_WGTS') then
!ALLOCATE ( lw_bands%WGTS( 12, lw_misc%nlwbands ) ,STAT=ierr)
!status = sfrdata(sds_id,(/0,0/),(/1,1/),(/12,lw_misc%nlwbands/),lw_bands%WGTS)
!endif

!if (trim(sds_name) == 'LW_BANDS_TBL') then
!ALLOCATE ( lw_bands%TBL( dimsizes(1),dimsizes(2),dimsizes(3),dimsizes(4), 12,lw_misc%nlwbands ) ,STAT=ierr)
!status = sfrdata(sds_id,(/0,0,0,0,0,0/),(/1,1,1,1,1,1/)&
!,(/ dimsizes(1),dimsizes(2),dimsizes(3),dimsizes(4),12,lw_misc%nlwbands/),lw_bands%TBL)
!endif

if (trim(sds_name) == 'LW_BANDS_WGTS') then
ALLOCATE ( lw_bands%WGTS( dimsizes(1),dimsizes(2) ) ,STAT=ierr)
status = sfrdata(sds_id,(/0,0/),(/1,1/),(/dimsizes(1),dimsizes(2)/),lw_bands%WGTS)
endif


if (trim(sds_name) == 'LW_BANDS_TBL') then
lw_bands%maxlwq=dimsizes(5)
ALLOCATE ( lw_bands%TBL( dimsizes(1),dimsizes(2),dimsizes(3),dimsizes(4),dimsizes(5),dimsizes(6)  ) ,STAT=ierr)
status = sfrdata(sds_id,(/0,0,0,0,0,0/),(/1,1,1,1,1,1/)&
,(/ dimsizes(1),dimsizes(2),dimsizes(3),dimsizes(4),dimsizes(5),dimsizes(6) /),lw_bands%TBL)
!print*,'maxlwq',lw_bands%maxlwq

endif




if (trim(sds_name) == 'LW_BANDS_TABLE_TYPE') then
ALLOCATE ( lw_bands%table_type( lw_misc%nlwbands ) ,STAT=ierr)
status = sfrdata(sds_id,(/0/),(/1/),(/lw_misc%nlwbands/),lw_bands%table_type)
endif

if (trim(sds_name) == 'LW_BANDS_TPOP') then
ALLOCATE ( lw_bands%TPOP(5,lw_misc%nlwbands ) ,STAT=ierr)
status = sfrdata(sds_id,(/0,0/),(/1,1/),(/ 5, lw_misc%nlwbands/), lw_bands%tpop)
!print*,'lw_bands%tpop',lw_bands%tpop; [nQ,nT,nP,ng2,nk]
endif

if (trim(sds_name) == 'LW_BANDS_PLANCK') then
ALLOCATE ( lw_bands%PLANCK(11,lw_misc%nlwbands ) ,STAT=ierr)
status = sfrdata(sds_id,(/0,0/),(/1,1/),(/ 11, lw_misc%nlwbands/), lw_bands%planck)
endif
if (status .ne. 0 ) STOP 'read_flex_lw_bands 1'
status = sfendacc(sds_id)
if (status .ne. 0 ) STOP 'read_flex_lw_bands 2'
enddo SDS_LIST



end subroutine read_flex_lw_bands
!==========================================================
!==========================================================
subroutine read_flex_sw_aer
IMPLICIT NONE


integer i,ierr


do i = 1,nsds
sds_id  = sfselect(id, i-1)
status  = sfginfo(sds_id , sds_name, rank, dimsizes, data_type,nsds_attr)

if ( sds_name(1:7) .ne. 'SW_AER_') cycle
if (print_diag) print'(I4,I2,3x,a40,7i6)',i,rank,sds_name, dimsizes(1:rank)

if ( trim(sds_name) == 'SW_AER_EXT') then
ALLOCATE ( sw_aer%EXT( sw_misc%NAER_RH, sw_misc%NSWBANDS,sw_misc%NAER_TYP ) ,STAT=ierr)
status = sfrdata(sds_id,(/0,0,0/) ,(/1,1,1/),(/sw_misc%NAER_RH, sw_misc%NSWBANDS, sw_misc%NAER_TYP /), sw_aer%EXT)
endif

if ( trim(sds_name) == 'SW_AER_ASY') then
ALLOCATE ( sw_aer%ASY( sw_misc%NAER_RH, sw_misc%NSWBANDS,sw_misc%NAER_TYP ) ,STAT=ierr)
status = sfrdata(sds_id,(/0,0,0/) ,(/1,1,1/),(/sw_misc%NAER_RH, sw_misc%NSWBANDS, sw_misc%NAER_TYP /), sw_aer%ASY)
endif

if ( trim(sds_name) == 'SW_AER_SSA') then
ALLOCATE ( sw_aer%SSA( sw_misc%NAER_RH, sw_misc%NSWBANDS,sw_misc%NAER_TYP ) ,STAT=ierr)
status = sfrdata(sds_id,(/0,0,0/) ,(/1,1,1/),(/sw_misc%NAER_RH, sw_misc%NSWBANDS, sw_misc%NAER_TYP /), sw_aer%SSA)
endif
if (status .ne. 0 ) STOP 'read_flex_sw_aer 1'
status = sfendacc(sds_id)
if (status .ne. 0 ) STOP 'read_flex_sw_aer 2'

enddo

!status = sfend(id)

end subroutine read_flex_sw_aer

!============================================================

!==========================================================
subroutine read_flex_lw_aer
IMPLICIT NONE

integer i,ierr

do i = 1,nsds
sds_id  = sfselect(id, i-1)
status  = sfginfo(sds_id , sds_name, rank, dimsizes, data_type,nsds_attr)
if ( sds_name(1:7) .ne. 'LW_AER_') cycle
if (print_diag) print'(I4,I2,3x,a40,7i6)',i,rank,sds_name, dimsizes(1:rank)

if ( trim(sds_name) == 'LW_AER_EXT') then
ALLOCATE ( lw_aer%EXT( lw_misc%NAER_RH, lw_misc%nlwbands,lw_misc%NAER_TYP ) ,STAT=ierr)
status = sfrdata(sds_id,(/0,0,0/) ,(/1,1,1/),(/lw_misc%NAER_RH, lw_misc%nlwbands, lw_misc%NAER_TYP /), lw_aer%EXT)
endif

if ( trim(sds_name) == 'LW_AER_ASY') then
ALLOCATE ( lw_aer%ASY( lw_misc%NAER_RH, lw_misc%nlwbands,lw_misc%NAER_TYP ) ,STAT=ierr)
status = sfrdata(sds_id,(/0,0,0/) ,(/1,1,1/),(/lw_misc%NAER_RH, lw_misc%nlwbands, lw_misc%NAER_TYP /), lw_aer%ASY)
endif

if ( trim(sds_name) == 'LW_AER_SSA') then
ALLOCATE ( lw_aer%SSA( lw_misc%NAER_RH, lw_misc%nlwbands,lw_misc%NAER_TYP ) ,STAT=ierr)
status = sfrdata(sds_id,(/0,0,0/) ,(/1,1,1/),(/lw_misc%NAER_RH, lw_misc%nlwbands, lw_misc%NAER_TYP /), lw_aer%SSA)
endif
if (status .ne. 0 ) STOP 'read_flex_lw_aer 1'
status = sfendacc(sds_id)
if (status .ne. 0 ) STOP 'read_flex_lw_aer 2'
enddo


end subroutine read_flex_lw_aer

!==========================================================




subroutine read_flex_sw_zjin
IMPLICIT NONE

integer i,ierr


do i = 1,nsds
sds_id  = sfselect(id, i-1)
status  = sfginfo(sds_id , sds_name, rank, dimsizes, data_type,nsds_attr)

if (sds_name(1:8) == 'SW_ZJIN_') then
if (print_diag) print'(I4,I2,3x,a40,7i6)',i,rank,sds_name, dimsizes(1:rank)

if (trim(sds_name) == 'SW_ZJIN_OC_CHLOR')  status = sfrdata(sds_id,(/0/),(/1/),(/5/),sw_zjin%OC_CHLOR)
if (trim(sds_name) == 'SW_ZJIN_OC_WIND')   status = sfrdata(sds_id,(/0/),(/1/),(/7/),sw_zjin%OC_WIND)
if (trim(sds_name) == 'SW_ZJIN_OC_COSSZA') status = sfrdata(sds_id,(/0/),(/1/),(/15/),sw_zjin%OC_COSSZA)
if (trim(sds_name) == 'SW_ZJIN_OC_TAU')    status = sfrdata(sds_id,(/0/),(/1/),(/16/),sw_zjin%OC_TAU)

if (trim(sds_name) == 'SW_ZJIN_SN_SOOT')   status = sfrdata(sds_id,(/0/),(/1/),(/4/),sw_zjin%SN_SOOT)
if (trim(sds_name) == 'SW_ZJIN_SN_GRAINSZ')status = sfrdata(sds_id,(/0/),(/1/),(/6/),sw_zjin%SN_GRAINSZ)
if (trim(sds_name) == 'SW_ZJIN_SN_COSSZA') status = sfrdata(sds_id,(/0/),(/1/),(/13/),sw_zjin%SN_COSSZA)
if (trim(sds_name) == 'SW_ZJIN_SN_TAU')    status = sfrdata(sds_id,(/0/),(/1/),(/11/),sw_zjin%SN_TAU)

if (trim(sds_name) == 'SW_ZJIN_IC_COSSZA') status = sfrdata(sds_id,(/0/),(/1/),(/11/),sw_zjin%IC_COSSZA)
if (trim(sds_name) == 'SW_ZJIN_IC_TAU')    status = sfrdata(sds_id,(/0/),(/1/),(/11/),sw_zjin%IC_TAU)
if (trim(sds_name) == 'SW_ZJIN_IC_TK')     status = sfrdata(sds_id,(/0/),(/1/),(/2/),sw_zjin%IC_TK)
if (trim(sds_name) == 'SW_ZJIN_IC_AGE')    status = sfrdata(sds_id,(/0/),(/1/),(/2/),sw_zjin%IC_AGE)

if (trim(sds_name) == 'SW_ZJIN_OCEAN_TABLE') then
ALLOCATE ( sw_zjin%OCEAN_TABLE( 5,7,15,16 ,sw_misc%NSWBANDS ) ,STAT=ierr)
status = sfrdata(sds_id,(/0,0,0,0,0/),(/1,1,1,1,1/),(/5,7,15,16,sw_misc%NSWBANDS/),sw_zjin%OCEAN_TABLE)
endif

if (trim(sds_name) == 'SW_ZJIN_SNOW_TABLE') then
ALLOCATE ( sw_zjin%SNOW_TABLE( 4,6,13,11,sw_misc%NSWBANDS ) ,STAT=ierr)
status = sfrdata(sds_id,(/0,0,0,0,0/),(/1,1,1,1,1/),(/4,6,13,11,sw_misc%NSWBANDS/),sw_zjin%SNOW_TABLE)
endif

if (trim(sds_name) == 'SW_ZJIN_ICE_TABLE') then
ALLOCATE ( sw_zjin%ICE_TABLE( 11,11,2,2,sw_misc%NSWBANDS ) ,STAT=ierr)
status = sfrdata(sds_id,(/0,0,0,0,0/),(/1,1,1,1,1/),(/11,11,2,2,sw_misc%NSWBANDS/),sw_zjin%ICE_TABLE)
endif
if (status .ne. 0 ) STOP 'read_flex_sw_zjin 1'
status = sfendacc(sds_id)
if (status .ne. 0 ) STOP 'read_flex_sw_zjin 2'
endif !SW_ZJIN_


enddo


end subroutine read_flex_sw_zjin

!==========================================================
subroutine read_flex_sw_huwat
IMPLICIT NONE

integer i,ierr

do i = 1,nsds
sds_id  = sfselect(id, i-1)
status  = sfginfo(sds_id , sds_name, rank, dimsizes, data_type,nsds_attr)
if (sds_name(1:9) .ne. 'SW_HUWAT_') cycle
if (print_diag) print'(I4,I2,3x,a40,7i6)',i,rank,sds_name, dimsizes(1:rank)

if ( trim(sds_name) == 'SW_HUWAT_RE') then
ALLOCATE ( sw_hu%RE( dimsizes(1),dimsizes(2) ) ,STAT=ierr)
status = sfrdata(sds_id,(/0,0/) ,(/1,1/), dimsizes(1:rank), sw_hu%RE)
endif

if ( trim(sds_name) == 'SW_HUWAT_BETA') then
ALLOCATE ( sw_hu%BETA( dimsizes(1),dimsizes(2) ) ,STAT=ierr)
status = sfrdata(sds_id,(/0,0/) ,(/1,1/), dimsizes(1:rank), sw_hu%BETA)
endif

if ( trim(sds_name) == 'SW_HUWAT_OMSSA') then
ALLOCATE ( sw_hu%OMSSA( dimsizes(1),dimsizes(2) ) ,STAT=ierr)
status = sfrdata(sds_id,(/0,0/) ,(/1,1/), dimsizes(1:rank), sw_hu%OMSSA)
endif

if ( trim(sds_name) == 'SW_HUWAT_ASY') then
ALLOCATE ( sw_hu%ASY( dimsizes(1),dimsizes(2) ) ,STAT=ierr)
status = sfrdata(sds_id,(/0,0/) ,(/1,1/), dimsizes(1:rank), sw_hu%ASY)
endif

!(v7)(02/26/2025)
if ( trim(sds_name) == 'SW_HUWAT_PF') then
ALLOCATE ( sw_hu%PF( dimsizes(1),dimsizes(2) ,dimsizes(3)) ,STAT=ierr)
status = sfrdata(sds_id,(/0,0,0/) ,(/1,1,1/), dimsizes(1:rank), sw_hu%PF)
!print*,'sw_hu%PF',dimsizes(1:rank)
!pause
endif

if (status .ne. 0 ) STOP 'read_flex_sw_huwat 1'
status = sfendacc(sds_id)
if (status .ne. 0 ) STOP 'read_flex_sw_huwat 2'
enddo

!status = sfend(id)

end subroutine read_flex_sw_huwat
!============================================================
!==========================================================
subroutine read_flex_sw_pyice
IMPLICIT NONE

integer i,ierr

do i = 1,nsds
sds_id  = sfselect(id, i-1)
status  = sfginfo(sds_id , sds_name, rank, dimsizes, data_type,nsds_attr)
if (sds_name(1:9) .ne. 'SW_PYICE_') cycle
if (print_diag) print'(I4,I2,3x,a40,7i6)',i,rank,sds_name, dimsizes(1:rank)

if ( trim(sds_name) == 'SW_PYICE_DE') then
ALLOCATE ( sw_py%DE( dimsizes(1),dimsizes(2) ,dimsizes(3)) ,STAT=ierr)
status = sfrdata(sds_id,(/0,0,0/) ,(/1,1,1/), dimsizes(1:rank), sw_py%DE)
endif

if ( trim(sds_name) == 'SW_PYICE_EXT') then
ALLOCATE ( sw_py%EXT( dimsizes(1),dimsizes(2) ,dimsizes(3)) ,STAT=ierr)
status = sfrdata(sds_id,(/0,0,0/) ,(/1,1,1/), dimsizes(1:rank), sw_py%EXT)
endif

if ( trim(sds_name) == 'SW_PYICE_SSA') then
ALLOCATE ( sw_py%SSA( dimsizes(1),dimsizes(2),dimsizes(3) ) ,STAT=ierr)
status = sfrdata(sds_id,(/0,0,0/) ,(/1,1,1/), dimsizes(1:rank), sw_py%SSA)

endif
if ( trim(sds_name) == 'SW_PYICE_ASY') then
ALLOCATE ( sw_py%ASY( dimsizes(1),dimsizes(2) ,dimsizes(3)) ,STAT=ierr)
status = sfrdata(sds_id,(/0,0,0/) ,(/1,1,1/), dimsizes(1:rank), sw_py%ASY)
endif

!(v7)(02/26/2025)
if ( trim(sds_name) == 'SW_PYICE_PF') then
ALLOCATE ( sw_py%PF( dimsizes(1),dimsizes(2) ,dimsizes(3),dimsizes(4)) ,STAT=ierr)
status = sfrdata(sds_id,(/0,0,0,0/) ,(/1,1,1,1/), dimsizes(1:rank), sw_py%PF)
!print*,'sw_py%PF',dimsizes(1:rank)
!pause
endif

if (status .ne. 0 ) STOP 'read_flex_sw_pyice 1'
status = sfendacc(sds_id)
if (status .ne. 0 ) STOP 'read_flex_sw_pyice 2'
enddo

end subroutine read_flex_sw_pyice

!==========================================================
subroutine read_flex_lw_huwat
IMPLICIT NONE

integer i,ierr

do i = 1,nsds
sds_id  = sfselect(id, i-1)
status  = sfginfo(sds_id , sds_name, rank, dimsizes, data_type,nsds_attr)
if ( sds_name(1:9) .ne. 'LW_HUWAT_') cycle
if (print_diag) print'(I4,I2,3x,a40,7i6)',i,rank,sds_name, dimsizes(1:rank)

if ( trim(sds_name) == 'LW_HUWAT_RE') then
ALLOCATE ( lw_hu%RE( dimsizes(1),dimsizes(2) ) ,STAT=ierr)
status = sfrdata(sds_id,(/0,0/) ,(/1,1/), dimsizes(1:rank), lw_hu%RE)
endif

if ( trim(sds_name) == 'LW_HUWAT_BETA') then
ALLOCATE ( lw_hu%BETA( dimsizes(1),dimsizes(2) ) ,STAT=ierr)
status = sfrdata(sds_id,(/0,0/) ,(/1,1/), dimsizes(1:rank), lw_hu%BETA)
endif

if ( trim(sds_name) == 'LW_HUWAT_OMSSA') then
ALLOCATE ( lw_hu%OMSSA( dimsizes(1),dimsizes(2) ) ,STAT=ierr)
status = sfrdata(sds_id,(/0,0/) ,(/1,1/), dimsizes(1:rank), lw_hu%OMSSA)
endif

if ( trim(sds_name) == 'LW_HUWAT_ASY') then
ALLOCATE ( lw_hu%ASY( dimsizes(1),dimsizes(2) ) ,STAT=ierr)
status = sfrdata(sds_id,(/0,0/) ,(/1,1/), dimsizes(1:rank), lw_hu%ASY)
endif

!(v7)(02/26/2025)
if ( trim(sds_name) == 'LW_HUWAT_PF') then
ALLOCATE ( lw_hu%PF( dimsizes(1),dimsizes(2),dimsizes(3) ) ,STAT=ierr)
status = sfrdata(sds_id,(/0,0,0/) ,(/1,1,1/), dimsizes(1:rank), lw_hu%PF)
!print*,'lw_hu%PF',dimsizes(1:rank)
!pause
endif


if (status .ne. 0 ) STOP 'read_flex_lw_aer 1'
status = sfendacc(sds_id)
if (status .ne. 0 ) STOP 'read_flex_lw_aer 2'
enddo





end subroutine read_flex_lw_huwat
!============================================================
!==========================================================
subroutine read_flex_lw_pyice
IMPLICIT NONE

integer i,ierr

do i = 1,nsds
sds_id  = sfselect(id, i-1)
status  = sfginfo(sds_id , sds_name, rank, dimsizes, data_type,nsds_attr)
if (sds_name(1:9) .ne. 'LW_PYICE_') cycle

if (print_diag) print'(I4,I2,3x,a40,7i6)',i,rank,sds_name, dimsizes(1:rank)

if ( trim(sds_name) == 'LW_PYICE_DE') then
ALLOCATE ( lw_py%DE( dimsizes(1),dimsizes(2) ,dimsizes(3)) ,STAT=ierr)
status = sfrdata(sds_id,(/0,0,0/) ,(/1,1,1/), dimsizes(1:rank), lw_py%DE)
endif

if ( trim(sds_name) == 'LW_PYICE_EXT') then
ALLOCATE ( lw_py%EXT( dimsizes(1),dimsizes(2) ,dimsizes(3)) ,STAT=ierr)
status = sfrdata(sds_id,(/0,0,0/) ,(/1,1,1/), dimsizes(1:rank), lw_py%EXT)
endif

if ( trim(sds_name) == 'LW_PYICE_SSA') then
ALLOCATE ( lw_py%SSA( dimsizes(1),dimsizes(2),dimsizes(3) ) ,STAT=ierr)
status = sfrdata(sds_id,(/0,0,0/) ,(/1,1,1/), dimsizes(1:rank), lw_py%SSA)
endif

if ( trim(sds_name) == 'LW_PYICE_ASY') then
ALLOCATE ( lw_py%ASY( dimsizes(1),dimsizes(2) ,dimsizes(3)) ,STAT=ierr)
status = sfrdata(sds_id,(/0,0,0/) ,(/1,1,1/), dimsizes(1:rank), lw_py%ASY)
endif

!(v7)(02/26/2025)
if ( trim(sds_name) == 'LW_PYICE_PF') then
ALLOCATE ( lw_py%PF( dimsizes(1),dimsizes(2) ,dimsizes(3),dimsizes(4)) ,STAT=ierr)
status = sfrdata(sds_id,(/0,0,0,0/) ,(/1,1,1,1/), dimsizes(1:rank), lw_py%PF)
!print*,'lw_hu%PF',dimsizes(1:rank)
!pause
endif

if (status .ne. 0 ) STOP 'read_lw_flex_pyice 1'
status = sfendacc(sds_id)
if (status .ne. 0 ) STOP 'read_lw_flex_pyice 2'
enddo


end subroutine read_flex_lw_pyice
!============================================================
!==========================================================
subroutine read_spec_data
IMPLICIT NONE
integer i,ierr
integer nswbands,nlwbands,nIGBP

nIGBP=20

do i = 1,nsds
sds_id  = sfselect(id, i-1)
status  = sfginfo(sds_id , sds_name, rank, dimsizes, data_type,nsds_attr)

if ( trim(sds_name) == 'SW_MISC_NSWBANDS') status = sfrdata(sds_id,(/0/) ,(/1/),(/1/), nswbands)
if ( trim(sds_name) == 'LW_MISC_NLWBANDS') status = sfrdata(sds_id,(/0/) ,(/1/),(/1/), nlwbands)


if ( sds_name(1:7) .ne. 'SW_SPEC' .and. sds_name(1:7) .ne. 'LW_SPEC') cycle

if ( trim(sds_name) == 'SW_SPEC_SWDN_NPW') status = sfrdata(sds_id,(/0/) ,(/1/),(/1/), spec_data%NPW)
if ( trim(sds_name) == 'SW_SPEC_SWDN_NSFC') status = sfrdata(sds_id,(/0/) ,(/1/),(/1/), spec_data%NSFC)
if ( trim(sds_name) == 'SW_SPEC_SWDN_NMU') status = sfrdata(sds_id,(/0/) ,(/1/),(/1/), spec_data%NMU)


if ( trim(sds_name) == 'SW_SPEC_SWDN_PW') then
 ALLOCATE ( spec_data%PW(dimsizes(1)))!npw
 status = sfrdata(sds_id,(/0/) ,(/1/),(/dimsizes(1)/),spec_data%PW)
!print*,'SW_SPEC_SWDN_PW',spec_data%PW
endif

if ( trim(sds_name) == 'SW_SPEC_SWDN_MU') then
 ALLOCATE ( spec_data%MU(dimsizes(1))) !nmu
 status = sfrdata(sds_id,(/0/) ,(/1/),(/dimsizes(1)/),spec_data%MU)
!print*,'SW_SPEC_SWDN_MU',spec_data%MU
endif

if ( trim(sds_name) == 'SW_SPEC_SWDN_SWDN_TABLE') then
 ALLOCATE ( spec_data%SWDN(dimsizes(1),dimsizes(2),dimsizes(3),dimsizes(4)) )!nswbands,nPW,nSFC,nmu
 status = sfrdata(sds_id,(/0,0,0,0/) ,(/1,1,1,1/),(/dimsizes(1),dimsizes(2),dimsizes(3),dimsizes(4)/),spec_data%SWDN)
!print*,'dim of  SW_SPEC_SWDN_SWDN_TABLE',dimsizes(1:4)
!print*,'SW_SPEC_SWDN_SWDN_TABLE',spec_data%SWDN(:,1,1,1)
endif
if ( trim(sds_name) == 'SW_SPEC_SWDN_IGBP_TO_SFC_IDX') then
 ALLOCATE ( spec_data%IGBP_to_SFC_idx(dimsizes(1))) !nIGBP
 status = sfrdata(sds_id,(/0/) ,(/1/),(/dimsizes(1)/),spec_data%IGBP_to_SFC_idx)
!print*,'SW_SPEC_SWDN_IGBP_TO_SFC_IDX',spec_data%IGBP_to_SFC_idx
endif

if ( trim(sds_name) == 'SW_SPEC_ALB_IGBP_ALB_TABLE') then
 ALLOCATE ( spec_data%Spec_IGBP_alb(dimsizes(1),dimsizes(2)) ) !nswbands,nIGBP
 status = sfrdata(sds_id,(/0,0/) ,(/1,1/),(/dimsizes(1),dimsizes(2)/),spec_data%Spec_IGBP_alb)
!print*,'SW_SPEC_ALB_IGBP_ALB_TABLE',spec_data%Spec_IGBP_alb(:,1)
!print*,'SW_SPEC_ALB_IGBP_ALB_TABLE',spec_data%Spec_IGBP_alb(:,20)
endif

if (trim(sds_name) == 'LW_SPEC_EMIS_IGBP_EMIS_TABLE') then
 ALLOCATE ( spec_data%Spec_IGBP_emis(dimsizes(1),dimsizes(2)) ) !nlwbands,nIGBP
 status = sfrdata(sds_id,(/0,0/) ,(/1,1/),(/dimsizes(1),dimsizes(2)/),spec_data%Spec_IGBP_emis)
!print*,'LW_SPEC_EMIS_IGBP_EMIS_TABLE',spec_data%Spec_IGBP_emis(:,1)
!print*,'LW_SPEC_EMIS_IGBP_EMIS_TABLE',spec_data%Spec_IGBP_emis(:,20)
endif

enddo!sds

!pause
end subroutine read_spec_data

!============================================================


subroutine print_SW_flex_config
integer ib,ig,ityp
!----SW MISC
print'(a20,20ES9.2)','sw_misc%H2O_CM1 :',sw_misc%H2O_CM1
print'(a20,11F9.1)' ,'sw_misc%T_K     :',sw_misc%T_K
print'(a20,17F9.3)' ,'sw_misc%P_MB    :',sw_misc%P_MB
print'(a20,(17E9.1,/),2(15x,17E9.1,/))' ,'sw_misc%O3_MMR   :',sw_misc%O3_MMR
print'(a20,(17F9.1,/),2(15x,17F9.1,/) )' ,'sw_misc%CO2_PPMV :',sw_misc%CO2_PPMV

print'(a20,I3)'   ,'sw_misc%NSWBANDS:',sw_misc%NSWBANDS
print'(a20,I3)'   ,'sw_misc%NAER_TYP:',sw_misc%NAER_TYP
print'(a20,I3)'   ,'sw_misc%NAER_RH :',sw_misc%NAER_RH
print'(a20,I3)'   ,'sw_misc%NWAT_RE :',sw_misc%NWAT_RE
print'(a20,I3)'   ,'swmisc%NICE_DE :',sw_misc%NICE_DE
print'(a20,I3)'   ,'swmisc%NICE_TYP:',sw_misc%NICE_TYP

print*,'sw_misc%BND_WN:'
print'(60F8.0)',sw_misc%BND_WN(1,:)
print'(60F8.0)',sw_misc%BND_WN(2,:)
print*,'sw_misc%BND_UM:'

print'(60F8.3)',sw_misc%BND_UM(1,:)
print'(60F8.3)',sw_misc%BND_UM(2,:)


print'(a15,F8.2)','sw_misc%SOLCON  :',sw_misc%SOLCON
!----SW Bands
print*,'sw_bands%TOA_INSOL'
print'(60F8.3)',sw_bands%TOA_INSOL

print*,'sw_bands%RAYLEIGH'
print'(60ES8.1)',sw_bands%RAYLEIGH


print*,'sw_bands%NGQ'
print'(60I5)',sw_bands%NGQ


print*,'sw_bands%WGTS'
do ib=1,sw_misc%NSWBANDS
!print'(I3,11F8.3)',ib,sw_bands%WGTS(1:sw_bands%NGQ(ib),ib)
 print'(I3,100F8.3)',ib,sw_bands%WGTS(1:sw_bands%NGQ(ib),ib)
enddo

print*,'sw_bands%TABLE_TYPE'
do ib=1,sw_misc%NSWBANDS
print'(I3,I4)',ib,sw_bands%TABLE_TYPE(ib)
enddo

print*,'sw_bands%TPOP'
do ib=1,sw_misc%NSWBANDS
print'(I3,2x,6I4)',ib,sw_bands%TPOP(1:5,ib)
enddo


if ( print_tbl) then
 print*,'sw_bands%TBL'
 do ib=1,sw_misc%NSWBANDS
  print*,'Band:',ib
  do ig = 1,sw_bands%NGQ(ib)
   print*,'Band/Gq:',ib,ig
print'(14es9.2)',sw_bands%TBL(1:sw_bands%tpop(1,ib) ,1:sw_bands%tpop(2,ib),1:sw_bands%tpop(3,ib),&
                              1:sw_bands%tpop(4,ib),1:sw_bands%tpop(5,ib),ig,ib)
  enddo
 enddo
endif




if (print_aer) then
do ityp=1,sw_misc%NAER_TYP
 print*,'sw_aer%EXT:',ityp
 print'(8f8.2)',sw_aer%EXT(1:sw_misc%NAER_RH,1:sw_misc%NSWBANDS,ityp)
enddo


do ityp=1,sw_misc%NAER_TYP
 print*,'sw_aer%ASY:',ityp
 print'(8f8.2)',sw_aer%ASY(1:sw_misc%NAER_RH,1:sw_misc%NSWBANDS,ityp)
enddo

do ityp=1,sw_misc%NAER_TYP
 print*,'sw_aer%SSA:',ityp
 print'(8f8.2)',sw_aer%SSA(1:sw_misc%NAER_RH,1:sw_misc%NSWBANDS,ityp)
enddo
endif

if (print_jin) then
 print*,'sw_zjin%OCEAN_TABLE: cossza , band '
 do ib =1,sw_misc%NSWBANDS

 print'(15f6.3)', sw_zjin%ocean_table(1,1,1:15,1, ib)
 enddo

print'(A15,25f6.1)',' sw_zjin%oc_chlor' , sw_zjin%oc_chlor
print'(A15,25f6.1)','  sw_zjin%oc_wind' , sw_zjin%oc_wind
print'(A15,25f6.2)','sw_zjin%oc_cossza' , sw_zjin%oc_cossza
print'(A15,25f6.2)','   sw_zjin%oc_tau' , sw_zjin%oc_tau

print'(A15,25f6.1)','   sw_zjin%sn_soot' , sw_zjin%SN_SOOT
print'(A15,25f6.0)','sw_zjin%sn_grainsz' , sw_zjin%SN_GRAINSZ
print'(A15,25f6.2)',' sw_zjin%sn_cossza' , sw_zjin%sn_cossza
print'(A15,25f6.2)','    sw_zjin%sn_tau' , sw_zjin%sn_tau

print'(A15,25f6.2)',' sw_zjin%ic_cossza' , sw_zjin%ic_cossza
print'(A15,25f6.2)','    sw_zjin%ic_tau' , sw_zjin%ic_tau
print'(A15,25f6.1)','     sw_zjin%ic_tk' , sw_zjin%IC_TK
print'(A15,25f6.0)','    sw_zjin%ic_Age' , sw_zjin%IC_AGE
endif

if (print_hu) then
print*,'sw_hu: Re(micron)'
print'(38f6.0)' ,sw_hu%re
print*,'sw_hu Beta/Lwc'
print'(38f6.0)' ,sw_hu%beta
print*,'sw_hu: 1.0-SSA'
print'(38e8.1)' ,sw_hu%omssa
print*,'sw_hu: ASY'
print'(38f6.3)' ,sw_hu%ASY
endif


if (print_py) then
print*,'sw_py: De(micron)'
print'(150f6.0)' ,sw_py%de
print*,'sw_py EXT'
print'(150f6.0)' ,sw_py%EXT
print*,'sw_py: SSA'
print'(150f6.3)' ,sw_py%ssa
print*,'sw_py: ASY'
print'(150f6.3)' ,sw_py%ASY
endif


end subroutine print_SW_flex_config
!========================================================================
subroutine print_LW_flex_config
integer ib,ig,ityp

print'(a15,20ES9.2)','lw_misc%H2O_CM1 :',lw_misc%H2O_CM1
print'(a15,11F9.1)' ,'lw_misc%T_K     :',lw_misc%T_K
print'(a15,17F9.3)' ,'lw_misc%P_MB    :',lw_misc%P_MB
print'(a15,(17E9.1,/),2(15x,17F9.2,/))' ,'lw_misc%O3_PPMV   :',lw_misc%O3_PPMV
print'(a15,(17F9.1,/),2(15x,17F9.2,/) )' ,'lw_misc%CO2_PPMV :',lw_misc%CO2_PPMV
print'(a15,(17F9.1,/),2(15x,17F9.2,/) )' ,'lw_misc%CH4_PPMV :',lw_misc%CH4_PPMV

print'(a15,I3)'   ,'lw_misc%nlwbands:',lw_misc%nlwbands
print'(a15,I3)'   ,'lw_misc%NAER_TYP:',lw_misc%NAER_TYP
print'(a15,I3)'   ,'lw_misc%NAER_RH :',lw_misc%NAER_RH
print'(a15,I3)'   ,'lw_misc%NWAT_RE :',lw_misc%NWAT_RE
print'(a15,I3)'   ,'lw_misc%NICE_DE :',lw_misc%NICE_DE
print'(a15,I3)'   ,'lw_misc%NICE_TYP:',lw_misc%NICE_TYP


print*,'lw_misc%BND_WN:'
print'(60F8.0)',lw_misc%BND_WN(1,:)
print'(60F8.0)',lw_misc%BND_WN(2,:)
print*,'lw_misc%BND_UM:'

print'(60F8.3)',lw_misc%BND_UM(1,:)
print'(60F8.3)',lw_misc%BND_UM(2,:)


print'(a15,F8.2)','lw_misc%SOLCON  :',lw_misc%SOLCON



!----Bands
print*,'lw_bands%TOA_INSOL'
print'(60F8.3)',lw_bands%TOA_INSOL

print*,'lw_bands%RAYLEIGH'
print'(60ES8.1)',lw_bands%RAYLEIGH


print*,'lw_bands%NGQ'
print'(60I5)',lw_bands%NGQ


print*,'lw_bands%WGTS'
do ib=1,lw_misc%nlwbands
print'(I3,50F8.3)',ib,lw_bands%WGTS(1:lw_bands%NGQ(ib),ib)
enddo

print*,'lw_bands%TABLE_TYPE'
do ib=1,lw_misc%nlwbands
if ( lw_bands%TABLE_TYPE(ib) <= 1  )print'(I3,I4)',ib,lw_bands%TABLE_TYPE(ib)
if ( lw_bands%TABLE_TYPE(ib) == 2 ) print'(I3,I4,3(17f8.1,/))',ib,lw_bands%TABLE_TYPE(ib), lw_misc%O3_PPMV
if ( lw_bands%TABLE_TYPE(ib) == 3 ) print'(I3,I4,20f8.1)',ib,lw_bands%TABLE_TYPE(ib), lw_misc%CO2_PPMV
if ( lw_bands%TABLE_TYPE(ib) == 4 ) print'(I3,I4,3(17f8.1,/))',ib,lw_bands%TABLE_TYPE(ib), lw_misc%CH4_PPMV
enddo

print*,'lw_bands%TPOP'
do ib=1,lw_misc%nlwbands
print'(I3,2x,6I4)',ib,lw_bands%TPOP(1:6,ib)
enddo




print*,'lw_bands%PLANCK'
do ib=1,lw_misc%nlwbands
print'(I3,2x,11F8.2)',ib,lw_bands%PLANCK(1:lw_bands%tpop(2,1),ib)
enddo




if ( print_tbl) then
print*,'lw_bands%TBL'
do ib=1,lw_misc%nlwbands
print*,'Band:',ib
do ig = 1,lw_bands%NGQ(ib)
print*,'Band/Gq:',ib,ig
print'(13es9.2)',lw_bands%TBL(1:lw_bands%tpop(1,ib) ,1:lw_bands%tpop(2,ib),1:lw_bands%tpop(3,ib),1:lw_bands%tpop(4,ib),ig,ib)
enddo

enddo
endif

if (print_aer) then
do ityp=1,lw_misc%NAER_TYP
print*,'lw_aer%EXT:',ityp
print'(8f8.2)',lw_aer%EXT(1:lw_misc%NAER_RH,1:lw_misc%nlwbands,ityp)
enddo


do ityp=1,lw_misc%NAER_TYP
print*,'lw_aer%ASY:',ityp
print'(8f8.2)',lw_aer%ASY(1:lw_misc%NAER_RH,1:lw_misc%nlwbands,ityp)
enddo

do ityp=1,lw_misc%NAER_TYP
print*,'lw_aer%SSA:',ityp
print'(8f8.2)',lw_aer%SSA(1:lw_misc%NAER_RH,1:lw_misc%nlwbands,ityp)
enddo
endif



if (print_hu) then
print*,'LW_HU: Re(micron)'
print'(38f6.0)' ,lw_hu%re
print*,'LW_HU Beta/Lwc'
print'(38f6.0)' ,lw_hu%beta
print*,'LW_HU: 1.0-SSA'
print'(38e8.1)' ,lw_hu%omssa
print*,'LW_HU: ASY'
print'(38f6.3)' ,lw_hu%ASY
endif


if (print_py) then
print*,'LW_PY: De(micron)'
print'(150f6.0)' ,LW_py%de
print*,'LW_PY EXT'
print'(150f6.0)' ,LW_py%EXT
print*,'LW_PY: SSA'
print'(150f6.3)' ,LW_py%ssa
print*,'LW_PY: ASY'
print'(150f6.3)' ,LW_py%ASY
endif

end subroutine print_LW_flex_config
!============================================================
subroutine open_config_file

call getenv('FF_CONFIG_FILE' ,config_file)
 if (print_diag) print*,'Config_file::',trim(config_file)


if (print_diag) print*,'OPEN Config_File:',trim(config_file)

id = sfstart( config_file, DFACC_RDONLY)
if (print_diag) print*,'Config_file ID:',id
if ( id == -1) stop ' FNF: ConFig_FIle'
status = sffinfo(id, nsds, nglobal_attr)

if (print_diag)  print*,'NSDS:',nsds

end subroutine open_config_file

!============================================================
subroutine close_config_file

status = sfend(id)

if (status .ne. 0 ) STOP 'Error:close_CONFIG_FILE'
if (print_diag) print*,'CLOSED Config_File::',trim(config_file)
end subroutine close_config_file

!============================================================
SUBROUTINE READ_Flex_Configration

call open_config_file

  call read_sw_flex_misc
   call read_flex_sw_bands
   call read_flex_sw_aer
   call read_flex_sw_zjin
   call read_flex_sw_huwat
   call read_flex_sw_pyice

    if (print_diag) call PRINT_SW_flex_config

 call read_lw_flex_misc
  call read_flex_lw_bands
  call read_flex_lw_aer
  call read_flex_lw_huwat
  call read_flex_lw_pyice

   if (print_diag) call PRINT_LW_flex_config


  call read_spec_data !added (04/19/2025)

call close_config_file

!SHH remove Jan2024
!call table_rescale



END SUBROUTINE READ_Flex_Configration

!============================================================
subroutine table_rescale
integer :: ib,ig ,iq
print*,'TABLE RESCALE'
!----SW MISC
print'(a20,20ES9.2)','sw_misc%H2O_CM1 :',sw_misc%H2O_CM1
print'(a20,11F9.1)' ,'sw_misc%T_K     :',sw_misc%T_K
print'(a20,17F9.3)' ,'sw_misc%P_MB    :',sw_misc%P_MB



! extinction m-1 into abs xsec cm^2 mol-1

print*,'sw_bands%TBL'
 do ib=1,sw_misc%NSWBANDS
if(sw_bands%TABLE_TYPE(ib) .ne. 11 ) then 
  print*,'Band:',ib
  do ig = 1,sw_bands%NGQ(ib)

   do iq= 1,sw_bands%tpop(1,ib)

!     sw_bands%TBL(iq ,1:sw_bands%tpop(2,ib),1:sw_bands%tpop(3,ib),&
!                              1:sw_bands%tpop(4,ib),1:sw_bands%tpop(5,ib),ig,ib) &
!   = sw_bands%TBL(iq ,1:sw_bands%tpop(2,ib),1:sw_bands%tpop(3,ib),&
!                              1:sw_bands%tpop(4,ib),1:sw_bands%tpop(5,ib),ig,ib) /(sw_misc%H2O_CM1(iq)*100.)
 
!      sw_bands%TBL(iq ,1:sw_bands%tpop(2,ib),1:sw_bands%tpop(3,ib),&
!                              1:sw_bands%tpop(4,ib),1:sw_bands%tpop(5,ib),ig,ib) &
!     = alog(sw_bands%TBL(iq ,1:sw_bands%tpop(2,ib),1:sw_bands%tpop(3,ib),&
!                              1:sw_bands%tpop(4,ib),1:sw_bands%tpop(5,ib),ig,ib))

   enddo





   print*,'Band/Gq:',ib,ig
print'(14es9.2)',sw_bands%TBL(1:sw_bands%tpop(1,ib) ,1:sw_bands%tpop(2,ib),1:sw_bands%tpop(3,ib),&
                              1:sw_bands%tpop(4,ib),1:sw_bands%tpop(5,ib),ig,ib)
  enddo
endif
 enddo



!stop 'here'
end subroutine table_rescale
!============================================================






End Module FLEX_CONFIGURATION_MODULE

!============================================================
!============================================================
!============================================================
subroutine test_config_file
 USE FLEX_CONFIGURATION_MODULE

 call getenv('FF_CONFIG_FILE' ,config_file)
 print*,'Config_file::',trim(config_file)

!print_diag=.true.

 call READ_Flex_Configration

end subroutine test_config_file
!===============================================================
!call test_config_file ; end
