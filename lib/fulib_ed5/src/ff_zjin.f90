MODULE ZJIN_FF_MODULE
USE flex_configuration_module ,only : sw_misc,sw_zjin,print_diag
USE generic_lut,ONLY : LT_TYPE,lut_guts,lut_init
TYPE ( LT_TYPE ),SAVE:: zjo
TYPE ( LT_TYPE ),SAVE:: zjs
TYPE ( LT_TYPE ),SAVE:: zji

TYPE JINALB
 sequence
 real u0
 real tau
 real wind   !OCEAN ONLY
 real chlor  !OCEAN ONLY
 real soot       !SNOW ONLY
 real snowradius !SNOW ONLY
 real tice    !ICE ONLY
 real aice    !ICE ONLY
 real ,pointer,dimension(:) :: specalb
 character*5 mode
END  TYPE

type (JINALB) jlut

 logical,save :: lzjlut = .false.
CONTAINS
!========================================================================
subroutine jin_all_luts
 if( .not. lzjlut ) call zjlut_init
 if ( jlut%mode == 'water') call get_zjin_water
 if ( jlut%mode == 'snow' ) call get_zjin_snow
 if ( jlut%mode == 'ice'  ) call get_zjin_ice

end subroutine jin_all_luts
!==============================================================
subroutine get_zjin_water!!(wind,chlor,u0,tau)

zjo%val(1)=  jlut%chlor     ! Chlorophyll
zjo%val(2)=  jlut%wind    ! Wind
zjo%val(3)=  jlut%u0    ! CosSol
zjo%val(4)=  jlut%tau    ! Tau

do ix = 1,sw_misc%nswbands
 zjo%val(5)=ix
 call lut_guts(zjo)
 jlut%specalb(ix) = zjo%result
enddo

end subroutine get_zjin_water
!!==============================================================
subroutine get_zjin_snow!(soot,snowradius,u0,tau)

zjs%val(1)= jlut%soot
zjs%val(2)= jlut%snowradius !um
zjs%val(3)= jlut%u0! COSSZA
zjs%val(4)= jlut%tau  ! TAU !CLEAR SKY

do ix = 1,sw_misc%nswbands
 zjs%val(5)=ix
 call lut_guts(zjs)
 jlut%specalb(ix) = zjs%result
enddo

end subroutine get_zjin_snow
!!==============================================================
subroutine get_zjin_ice! (u0,tau,tice,aice)

zji%val(1) =jlut%u0
zji%val(2) =jlut%tau
zji%val(3) =jlut%tice
zji%val(4) =jlut%aice

do ix = 1,sw_misc%nswbands
 zji%val(5)=ix
 call lut_guts(zji)
 jlut%specalb(ix) = zji%result
enddo

end subroutine get_zjin_ice
!----------------------------------------------------------------------------
!----------------------------------------------------------------------------
!========================================================================
subroutine zjlut_init
 integer ierr,ibx


 allocate ( jlut%specalb(sw_misc%nswbands) ,stat=ierr)

if(print_diag)  print*,'zjlut_init nswbands',sw_misc%nswbands
! OCEAN --------------------------------------------------

 zjo%nv=5
 zjo%mxn  = sw_misc%nswbands
 zjo%nrec = 5*7*15*16*sw_misc%nswbands

 call lut_init(zjo)

zjo%nva(1:zjo%nv) = (/5, 7, 15, 16,sw_misc%nswbands /)
 zjo%anodes(1:5 ,1) =sw_zjin%oc_chlor
 zjo%anodes(1:7 ,2) =sw_zjin%oc_wind
 zjo%anodes(1:15,3) =sw_zjin%oc_cossza
 zjo%anodes(1:16,4) =sw_zjin%oc_tau

 do ibx = 1,sw_misc%nswbands
  zjo%anodes(ibx,5) = ibx
 enddo

 zjo%itable = reshape(sw_zjin%OCEAN_TABLE,(/zjo%nrec/) )
!----------------------------------------------------------
! SNOW --------------------------------------------------

zjs%nv=5
zjs%mxn  = sw_misc%nswbands
zjs%nrec = 4*6*13*11*sw_misc%nswbands

call lut_init(zjs)

zjs%nva(1:zjs%nv) = (/4, 6, 13, 11,sw_misc%nswbands /)
zjs%anodes(1:4 ,1) = sw_zjin%sn_soot
zjs%anodes(1:6 ,2) = sw_zjin%sn_grainsz
zjs%anodes(1:13,3) = sw_zjin%sn_cossza
zjs%anodes(1:11,4) = sw_zjin%sn_tau

do ibx = 1,sw_misc%nswbands
 zjs%anodes(ibx,5) = ibx
enddo

zjs%itable = reshape(sw_zjin%SNOW_TABLE,(/zjs%nrec/) )
!----------------------------------------------------------
! ICE --------------------------------------------------

zji%nv=5
zji%mxn  = sw_misc%nswbands
zji%nrec = 11*11*2*2*sw_misc%nswbands

call lut_init(zji)

zji%nva(1:zji%nv) = (/11,11,2,2,sw_misc%nswbands /)

zji%anodes(1:11 ,1) = sw_zjin%ic_cossza
zji%anodes(1:11 ,2) = sw_zjin%ic_tau
zji%anodes(1:2  ,3) = sw_zjin%ic_Tk
zji%anodes(1:2  ,4) = sw_zjin%ic_age

do ibx = 1,sw_misc%nswbands
zji%anodes(ibx,5) = ibx
enddo

zji%itable = reshape(sw_zjin%ICE_TABLE,(/zji%nrec/) )
!----------------------------------------------------------

lzjlut=.true.

end subroutine zjlut_init


end MODULE ZJIN_FF_MODULE

