MODULE EM_MAP
!
!*****************************************************************************
!
! !F90
!
! !Name:
!   EM_MAP
!
! !Description:
!
!    Purpose - Read and process emissivity maps
!
!
! !Input Parameters:
!   NONE
!
! !Output Parameters:
!   NONE
!
! !Team-Unique Header:
!
!  Internal Routines:
!    open_em_maps - Opens emissivity maps
!    rd_em_maps   - Reads emissivity maps 
!    ga_emis      - Gets emissivity for specific location 
!
!  Modules Used:
!   CRHSARB            
!   SynSARB_IO_Params  
!   SARB_IO_Utils      
!   SYN_IO_Utils       
!
! !Revision History:
!  Version 4.0   August 18, 2006 - SCCR #634  
!                Thomas Caldwell, SAIC, t.e.caldwell@larc.nasa.gov
!                Added IMPLICIT NONE statement to correct potential problems 
!                with uninitialized variables.  Made necessary local 
!                declarations of variables in subroutines.
!  Edition 5    December 7, 2026
!                Gang Hong, gang.hong@nasa.gov
!                Read monthly NetCDF emissivity maps using PCF ID 1105.
!                Read the current latitude zone, average valid pixels in each
!                1-degree box, and interpolate to the ED4 map wavelengths.
!                Use 1.0 when a band has no valid pixels in the box.
!
! !END
!
!*****************************************************************************
!
!
!
 USE SYN_IO_Utils ,only:  Fred_OpenFile
 USE CRHSARB, only: find_10m_lon
 USE SARB_IO_Utils
 USE SynSARB_IO_Params
 USE SARB_Var, only: DataMonth
 USE CLOUDS_MODULE, only: rinterp2
!
 IMPLICIT NONE
!
 INTEGER, PARAMETER :: nrzone = 2160*6
 INTEGER*2 ,ALLOCATABLE :: iemmap(:,:,:) 
 INTEGER iunit_em1,iunit_em2,iunit_em3
 CHARACTER (LEN=3) :: Emiss855
 REAL emis_gridavg(3)
 REAL, PARAMETER :: em_wl3(3) = (/ 8.55, 10.8, 11.9 /)  ! um
 INTEGER, SAVE :: nlon_em=0,nlat_em=0,nband_em=12   ! set from the netcdf file in open_em_maps
 INTEGER, SAVE :: em_ncid=-1,em_varid=-1,em_j1=1,em_nj=0
 REAL, ALLOCATABLE, SAVE :: lon_em(:),lat_em(:),em_zone(:,:,:)  ! em_zone(lon,lat of zone,band)
 CHARACTER(LEN=300), SAVE :: em_nc_filename

 CONTAINS
!
! - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
!
 SUBROUTINE open_em_maps
!
!*****************************************************************************
!
! !F90
!
! !Name:
!   open_em_maps
!
! !Description:
!    Purpose - Opens emissivity maps
!
! 
! !Input Parameters:
!    NONE
!
! !Output Parameters:
!    NONE
!
! !Team-Unique Header:
!
!  Modules Used: (Parameters followed by "*" are defined by this routine)
!                                 
!  Input Files:
!    NONE
!
! !Revision History:
!  Version 1.0   October 1, 2013 - SCCR #nnn
!                 Fred Rose, SSAI, Fred.G.Rose@nasa.gov
!                 Thomas Caldwell, SSAI, Thomas.E.Caldwell@nasa.gov
!                 Initial Version of Module
!
! !END
!
!*****************************************************************************
!
 CHARACTER*120 :: Name_Sbr = 'open_em_maps'
 INTEGER :: RECL = nrzone*2
 INTEGER :: VerID = 1

 CALL ingest_em_maps_netcdf   ! ED5 netcdf emissivity maps: open file, read coordinates
 IF (Sat_Name /= 'TRMM') THEN
  Emiss855 = 'YES'
 ELSE
  Emiss855 = 'NO'
 ENDIF
 END SUBROUTINE open_em_maps
!
! - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
!
 SUBROUTINE rd_em_maps(ilat)
!
!*****************************************************************************
!
! !F90
!
! !Name:
!   rd_em_maps
!
! !Description:
!    Purpose - Reads emissivity maps
!
! 
! !Input Parameters:
!    ilat
!
! !Output Parameters:
!    NONE
!
! !Team-Unique Header:
!
!  Modules Used: (Parameters followed by "*" are defined by this routine)
!                                 
!  Input Files:
!    NONE
!
! !Revision History:
!  Version 1.0   October 1, 2013 - SCCR #nnn
!                 Fred Rose, SSAI, Fred.G.Rose@nasa.gov
!                 Thomas Caldwell, SSAI, Thomas.E.Caldwell@nasa.gov
!                 Initial Version of Module
!
! !END
!
!*****************************************************************************
!
!
 INTEGER, INTENT (IN) :: ilat

 CHARACTER*120 :: Name_Sbr = 'rd_em_maps'
 INTEGER :: ios

 CALL read_em_zone(ilat)   ! read only the netcdf rows of this 1-deg latitude zone
 END SUBROUTINE rd_em_maps
!
! - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
!
 SUBROUTINE ga_emis(ilon)
!
!*****************************************************************************
!
! !F90
!
! !Name:
!   ga_emis
!
! !Description:
!    Purpose - Gets emissivity for specific location
!
! 
! !Input Parameters:
!    ilon
!
! !Output Parameters:
!    NONE
!
! !Team-Unique Header:
!
!  Modules Used: (Parameters followed by "*" are defined by this routine)
!                                 
!  Input Files:
!    NONE
!
! !Revision History:
!  Version 1.0   October 1, 2013 - SCCR #nnn
!                 Fred Rose, SSAI, Fred.G.Rose@nasa.gov
!                 Thomas Caldwell, SSAI, Thomas.E.Caldwell@nasa.gov
!                 Initial Version of Module
!
! !END
!
!*****************************************************************************
!
!
 INTEGER ilon
 REAL emis3(3)
!
 CALL avg_em_box(ilon, em_wl3, 3, emis3)
 emis_gridavg(1:3) = emis3(1:3)
!
 END SUBROUTINE ga_emis
 !
 ! - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
 !
  SUBROUTINE ingest_em_maps_netcdf
  USE netcdf
  USE pcf, ONLY: GetFileName
  INTEGER :: ios,ilonvarid,ilatvarid,ndims,dimids(4),nb
  INTEGER :: VID=1, EM_mer_ID=1105
  CALL GetFileName(logicID=EM_mer_ID,filename=em_nc_filename,status=ios, &
                   incpath=1,version=VID)
  IF (ios /= 0) STOP 'ERROR OPENING EM NETCDF FILE'
  CALL check_nc(nf90_open(em_nc_filename,NF90_NOWRITE,em_ncid))
  CALL check_nc(nf90_inq_varid(em_ncid,'lon',ilonvarid))
  CALL check_nc(nf90_inq_varid(em_ncid,'lat',ilatvarid))
  CALL check_nc(nf90_inq_varid(em_ncid,'LW band emissivity',em_varid))
  CALL check_nc(nf90_inquire_variable(em_ncid,em_varid,ndims=ndims,dimids=dimids))
  IF (ndims /= 4) STOP 'EM NETCDF: expected [lon,lat,band,month]'
  CALL check_nc(nf90_inquire_dimension(em_ncid,dimids(1),len=nlon_em))
  CALL check_nc(nf90_inquire_dimension(em_ncid,dimids(2),len=nlat_em))
  CALL check_nc(nf90_inquire_dimension(em_ncid,dimids(3),len=nb))
  IF (nb /= nband_em) STOP 'EM NETCDF: expected 12 bands'
  IF (ALLOCATED(lon_em)) DEALLOCATE(lon_em)
  IF (ALLOCATED(lat_em)) DEALLOCATE(lat_em)
  ALLOCATE(lon_em(nlon_em),lat_em(nlat_em))
  CALL check_nc(nf90_get_var(em_ncid,ilonvarid,lon_em))
  CALL check_nc(nf90_get_var(em_ncid,ilatvarid,lat_em))
  lon_em = MODULO(lon_em,360.)   ! 0:360 like the SYNI grid
  END SUBROUTINE ingest_em_maps_netcdf
 !
  SUBROUTINE read_em_zone(ilat)
!  Read the netcdf rows inside the 1-deg zone ilat (1 = 89.5N), month DataMonth
  USE netcdf
  INTEGER, INTENT(IN) :: ilat
  REAL, PARAMETER :: eps = 1.0E-4
  REAL :: south,north
  INTEGER :: j,j2
  south = 89.5 - (ilat-1) - 0.5
  north = south + 1.0
  em_j1 = 0 ; j2 = 0
  DO j = 1,nlat_em
    IF ( lat_em(j) >= south-eps .AND. lat_em(j) < north-eps ) THEN
      IF ( em_j1 == 0 ) em_j1 = j
      j2 = MAX(j2,j)
    ENDIF
  END DO
  IF ( em_j1 == 0 ) THEN   ! no pixel center inside the zone: use nearest row
    em_j1 = MINLOC(ABS(lat_em-(south+0.5)),DIM=1) ; j2 = em_j1
  ENDIF
  em_nj = j2-em_j1+1
  IF ( ALLOCATED(em_zone) ) DEALLOCATE(em_zone)
  ALLOCATE(em_zone(nlon_em,em_nj,nband_em))
  CALL check_nc(nf90_get_var(em_ncid,em_varid,em_zone, &
        start=(/1,em_j1,1,DataMonth/),count=(/nlon_em,em_nj,nband_em,1/)))
!  netcdf bands are longest->shortest wavelength; flip to shortest->longest (see wl12 below)
  em_zone(:,:,1:nband_em) = em_zone(:,:,nband_em:1:-1)
  END SUBROUTINE read_em_zone
 !
  SUBROUTINE avg_em_box(ilon,wl,nwl,emis)
!  Average the valid pixels of the 1-deg box ilon in the current latitude zone,
!  then interpolate the 12-band spectrum to the nwl wavelengths wl (um)
  INTEGER, INTENT(IN) :: ilon,nwl
  REAL, INTENT(IN)  :: wl(nwl)
  REAL, INTENT(OUT) :: emis(nwl)
  REAL, PARAMETER :: eps = 1.0E-4
  REAL :: wl12(12),emis12(12),tgt(nwl),v
  INTEGER :: i,j,b,n(12),iwl
  wl12=(/4.9043,5.5728,6.5126,7.5714,8.5455,9.6475, &
         11.3520,13.7127,16.7219,21.7593,30.3571,67.85/)
  WHERE (wl12 > 50.) wl12=60.
  tgt = wl
  WHERE (tgt > 50.) tgt=60.
  emis12 = 0. ; n = 0
  DO j = 1,em_nj
    DO i = 1,nlon_em
      IF ( lon_em(i) >= (ilon-1)-eps .AND. lon_em(i) < ilon-eps ) THEN
        DO b = 1,nband_em
          v = em_zone(i,j,b)
          IF ( v > 0. .AND. v <= 1.5 ) THEN   ! skip fill/missing values
            emis12(b) = emis12(b) + v ; n(b) = n(b) + 1
          ENDIF
        END DO
      ENDIF
    END DO
  END DO
  IF ( ANY(n == 0) ) THEN   ! no valid pixel: blackbody
    WHERE (n == 0) emis12 = 1.0
    WHERE (n > 0)  emis12 = emis12/MAX(n,1)
  ELSE
    emis12 = emis12/n
  ENDIF
  DO iwl = 1,nwl
    emis(iwl) = rinterp2(12,wl12,emis12,tgt(iwl))
  END DO
  END SUBROUTINE avg_em_box
 !
  SUBROUTINE check_nc(status)
  USE netcdf
  INTEGER, INTENT(IN) :: status
  IF (status /= nf90_noerr) STOP 'ERROR READING EM NETCDF FILE'
  END SUBROUTINE check_nc
 !
END MODULE EM_MAP
