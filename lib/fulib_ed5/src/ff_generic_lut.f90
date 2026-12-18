! NAME 
!  generic_lut
!
! FUNCTION 
!  Contains routine to access a variable size multiple dimension
!  Look-Up-Table using linear interpolation between nodes
!
! DESCRIPTION 
!   Dynamically Allocates necessary memory for possibly
!   Multiple LUT's with all necessary access variables
!   Contained in 'LT_TYPE' wich is passed as a subroutine argument
!
! REFERENCE 
!     TBD
!
! CALLING SEQUENCE 
!   Called in this set of code GOES-R NASA-SW code by "MODULE flugor_lut"
!
! INPUTS
! Via 'LT_TYPE' data type
!
! lt%nv     : # of LUT variables (ie. dimensions)
! lt%nrec   : # of Records (total # of values)
! lt%mxn    : Maximum # of values for any single variable
!! lt%scale  : Scale factor to turn packed Int*2 value in to a Real
! lt%nva    : # of values for each dimension of the LUT
! lt%anodes : The actual values of the nodes of the LUT
! lt%itable : The entire Real*4 Look-Up-Table (in memory)
!
!
!                         
! OUTPUTS ... Via 'LT_TYPE' data type
!  lt%result : The output single multi-dimensional interpolated value  
!
! DEPENDENCIES 
! SIDE EFFECTS 
! HISTORY 
!   1st - Goes-R Delivery( Dec 2006)
! 
!   2nd - Goes-R Delivery:( Spring 2008??)
!         Cleaned up and better commented according to STAR standards?
!         Little if any functional change from 1st Delivery
!
! AUTHOR
! Fred G. Rose - SSAI Nasa Langley ( Jan 10 2008)
!=======================================================================
!=======================================================================
MODULE generic_lut
USE FF_INPUT , only:maxlwbands,maxswbands

   IMPLICIT NONE
   ! Generic LUT Data Type
   TYPE LT_TYPE
      INTEGER nv
      INTEGER nrec
      INTEGER mxn
 !     REAL scale
      LOGICAL initalization_status
      INTEGER  ,POINTER   ,DIMENSION(:) ::  nva, iva, ibase, itop
      REAL     ,POINTER   ,DIMENSION(:) ::  wb, wt, rva, val
      REAL     ,POINTER  ::  anodes(:, :)
      LOGICAL  ,POINTER  :: ichoose(:, :)
      INTEGER  ,POINTER  ::    ivax(:, :)
      REAL*4   ,POINTER  ::  itable(:)
      !! OUTPUT
      REAL               ::  RESULT
   END TYPE LT_TYPE

    TYPE ( LT_TYPE ) ,save :: kluts_lw(maxlwbands) !MaxLW bands , Max Kbin
    TYPE ( LT_TYPE ) ,save :: kluts_sw(maxswbands) !Max SWband*#Kbins
    TYPE ( LT_TYPE ) ,save :: KLUTS_taucor !added (12/19/2025)


   CONTAINS
   !=======================================================================
   SUBROUTINE lut_guts(lt)
      ! Perform Look-Up based on input values
      TYPE ( LT_TYPE ) lt
      INTEGER :: iv ,IN ,ik  , i , j, k
      REAL    :: rmin,rmax
      REAL*8  :: wx,swx,res

      !Define nodes for each Variable in LUT
      VSET : DO iv=1,lt%nv
         rmin = lt%anodes(1,iv)
         rmax = lt%anodes(lt%nva(iv),iv)

         IF (lt%val(iv) <= rmin )THEN
            lt%rva(iv) = 1
         ELSEIF (lt%val(iv) >= rmax ) THEN
            lt%rva(iv) = lt%nva(iv)
         ELSE

            FNODES : DO IN = 1,lt%nva(iv)-1
               IF(lt%val(iv) >= lt%anodes(IN,iv) .AND. &
               lt%val(iv) < lt%anodes(IN+1,iv) )  &
               lt%rva(iv)= IN+( lt%val(iv)-lt%anodes(IN,iv)) / &
               (lt%anodes(IN+1,iv)-lt%anodes(IN,iv))
            ENDDO FNODES

         ENDIF

       !print*,iv,lt%rva(iv)
      ENDDO VSET
      !---------------------

      lt%ibase = FLOOR(lt%rva)
      WHERE( lt%ibase < 1) lt%ibase=1

         lt%itop= CEILING(lt%rva) !original
!        lt%itop=  lt%ibase+1!SHam
         WHERE( lt%itop > lt%nva) lt%itop=lt%nva

            lt%wb=1.0-(lt%rva-lt%ibase)
!           where(lt%itop == lt%ibase) lt%wb=0.5 !by SH (when nva=1, itop=ibase=1, and also wt=wb=0.5)

            lt%wt=1.0-lt%wb

             ! print'(A10,10I5)','dim',lt%nva(1:lt%nv)
             ! print'(A10,10f5.1)','Exact',lt%rva(1:lt%nv)
             ! print'(A10,10I5)','BASE',lt%ibase(1:lt%nv)
             ! print'(A10,10I5)','TOP',lt%itop(1:lt%nv)
             ! print'(A10,10f5.1)','Wb',lt%wb(1:lt%nv)
             ! print'(A10,10f5.1)','Wt',lt%wt(1:lt%nv)

            ! initalize for interpolation procedure
            swx=0.
            ik=0
            lt%RESULT=0.
            res=0.0
            ! For all of the 2 the power lt%nv nodes
            NODE : DO j=1,2**lt%nv
               wx=1.0
               ! Find interpolation weights for surrounding nodes
         !     print*,'ichoose(1:5,j)',lt%ichoose(1:5,j)
               DIMENSION: DO i=1,lt%nv


                  IF( lt%ichoose(i,j) ) THEN
                     lt%ivax(i,j) = lt%itop(i)
                     wx=wx*lt%wt(i)
         !           print*,'multiply',lt%wt(i)
                  ELSE
                     lt%ivax(i,j) = lt%ibase(i)
                     wx=wx*lt%wb(i)
         !           print*,'multiply',lt%wb(i)
                  ENDIF

         !        print*,'wx=',wx
               ENDDO DIMENSION

               !! If non-zero weighting look-up node value
               IF( wx > 1.0E-10 ) THEN
                  ik=ik+1
                  !Look up value
                  k = ilui( lt, j )
                  swx  =   swx  +     wx

         !        print*,'lt%ivax(1:5,j)',lt%ivax(1:5,j),'k',k, 'wx',wx,'table',lt%itable(k),exp(lt%itable(k))
           
                 
 !                 lt%RESULT = lt%RESULT + ( lt%itable(k)/lt%scale ) * wx
 !                 lt%RESULT = lt%RESULT + ( lt%itable(k) ) * wx
                   res = res + ( lt%itable(k) ) * wx

                  !IF (swx >= .9999)EXIT
               ENDIF

            ENDDO NODE
!           print*,'swx = ',swx

            !!! Incase of partial weightings
            if (abs(swx-1.) > 1e-3) stop 'check swx' !by SH
            IF ( swx .NE. 1.0000) res =  res / swx 

            lt%RESULT = real(res)

            RETURN
         END SUBROUTINE lut_guts
         !====================================================================
         SUBROUTINE lut_init(lt)

            !lt%initalization_status :  Set to true internally once 
            !                            Memory allocation and setup complete
            !                            for each table data type (lt%...) 
            TYPE ( LT_TYPE ) lt
            INTEGER i,ii,ierr
            !If FALSE skip initalization
            IF ( lt%initalization_status ) RETURN

            ! Allocate smaller size elements
            ALLOCATE ( lt%nva(   lt%nv ) ,STAT=ierr)
            IF ( ierr .NE. 0 ) STOP ' ALLOCATE Error : lt%nva '
            ALLOCATE ( lt%iva(   lt%nv )  ,STAT=ierr)
            IF ( ierr .NE. 0 ) STOP ' ALLOCATE Error : lt%iva '
            ALLOCATE ( lt%ibase( lt%nv )  ,STAT=ierr)
            IF ( ierr .NE. 0 ) STOP ' ALLOCATE Error : lt%ibase '
            ALLOCATE ( lt%itop(  lt%nv )  ,STAT=ierr)
            IF ( ierr .NE. 0 ) STOP ' ALLOCATE Error : lt%itop '

            ALLOCATE ( lt%wb(    lt%nv )  ,STAT=ierr)
            IF ( ierr .NE. 0 ) STOP ' ALLOCATE Error : lt%wb '
            ALLOCATE ( lt%wt(    lt%nv )  ,STAT=ierr)
            IF ( ierr .NE. 0 ) STOP ' ALLOCATE Error : lt%wt '
            ALLOCATE ( lt%rva(   lt%nv )  ,STAT=ierr)
            IF ( ierr .NE. 0 ) STOP ' ALLOCATE Error : lt%rva '
            ALLOCATE ( lt%val(   lt%nv )  ,STAT=ierr)
            IF ( ierr .NE. 0 ) STOP ' ALLOCATE Error : lt%nv '

            ! Allocate Table ( this is usually  the big one)
            ALLOCATE (  lt%itable(lt%nrec)  ,STAT=ierr)
            IF ( ierr .NE. 0 ) STOP ' ALLOCATE Error : lt%itable '

            ALLOCATE ( lt%ivax(lt%nv, 2**lt%nv)  ,STAT=ierr)
            IF ( ierr .NE. 0 ) STOP ' ALLOCATE Error : lt%ivax '
            ALLOCATE( lt%ichoose(lt%nv, 2**lt%nv)  ,STAT=ierr)
            IF ( ierr .NE. 0 ) STOP ' ALLOCATE Error : lt%ichoose '
            ALLOCATE (  lt%anodes(lt%mxn, lt%nv)  ,STAT=ierr)
            IF ( ierr .NE. 0 ) STOP ' ALLOCATE Error : lt%anodes '

            !--- TF Table initalization -------------------
            DO i=1,2**lt%nv
               DO ii=1,lt%nv
                  lt%ichoose(ii,i)=BTEST(i-1,ii-1)
               ENDDO
            !print'(I4,4x,16L2)',i,lt%ichoose(1:lt%nv,i)
            ENDDO
            !print*, ' Generic LUT Init ',lt%initalization_status
            !Set Initalization flag to true
            lt%initalization_status = .TRUE.
            RETURN
         END SUBROUTINE lut_init
         !====================================================================
         INTEGER FUNCTION ilui(lt,jrow)
            ! Find Index For LOOK-UP
            TYPE ( LT_TYPE ) lt
            INTEGER :: jrow,i,k
            INTEGER ,DIMENSION(lt%nv) ::  mva

            mva(1)=lt%nva(1)
            DO i=2,lt%nv
               mva(i)=mva(i-1)*lt%nva(i)
            ENDDO
            ! Find Index (k)
            k= lt%ivax(1,jrow)
            DO i=2,lt%nv
               k= k+ ( lt%ivax(i,jrow)-1)*mva(i-1)
            ENDDO

            ilui=k

            RETURN
         END FUNCTION ilui

      END MODULE generic_lut
!=======================================================================
!=======================================================================
