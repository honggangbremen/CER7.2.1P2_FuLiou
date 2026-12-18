MODULE FF_SW_LW_SOLVER
USE FF_INPUT,only: maxlev,maxlay,nswbands,nlwbands,&
                    pts,pt,&
                    fi,dfsin,dfsout,nv,nv1,isl,u0,& !added by SHam (12/19/2025)
                    cf_sk,ccf_sk,nu_sk,shapefactor,taucorrection
USE FLEX_CONFIGURATION_MODULE,only : sw_misc,lw_misc,spec_data

!--SH Note--(05/30/2025)-----------------------------------!
! -SW and LW solvers share many subroutines.
!   Therefore, these two programs are combined to avoid duplication.
! -It was copied from ff_lw_solver_v1_ur.f90, 
!   and then subroutines in ff_fu_sw_solver_v5.f90 were further added.
! - Also the subroutine name "qccgts_lw" is changed into "qccgts".
!----------------------------------------------------------!
! Modification on 12/19/2025 (by SHam)
!----------------------------------------------------------!
! - When the SW or LW solver is called, ib is not included anymore.
!   What these solvers need to know is whether is SW (F0 needed) or LW calculations.
!   This information can be identified based on the global variable isl, and therefore,
!   ib is not needed anymore. 
!   In the subroutines or datablock (e.g, qfti,qfts_fu,qftsts_fu,qccfe,
!   coedfi,qftisf,qccgts,qftits), ib is dropped off. Instead isl is used to identify
!   whether it is solar or longwave calculations.
! - In the statement of "USE FF_INPUT", "only:" is added to specify which variables are
!   specifically are used in this program.
! - The subroutine "rapradgw_qftsts","gwtsa_sw_v20",
!   "raprad_twostr_sw_clear", "raprad_twostr_sw_cloud","gwtsa_twostr",
!   "get_ww","get_ww_ee_gwtsa","g_one_n_int","g_two_n_int","gwtsa_add",
!   "get_ee","twostr","add","twostream_ref_trans","forward1",
!   "forwardz","p_mle_seiji2","gwtsa_correction",are added for the GWTSA calculations.
! - Note that in the Ed4 FuLiou, forward1 was defiend as fw1 and forwardz was defined as fz.
!   The changes were made for the duplicate variable names in the same program.
! - In Ed4, the surface albedo was calculated for the fixed 18 SW bands 
!   with fixed weighting factors in the subroutine "gwtsa_correction".
!   In Ed5, the weighting factors are defiend based on spec_data%SWDN, with crude assumption
!   of PW, mu, and surface type. The specific albedo value for the subroutine gwtsa_correction
!   is not very critical (The LUT for the gwtsa_correction is made for a few bins of surface albedo).
!-----------------------------------------------------------------------------

IMPLICIT NONE


!logical ,save :: edding, quadra, hemisp, mquadr
 logical :: edding, quadra, hemisp, mquadr
!data quadra /.false./
!data hemisp /.false./
!data edding /.false./  !! OriginalSW
!data mquadr /.true./ !LW

!COMMON /planci/ bf(maxlev), bs
TYPE Planck_type
sequence
REAL bf(maxlev) ! atmosphere
REAL bs ! Surface
end type Planck_type

Type (Planck_type) plnk

REAL :: a(4),u(4)
DATA a / 0.5, 0.5, 0.5, 0.5 /
DATA u / -0.7886752, -0.2113247, 0.2113247, 0.7886752 /

! **********************************************************************
! p0d(4), p1d(4), p2d(4), and p3d(4) are Legendre polynomials p0(x),
! p1(x), p2(x), and p3(x) when x = u(1), u(2), u(3), and u(4).
! **********************************************************************

REAL :: p0d(4), p1d(4), p2d(4), p3d(4)
DATA p0d /  .100000E+01,  .100000E+01,  .100000E+01, .100000E+01 /
DATA p1d / -.788675E+00, -.211325E+00,  .211325E+00, .788675E+00 /
DATA p2d /  .433013E+00, -.433013E+00, -.433013E+00, .433013E+00 /
DATA p3d / -.433940E-01,  .293394E+00, -.293394E+00, .433940E-01 /


! *********************************************************************
! p11d(4,4), p22d(4,4), and p33d(4,4) are defined as 0.5*p1d(i)*p1d(j),
! 0.5*p2d(i)*p2d(j), and 0.5*p3d(i)*p3d(j), respectively.
! *********************************************************************

REAL :: p11d(4,4), p22d(4,4), p33d(4,4)
DATA p11d / .311004E+00, .833334E-01,-.833334E-01,-.311004E+00,  &
.833334E-01, .223291E-01,-.223291E-01,-.833334E-01,  &
-.833334E-01,-.223291E-01, .223291E-01, .833334E-01,  &
-.311004E+00,-.833334E-01, .833334E-01, .311004E+00 /
DATA p22d / .937501E-01,-.937501E-01,-.937501E-01, .937501E-01,  &
-.937501E-01, .937501E-01, .937501E-01,-.937501E-01,  &
-.937501E-01, .937501E-01, .937501E-01,-.937501E-01,  &
.937501E-01,-.937501E-01,-.937501E-01, .937501E-01 /
DATA p33d / .941520E-03,-.636577E-02, .636577E-02,-.941520E-03,  &
-.636577E-02, .430400E-01,-.430400E-01, .636577E-02,  &
.636577E-02,-.430400E-01, .430400E-01,-.636577E-02,  &
-.941520E-03, .636577E-02,-.636577E-02, .941520E-03 /


CONTAINS
!=====================================================================
SUBROUTINE planck ( ibl )


!  ******************************************************************
!  bf and bs are the blackbody intensity function integrated over the
!  band ib at the nv1 levels and at the surface, respectively.    The
!  units of bf and bs are W/m**2/Sr. nd*10 is the band width from ve.
!  ******************************************************************

IMPLICIT NONE

INTEGER, INTENT(IN) :: ibl

INTEGER :: i,ibr, nv11,j,nd
REAL :: bt(nv1)
REAL :: bts,v1,v2,w,fq1,fq2,x
real , save :: bbbs


nv11 = nv1 + 1
ibr = ibl
bts = 0.0
bt = 0.0


v1 = max(lw_misc%bnd_wn(1, ibr) ,lw_misc%bnd_wn(2, ibr) )
nd = abs( int(lw_misc%bnd_wn(2, ibr)-&
              lw_misc%bnd_wn(1, ibr)) )/ 10


DO  j = 1, nd

v2 = v1 - 10.0
w = ( v1 + v2 ) * 0.5
fq1 = 1.19107E-8 * w * w * w
fq2 = 1.43884 * w

 DO  i = 1, nv11
  IF ( i == nv11 ) THEN
   x = fq1 / ( EXP ( fq2 / pts ) - 1.0 )
   bts = bts + x
  ELSE
   x = fq1 / ( EXP ( fq2 / pt(i) ) - 1.0 )
   bt(i) = bt(i) + x
  ENDIF
ENDDO

v1 = v2
END DO


plnk%bf(1:nv1) = bt(1:nv1) * 10.0
plnk%bs        = bts * 10.0
bbbs=bbbs+plnk%bs*3.14159
!print*,'Planck:',ibl,lw_misc%bnd_wn(1:2, ibr),plnk%bs,bbbs,v1,nd

RETURN
END SUBROUTINE planck
!===============================================================================================
!========================================================================

!SUBROUTINE qfti ( ib, eex , omeex)
 SUBROUTINE qfti (     eex , omeex) !ib is dropped (12/19/2025) by SHam
! 4-stream for LW

! ******************************************************************
!  The exponential approximation for the Planck function in optical
!  depth is used for the infrared (Fu, 1991). Since the direct solar
!  radiation source has an exponential function form in terms of
!  optical depth, the formulation of the delta-four-stream
!  approximation for infrared wavelengths is the same as that for
!  solar wavelengths.
! ******************************************************************
IMPLICIT NONE

!INTEGER, INTENT(IN)                  :: ib ! ib is dropped (12/19/2025) by SHam
REAL, INTENT(IN)                     :: eex
REAL, INTENT(IN)                     :: omeex

INTEGER :: i, n,k,ii,jj,m
REAL :: a,u,ww1,ww2,ww3,ww4,ww,tt,w1,w2,w3,w,t,u0q,f0,fk1
REAL :: fk2,a4,z4,g4,ffu,ffd,asbs,q1,q2,t0,fw1,fw2,xy
REAL :: x(4), fiq(4),fw3, y1
REAL :: timt0
COMMON /dis/ a(4)
COMMON /point/ u(4)
COMMON /dfsin/ ww1(maxlay), ww2(maxlay), ww3(maxlay), ww4(maxlay),  &
ww(maxlay), tt(maxlay)
COMMON /qccfei/ w1(maxlay), w2(maxlay), w3(maxlay), w(maxlay),  &
t(maxlay), u0q(maxlay), f0(maxlay)
COMMON /qccfeo/ fk1(maxlay), fk2(maxlay), a4(4,4,maxlay),  &
z4(4,maxlay), g4(4,maxlay)
COMMON /dfsout/ ffu(maxlev), ffd(maxlev)
!COMMON /planci/ bf(nv1x), bs


n = nv
m = nv1
asbs = plnk%bs * eex
!print*,"Sfc Emission",plnk%bs,eex
!STOP ' Code LW Fu FOUR stream solver'

ww1(1:nv) = dfsin%wc1(1:nv)
ww2(1:nv) = dfsin%wc2(1:nv)
ww3(1:nv) = dfsin%wc3(1:nv)
ww4(1:nv) = dfsin%wc4(1:nv)

ww(1:nv) = dfsin%wc(1:nv) !SSA

tt(1:nv) = dfsin%TT(1:nv)

CALL adjust4
t0 = 0.0

DO  i = 1, n
q1 = ALOG ( plnk%bf(i+1) / plnk%bf(i) )

! Paul Stackhouse: July 5, 98
!          q2 = 1.0 / ( t(i) - t0 )
timt0 = t(i) - t0
IF (timt0 < 1.0E-12) timt0 = 1.0E-12
q2 = 1.0 / timt0
! Paul Stackhouse: July 5, 98

f0(i) = 2.0 * ( 1.0 - w(i) ) * plnk%bf(i)
IF ( ABS(q1) <= 1.0E-10 ) THEN
u0q(i) = - 1.0E+10 / q2
ELSE
u0q(i) = - 1.0 / ( q1 * q2 )
END IF

!---------- 4/2/97 (5)
IF (ABS(u0q(i)) > 4.25E+09) THEN
IF (u0q(i) < 0.0) THEN
u0q(i) = -4.25E+09
ELSE
u0q(i) = 4.25E+09
END IF
END IF
!---------- 4/2/97 (5)

t0 = t(i)
END DO

!CALL qccfe ( ib, asbs , omeex)
 CALL qccfe (     asbs , omeex) !ib is dropped (12/19/2025) by SHam
fw1 = 0.6638958
fw2 = 2.4776962
DO  i = 1, m
IF ( i == 1 ) THEN
x(1) = 1.0
x(2) = 1.0
x(3) = EXP ( - fk1(1) * t(1) )
x(4) = EXP ( - fk2(1) * t(1) )
k = 1
xy = 1.0
ELSE IF ( i == 2 ) THEN
x(1) = EXP ( - fk2(1) * t(1) )
x(2) = EXP ( - fk1(1) * t(1) )
x(3) = 1.0
x(4) = 1.0
k = 1
xy =  EXP ( - t(1) / u0q(1) )
ELSE
k = i - 1
y1 = t(k) - t(k-1)
x(1) = EXP ( - fk2(k) * y1 )
x(2) = EXP ( - fk1(k) * y1 )
x(3) = 1.0
x(4) = 1.0
xy =  EXP ( - y1 / u0q(k) )
END IF
DO  jj = 1, 4
fiq(jj) = z4(jj,k) * xy
END DO
DO  ii = 1, 4
fw3 = g4(ii,k) * x(ii)
DO  jj = 1, 4
fiq(jj) = fiq(jj) + a4(jj,ii,k) * fw3
END DO
END DO
ffu(i)= fw1 * fiq(2) + fw2 * fiq(1)
ffd(i)= fw1 * fiq(3) + fw2 * fiq(4)
END DO

dfsout%ffd(1:nv1)  = real(ffd(1:nv1))
dfsout%ffu(1:nv1)  = real(ffu(1:nv1))
dfsout%bf(1:nv1)  = real(plnk%bf(1:nv1))
dfsout%bs        = real(plnk%bs)

!print*,'inside qfti'
! print*,isl,ib,'asbs, omeex',asbs, omeex
! print'(10f8.2)',ffu(1:nv1)
! print'(10f8.2)',ffd(1:nv1)
! print'(10f8.2)',plnk%bf(1:nv1)
! print'(10f8.2)',plnk%bs
RETURN
END SUBROUTINE qfti
!========================================================================
!========================================================================
SUBROUTINE adjust4
!  *****************************************************************
!  In this subroutine, we incorporate a delta-function adjustment to
!  account for the  forward  diffraction  peak in the context of the
!  four-stream or two stream approximations ( Liou, Fu and Ackerman,
!  1988 ).  The w1(n), w2(n), w3(n), w(n), and t(n) are the adjusted
!  parameters.
!  *****************************************************************
IMPLICIT NONE

INTEGER :: i,n
REAL :: ww1,ww2,ww3,ww4,ww,tt,w1,w2,w3,w,t,u0a, f0a
REAL :: dtt(maxlay), dt(maxlay),tt0,f,fw

COMMON /dfsin/ ww1(maxlay), ww2(maxlay), ww3(maxlay), ww4(maxlay), ww(maxlay), tt(maxlay)
COMMON /qccfei/ w1(maxlay), w2(maxlay), w3(maxlay), w(maxlay), t(maxlay), u0a(maxlay), f0a(maxlay)

n = nv
tt0 = 0.0
!dt(1) =0.0 !please compiler
 dt(:) =0.0 !please compiler !(05/30/2025) SHam
DO i = 1, n
 f = ww4(i) / 9.0
 fw = 1.0 - f * ww(i)
 w1(i) = ( ww1(i) - 3.0 * f ) / ( 1.0 - f )
 w2(i) = ( ww2(i) - 5.0 * f ) / ( 1.0 - f )
 w3(i) = ( ww3(i) - 7.0 * f ) / ( 1.0 - f )
 w(i) = ( 1.0 - f ) * ww(i) / fw
 dtt(i) = tt(i) - tt0
 tt0 = tt(i)
 dt(i) = dtt(i) * fw
END DO

!     print*,'inside adjust4'
!     print*,'original tau',dtt(1:n)
!     print*,'scaled tau',dt(1:n)
!     print*,'original ssa',ww(1:n)
!     print*,'scaled ssa',w(1:n)
!     print*,'ww4=',ww4(1:n)
!     print*,'truncation fact',ww4(1:n)/9.
!     print*,'origina w1',ww1(1:n)
!     print*,'truncated w1',w1(1:n)

t(1) = dt(1)
DO i = 2, n
t(i) = dt(i) + t(i-1)
END DO

RETURN
END SUBROUTINE adjust4
!========================================================================

!SUBROUTINE qccfe ( ib, asbs , omeex )
 SUBROUTINE qccfe (     asbs , omeex ) !ib is dropped (12/19/2025) by SHam
!  ********************************************************************
!  In the solar band  asbs is the surface albedo, while in the infrared
!  band asbs is  blackbody intensity emitted at the surface temperature
!  times surface emissivity.  In this subroutine, the delta-four-stream
!  is applied to nonhomogeneous atmospheres. See comments in subroutine
!  'qcfel' for array AB(13,4*n).
!  ********************************************************************

IMPLICIT NONE

!INTEGER, INTENT(IN)                  :: ib !ib is dropped (12/19/2025) by SHam
REAL, INTENT(IN)                     :: asbs
!REAL, INTENT(IN)                     :: eex
REAL, INTENT(IN)                     :: omeex


!INTEGER :: i, j,k,n,n4,ibn,i8,kf,i1,i2,i3,j1,j2,j3,m1,m2,m18,m28
 INTEGER :: i, j,k,n,n4,    i8,kf,i1,i2,i3,j1,j2,j3,m1,m2,m18,m28 !ib is dropped (12/19/2025) by SHam
REAL :: w1,w2,w3,w,t,u0q,f0,wn,w1n,w2n,w3n,t0n,t1n
REAL :: u0n,f0n,aa,zz,a1,z1,fk1t,fk2t,fk1,fk2,a4,z4,g4,ab,bx,xx
REAL :: fu(4,4), wu(4),v1,v2,v3, fw1,fw2


COMMON /qccfei/ w1(maxlay), w2(maxlay), w3(maxlay), w(maxlay), t(maxlay), u0q(maxlay), f0(maxlay)

!COMMON /coedfi/ ibn, wn, w1n, w2n, w3n, t0n, t1n, u0n, f0n
 COMMON /coedfi/      wn, w1n, w2n, w3n, t0n, t1n, u0n, f0n  !ib is dropped (12/19/2025) by SHam

COMMON /coedfl/ aa(4,4,2), zz(4,2), a1(4,4), z1(4), fk1t, fk2t
COMMON /qccfeo/ fk1(maxlay), fk2(maxlay), a4(4,4,maxlay),  &
z4(4,maxlay), g4(4,maxlay)
COMMON /qcfelc/ ab(13,4*maxlay), bx(4*maxlay), xx(4*maxlay)

n = nv
n4 = n*4

DO i = 1, n4
DO j = 1, 13
ab(j,i) = 0.0
END DO
END DO

!ibn = ib
wn = w(1)
w1n = w1(1)
w2n = w2(1)
w3n = w3(1)
t0n = 0.0
t1n = t(1)
u0n = u0q(1)
f0n = f0(1)

IF ( wn <= 1.0E-4 ) THEN
CALL coefft0
fk1(1) = fk1t
fk2(1) = fk2t
ELSE
CALL coefft
fk1(1) = fk1t
fk2(1) = fk2t
END IF

DO  i = 1, 4
z4(i,1) = z1(i)
DO  j = 1, 4
a4(i,j,1) = a1(i,j)
END DO
END DO

DO  i = 1, 2
bx(i) = - zz(i+2,1)
i8 = i + 8
DO  j = 1, 4
ab(i8-j,j) = aa(i+2,j,1)
END DO
END DO

DO  i = 1, 4
wu(i) = zz(i,2)
DO  j = 1, 4
fu(i,j) = aa(i,j,2)
END DO
END DO

DO  k = 2, n
wn = w(k)
w1n = w1(k)
w2n = w2(k)
w3n = w3(k)
t0n = t(k-1)
t1n = t(k)
u0n = u0q(k)
f0n = f0(k)

IF ( wn <= 1.0E-4 ) THEN
CALL coefft0
fk1(k) = fk1t
fk2(k) = fk2t
ELSE
CALL coefft
fk1(k) = fk1t
fk2(k) = fk2t
END IF

DO  i = 1, 4
z4(i,k) = z1(i)
DO  j = 1, 4
a4(i,j,k) = a1(i,j)
END DO
END DO

kf = k + k + k + k
i1 = kf - 5
i2 = i1 + 3
j1 = kf - 7
j2 = j1 + 3
i3 = 0
DO  i = i1, i2
i3 = i3 + 1
bx(i) = - wu(i3) + zz(i3,1)
j3 = 0
i8 = i + 8
DO  j = j1, j2
j3 = j3 + 1
ab(i8-j,j) = fu(i3,j3)
END DO
j3 = 0
DO  j = j2 + 1, j2 + 4
j3 = j3 + 1
ab(i8-j,j) = - aa(i3,j3,1)
END DO
END DO

DO  i = 1, 4
wu(i) = zz(i,2)
DO  j = 1, 4
fu(i,j) = aa(i,j,2)
END DO
END DO

END DO

IF ( isl == 1 ) THEN !isl=1 SW ::isl=2 LW
v1 = 0.2113247 * asbs
v2 = 0.7886753 * asbs
v3 = asbs * u0q(1) * f0(1) * EXP ( - t(n) / u0q(1) )
m1 = n4 - 1
m2 = n4
m18 = m1 + 8
m28 = m2 + 8
fw1 = v1 * wu(3)
fw2 = v2 * wu(4)
bx(m1) = - ( wu(1) - fw1 - fw2 - v3 )
bx(m2) = - ( wu(2) - fw1 - fw2 - v3 )
DO  j = 1, 4
 j1 = n4 - 4 + j
 fw1 = v1 * fu(3,j)
 fw2 = v2 * fu(4,j)
 ab(m18-j1,j1) = fu(1,j) - fw1 - fw2
 ab(m28-j1,j1) = fu(2,j) - fw1 - fw2
ENDDO

ELSE
!        v1 = 0.2113247 * ( 1.0 - eex )
!        v2 = 0.7886753 * ( 1.0 - eex )
v1 = 0.2113247 * ( omeex )
v2 = 0.7886753 * ( omeex )

v3 = asbs
m1 = n4 - 1
m2 = n4
m18 = m1 + 8
m28 = m2 + 8
fw1 = v1 * wu(3)
fw2 = v2 * wu(4)
bx(m1) = - ( wu(1) - fw1 - fw2 - v3 )
bx(m2) = - ( wu(2) - fw1 - fw2 - v3 )
DO  j = 1, 4
j1 = n4 - 4 + j
fw1 = v1 * fu(3,j)
fw2 = v2 * fu(4,j)
ab(m18-j1,j1) = fu(1,j) - fw1 - fw2
ab(m28-j1,j1) = fu(2,j) - fw1 - fw2
END DO
END IF

CALL qcfel

DO  k = 1, n
j = k + k + k + k - 4
DO  i = 1, 4
j = j + 1
g4(i,k) = xx(j)
END DO
END DO
RETURN
END SUBROUTINE qccfe
!========================================================================
!========================================================================

SUBROUTINE qcfel
!  **********************************************************************
!  1. `qcfel' is the abbreviation of ` qiu constants for each layer'.
!  2. The inhomogeneous atmosphere is divided into n adjacent homogeneous
!     layers where the  single scattering properties are constant in each
!     layer and allowed to vary from one to another. Delta-four-stream is
!     employed for each homogeneous layer. The boundary conditions at the
!     top and bottom of the atmosphere,  together with  continuity condi-
!     tions  at  layer interfaces lead to a system of algebraic equations
!     from which 4*n unknown constants in the problom can be solved.
!  3. This subroutine is used for solving the 4*n unknowns of A *X = B by
!     considering the fact that the coefficient matrix is a sparse matrix
!     with the precise pattern in this special problom.
!  4. The method is not different in principle from the general scheme of
!     Gaussian elimination with backsubstitution, but carefully optimized
!     so as to minimize arithmetic operations.  Partial  pivoting is used
!     to quarantee  method's numerical stability,  which will  not change
!     the basic pattern of sparsity of the matrix.
!  5. Scaling special problems so as to make  its nonzero matrix elements
!     have comparable magnitudes, which will ameliorate the stability.
!  6. a, b and x present A, B and X in A*X=B, respectively. and n4=4*n.
!  7. AB(13,4*n) is the matrix A in band storage, in rows 3 to 13; rows 1
!     and 2 and other unset elements should be set to zero on entry.
!  8. The jth column of A is stored in the jth column of the array AB  as
!     follows:
!             AB(8+i-j,j) = A(i,j) for max(1,j-5) <= i <= min(4*n,j+5).
!     Reversedly, we have
!            A(ii+jj-8,jj) = AB(ii,jj).
! **********************************************************************

IMPLICIT NONE

INTEGER :: n,n4,k,l,i,j,k44,m1,i0m1,i0,m18,i0f,n44,m,im1,n3,n2,n1
INTEGER :: m2,m3,m4,m1f,m28,m38,m48,ifq
REAL :: ab,b,x,p,t,yy,xx

COMMON /qcfelc/ ab(13,4*maxlay), b(4*maxlay), x(4*maxlay)
n = nv
n4 = nv*4

i0 = -9999

DO  k = 1, n - 1
k44 = 4 * k - 4
DO  l= 1, 4
m1 = k44 + l
p = 0.0

DO  i = 8, 14 - l
IF ( ABS ( ab(i,m1) ) > ABS ( p ) ) THEN
p = ab(i,m1)
i0 = i
END IF
END DO

i0m1 = i0 + m1
m18 = m1 + 8

!       **********************************************************
!       ****************** 10/24/96 ******************************
!       **********************************************************
!       Replaced "if i0=8 goto 20" statement with if "i0<>8 then".
!       line "20 replaced by the endif.
!       **********************************************************
!       **********************************************************
!       **********************************************************
IF ( i0 /= 8 ) THEN
DO  j = m1, m1 + 8 - l
i0f = i0m1 - j
m1f = m18 - j
t = ab(i0f,j)
ab(i0f,j) = ab(m1f,j)
ab(m1f,j) = t
END DO

i0f = i0m1 - 8
t = b(i0f)
b(i0f) = b(m1)
b(m1) = t
END IF

yy = ab(8,m1)
ab(8,m1) = 1.0
DO  j = m1 + 1, m1 + 8 - l
m1f = m18 - j
ab(m1f,j) = ab(m1f,j) / yy
END DO
b(m1) = b(m1) / yy

DO  i = 9, 14 - l
xx = ab(i,m1)
ab(i,m1) = 0.0
im1 = i + m1
DO  j = m1 + 1, m1 + 8 - l
ifq = im1 - j
m1f = m18 - j
ab(ifq,j) = ab(ifq,j) - ab(m1f,j) * xx
END DO
ifq = im1 - 8
b(ifq) = b(ifq) - b(m1) * xx
END DO

END DO
END DO

n44 = n4 - 4
DO  l = 1, 3
m1 = n44 + l
p = 0.0
DO  i = 8, 12 - l
IF ( ABS ( ab(i,m1) ) > ABS ( p ) ) THEN
p = ab(i,m1)
i0 = i
END IF
END DO
i0m1 = i0 + m1
m18 = m1 + 8

!      **********************************************************
!      ****************** 10/24/96 ******************************
!      **********************************************************
!      Replaced "if i0=8 goto 55" statement with if "i0<>8 then".
!      line "55 replaced by the endif.
!      **********************************************************
!      **********************************************************
!      **********************************************************
IF ( i0 /= 8 ) THEN
DO  j = m1, m1 + 4 - l
i0f = i0m1 - j
m1f = m18 - j
t = ab(i0f,j)
ab(i0f,j) = ab(m1f,j)
ab(m1f,j) = t
END DO
i0f = i0m1 - 8
t = b(i0f)
b(i0f) = b(m1)
b(m1) = t
END IF

yy = ab(8,m1)
ab(8,m1) = 1.0
DO  j = m1 + 1, m1 + 4 - l
m1f = m18 - j
ab(m1f,j) = ab(m1f,j) / yy
END DO
b(m1) = b(m1) / yy
DO  i = 9, 12 - l
xx = ab(i,m1)
ab(i,m1) = 0.0
im1 = i + m1
DO  j = m1 + 1, m1 + 4 - l
ifq = im1 - j
m1f = m18 - j
ab(ifq,j) = ab(ifq,j) - ab(m1f,j) * xx
END DO
ifq = im1 - 8
b(ifq) = b(ifq) - b(m1) * xx
END DO
END DO

yy = ab(8,n4)
ab(8,n4) = 1.0
b(n4) = b(n4) / yy
n3 = n4 - 1
n2 = n3 - 1
n1 = n2 - 1
x(n4) = b(n4)
x(n3) = b(n3) - ab(7,n4) * x(n4)
x(n2) = b(n2) - ab(7,n3) * x(n3) - ab(6,n4) * x(n4)
x(n1) = b(n1) - ab(7,n2) * x(n2) - ab(6,n3) * x(n3) - ab(5,n4) * x(n4)
DO  k = 1, n - 1
m4 = 4 * ( n - k )
m3 = m4 - 1
m2 = m3 - 1
m1 = m2 - 1
m48 = m4 + 8
m38 = m3 + 8
m28 = m2 + 8
m18 = m1 + 8
x(m4) = b(m4)
DO  m = m4 + 1, m4 + 4
x(m4) = x(m4) - ab(m48-m,m) * x(m)
END DO
x(m3) = b(m3)
DO  m = m3 + 1, m3 + 5
x(m3) = x(m3) - ab(m38-m,m) * x(m)
END DO
x(m2) = b(m2)
DO  m = m2 + 1, m2 + 6
x(m2) = x(m2) - ab(m28-m,m) * x(m)
END DO
x(m1) = b(m1)
DO  m = m1 + 1, m1 + 7
x(m1) = x(m1) - ab(m18-m,m) * x(m)
END DO
END DO
RETURN
END SUBROUTINE qcfel
!========================================================================
!========================================================================

SUBROUTINE coefft
!  ********************************************************************
!  See the paper by Liou, Fu and Ackerman (1988) for the formulation of
!  the delta-four-stream approximation in a homogeneous layer.
!  ********************************************************************
CALL coeff1
CALL coeff2
CALL coeff4
CALL coeffl
RETURN
END SUBROUTINE coefft
!========================================================================

SUBROUTINE coefft0
!  *****************************************************************
!  In the limits of no scattering ( Fu, 1991 ), fk1 = 1.0 / u(3) and
!  fk2 = 1.0 / u(4).
!  *****************************************************************

IMPLICIT NONE

!INTEGER :: i,ib,jj,j,k
 INTEGER :: i,   jj,j,k ! ib is dropped (12/19/2025) by SHam
REAL :: w,w1,w2,w3,t0,t1,u0q,f0,aa,zz,a1,z1,fk1,fk2,y,fw,dt,x


!COMMON /coedfi/ ib, w, w1, w2, w3, t0, t1, u0q, f0
 COMMON /coedfi/     w, w1, w2, w3, t0, t1, u0q, f0 !ib is dropped (12/19/2025) by SHam
COMMON /coedfl/ aa(4,4,2), zz(4,2), a1(4,4), z1(4), fk1, fk2
fk1 = 4.7320545
fk2 = 1.2679491
y = EXP ( - ( t1 - t0 ) / u0q )
fw = 0.5 * f0

DO  i = 1, 4
IF ( isl == 1 ) THEN
z1(i) = 0.0
zz(i,1) = 0.0
zz(i,2) = 0.0
ELSE
jj = 5 - i
z1(i) = fw / ( 1.0 + u(jj) / u0q )
zz(i,1) = z1(i)
zz(i,2) = z1(i) * y
END IF

!  ***************************************************************
!  ******************  10/24/96 **********************************
!  ***************************************************************
!  multiple references to 10 continue replaced by loops 11 and 12.
!  ***************************************************************
!  ***************************************************************
!  ***************************************************************
DO  j = 1, 4
a1(i,j) = 0.0
DO  k = 1, 2
aa(i,j,k) = 0.0
END DO
END DO
END DO

DO  i = 1, 4
j = 5 - i
a1(i,j) = 1.0
END DO

dt = t1 - t0
x = EXP ( - fk1 * dt )
y = EXP ( - fk2 * dt )
aa(1,4,1) = y
aa(2,3,1) = x
aa(3,2,1) = 1.0
aa(4,1,1) = 1.0
aa(1,4,2) = 1.0
aa(2,3,2) = 1.0
aa(3,2,2) = x
aa(4,1,2) = y

RETURN
END SUBROUTINE coefft0
!========================================================================
!========================================================================
SUBROUTINE coeff1
!  *********************************************************************
!  coefficient calculations for four first-order differential equations.
!  *********************************************************************

IMPLICIT NONE
!INTEGER :: i,j,ib
 INTEGER :: i,j       ! ib is dropped (12/19/2025) by SHam
REAL :: x,w0w,w1w,w2w,w3w,fw
REAL :: w,w1,w2,w3,t0,t1,u0q,f0,b,q1,q2,q3,fq
REAL :: c(4,5)

!COMMON /coedfi/ ib, w, w1, w2, w3, t0, t1, u0q, f0
 COMMON /coedfi/     w, w1, w2, w3, t0, t1, u0q, f0 !ib is dropped (12/19/2025) by SHam
COMMON /coedf1/ b(4,3)

x = 0.5 * w
w0w = x
w1w = x * w1
w2w = x * w2
w3w = x * w3


fw = 0 !?? not sure for LW ??
q1 = 0 !??
q2 = 0 !??
q3 = 0 !??


IF ( isl == 1 ) THEN ! SW
fw = u0q * u0q
q1 = - w1w * u0q
q2 = w2w * ( 1.5 * fw - 0.5 )
q3 = - w3w * ( 2.5 * fw - 1.5 ) * u0q
END IF




fq = 0.5 * w0w

DO  i = 3, 4
DO  j = 1, 4
c(i,j) = fq + w1w * p11d(i,j) + w2w * p22d(i,j) + w3w * p33d(i,j)
IF ( i == j ) THEN
c(i,j) = ( c(i,j) - 1.0 ) / u(i)
ELSE
c(i,j) = c(i,j) / u(i)
END IF
END DO
END DO

DO  i = 1, 4
IF ( isl == 1 ) THEN
c(i,5) = w0w + q1 * p1d(i) + q2 * p2d(i) + q3 * p3d(i)
ELSE
c(i,5) = 1.0
END IF
c(i,5) = c(i,5) / u(i)
END DO

b(1,1) = c(4,4) - c(4,1)
b(1,2) = c(4,4) + c(4,1)
b(2,1) = c(4,3) - c(4,2)
b(2,2) = c(4,3) + c(4,2)
b(3,1) = c(3,4) - c(3,1)
b(3,2) = c(3,4) + c(3,1)
b(4,1) = c(3,3) - c(3,2)
b(4,2) = c(3,3) + c(3,2)
b(1,3) = c(4,5) - c(1,5)
b(2,3) = c(3,5) - c(2,5)
b(3,3) = c(3,5) + c(2,5)
b(4,3) = c(4,5) + c(1,5)
RETURN
END SUBROUTINE coeff1
!========================================================================

SUBROUTINE coeff2
!  *****************************************************************
!  coefficient calculations for second order differential equations.
!  *****************************************************************
IMPLICIT NONE
!INTEGER :: ib !ib is dropped (12/19/2025) by SHam
REAL :: w,w1,w2,w3,t0,t1,u0q,f0,b,a,d,fw1,fw2,fw3,fw4
!COMMON /coedfi/ ib, w, w1, w2, w3, t0, t1, u0q, f0
 COMMON /coedfi/     w, w1, w2, w3, t0, t1, u0q, f0 !ib is dropped (12/19/2025) by SHam

COMMON /coedf1/ b(4,3)
COMMON /coedf2/ a(2,2,2), d(4)

fw1 = b(1,1) * b(1,2)
fw2 = b(2,1) * b(3,2)
fw3 = b(3,1) * b(2,2)
fw4 = b(4,1) * b(4,2)
a(2,2,1) = fw1 + fw2
a(2,1,1) = b(1,1) * b(2,2) + b(2,1) * b(4,2)
a(1,2,1) = b(3,1) * b(1,2) + b(4,1) * b(3,2)
a(1,1,1) = fw3 + fw4
a(2,2,2) = fw1 + fw3
a(2,1,2) = b(1,2) * b(2,1) + b(2,2) * b(4,1)
a(1,2,2) = b(3,2) * b(1,1) + b(4,2) * b(3,1)
a(1,1,2) = fw2 + fw4
d(1) = b(3,2) * b(4,3) + b(4,2) * b(3,3) + b(2,3) / u0q
d(2) = b(1,2) * b(4,3) + b(2,2) * b(3,3) + b(1,3) / u0q
d(3) = b(3,1) * b(1,3) + b(4,1) * b(2,3) + b(3,3) / u0q
d(4) = b(1,1) * b(1,3) + b(2,1) * b(2,3) + b(4,3) / u0q

RETURN
END SUBROUTINE coeff2
!========================================================================

SUBROUTINE coeff4
!  *****************************************************************
!  coefficient calculations for fourth-order differential equations.
!  *****************************************************************
IMPLICIT NONE
!INTEGER :: ib
REAL :: w,w1,w2,w3,t0,t1,u0q,f0,a,d,b1,c1,z,x
!COMMON /coedfi/ ib, w, w1, w2, w3, t0, t1, u0q, f0
 COMMON /coedfi/     w, w1, w2, w3, t0, t1, u0q, f0 !ib is dropped (12/19/2025) by SHam
COMMON /coedf2/ a(2,2,2), d(4)
COMMON /coedf4/ b1, c1, z(4)
x = u0q * u0q
b1 = a(2,2,1) + a(1,1,1)
c1 = a(2,1,1) * a(1,2,1) - a(1,1,1) * a(2,2,1)
z(1) = a(2,1,1) * d(3) + d(4) / x - a(1,1,1) * d(4)
z(2) = a(1,2,1) * d(4) - a(2,2,1) *d(3) + d(3) / x
z(3) = a(2,1,2) * d(1) + d(2) / x - a(1,1,2) * d(2)
z(4) = a(1,2,2) * d(2) - a(2,2,2) * d(1) + d(1) / x
RETURN
END SUBROUTINE coeff4
!========================================================================
!========================================================================

SUBROUTINE coeffl
!  ********************************
!  fk1 and fk2 are the eigenvalues.
!  ********************************

IMPLICIT NONE
!INTEGER :: ib,i
 INTEGER ::    i !ib is dropped (12/19/2025) by SHam
REAL :: w,w1,w2,w3,t0,t1,u0q,f0,a,d,b,b1,c1,z,x,aa,zz,a1,z1,fk1,fk2
REAL :: dt,fw,a2,b2,fw1,fw2,y,zx,fq0,fq1

!COMMON /coedfi/ ib, w, w1, w2, w3, t0, t1, u0q, f0
 COMMON /coedfi/     w, w1, w2, w3, t0, t1, u0q, f0 !ib is dropped (12/19/2025) by SHam
COMMON /coedf1/ b(4,3)
COMMON /coedf2/ a(2,2,2), d(4)
COMMON /coedf4/ b1, c1, z(4)
COMMON /coedfl/ aa(4,4,2), zz(4,2), a1(4,4), z1(4), fk1, fk2

dt = t1 - t0
x = SQRT ( b1 * b1 + 4.0 * c1 )
fk1 = SQRT ( ( b1 + x ) * 0.5 )
fk2 = SQRT ( ( b1 - x ) * 0.5 )
fw = u0q * u0q
x = 1.0 / ( fw * fw ) - b1 / fw - c1

!---------- 4/2/97 (4)
IF (ABS (x) < 1.0E-16) THEN
IF ( x < 0.0) THEN
x = -1.0E-6
ELSE
x = 1.0E-6
END IF
END IF
!---------- 4/2/97 (4)

fw = 0.5 * f0 / x
z(1) = fw * z(1)
z(2) = fw * z(2)
z(3) = fw * z(3)
z(4) = fw * z(4)
z1(1) = 0.5 * ( z(1) + z(3) )
z1(2) = 0.5 * ( z(2) + z(4) )
z1(3) = 0.5 * ( z(2) - z(4) )
z1(4) = 0.5 * ( z(1) - z(3) )
a2 = ( fk1 * fk1 - a(2,2,1) ) / a(2,1,1)
b2 = ( fk2 * fk2 - a(2,2,1) ) / a(2,1,1)
x = b(1,1) * b(4,1) - b(3,1) * b(2,1)
fw1 = fk1 / x
fw2 = fk2 / x
y = fw2 * ( b2 * b(2,1) - b(4,1) )
zx = fw1 * ( a2 * b(2,1) - b(4,1) )
a1(1,1) = 0.5 * ( 1 - y )
a1(1,2) = 0.5 * ( 1 - zx )
a1(1,3) = 0.5 * ( 1 + zx )
a1(1,4) = 0.5 * ( 1 + y )
y = fw2 * ( b(3,1) - b2 * b(1,1) )
zx = fw1 * ( b(3,1) - a2 * b(1,1) )
a1(2,1) = 0.5 * ( b2 - y )
a1(2,2) = 0.5 * ( a2 - zx )
a1(2,3) = 0.5 * ( a2 + zx )
a1(2,4) = 0.5 * ( b2 + y )
a1(3,1) = a1(2,4)
a1(3,2) = a1(2,3)
a1(3,3) = a1(2,2)
a1(3,4) = a1(2,1)
a1(4,1) = a1(1,4)
a1(4,2) = a1(1,3)
a1(4,3) = a1(1,2)
a1(4,4) = a1(1,1)

IF ( isl == 1 ) THEN
fq0 = EXP ( - t0 / u0q )
fq1 = EXP ( - t1 / u0q )
ELSE
fq0 = 1.0
fq1 = EXP ( - dt / u0q )
END IF
x = EXP ( - fk1 * dt )
y = EXP ( - fk2 * dt )

DO  i = 1, 4
zz(i,1) = z1(i) * fq0
zz(i,2) = z1(i) * fq1
aa(i,1,1) = a1(i,1)
aa(i,2,1) = a1(i,2)
aa(i,3,1) = a1(i,3) * x
aa(i,4,1) = a1(i,4) * y
aa(i,3,2) = a1(i,3)
aa(i,4,2) = a1(i,4)
aa(i,1,2) = a1(i,1) * y
aa(i,2,2) = a1(i,2) * x
END DO
RETURN
END SUBROUTINE coeffl



!========================================================================

!SUBROUTINE qftisf ( ib, eex , omeex )
 SUBROUTINE qftisf (     eex , omeex ) !! ib is dropped (12/19/2025) by SHam
! 2/4 stream method of LW
! quadra,edding,hemisp,mquadra should be properly assigned

! 6-24-98 (8)
! *********************************************************************
! In this subroutine, the two- and four- stream combination  scheme  or
! the source function technique (Toon et al. 1989) is used to calculate
! the IR radiative fluxes. The exponential approximation for the Planck
! function in optical depth is used ( Fu, 1991).
! At IR wavelengths, the two-stream results are not exact in the limit
! of no scattering. It also introduces large error in the case of sca-
! ttering. Since the no-scattering limit is of considerable significance
! at IR wavelengths, we have used  the source function technique  that
! would be exact in the limit of the pure absorption and would also en-
! hance the accuracy of the two-stream approach when scattering occurs
! in the IR wavelengths.
! Here, we use nq Gauss points to obtain the fluxes: when nq=2, we use
! double Gaussian quadrature as in Fu and Liou (1993) for  four-stream
! approximation; when nq = 3, we use the regular Gauss quadrature  but
! u1*w1+u2*w2+u3*w3=1.0.
! The upward radiance at the cosine of zenith angle, ur, in the IR
! atmospheric window 800-980 cm**-1, 980-1100 cm**-1, 1100-1250 cm**-1
! is calculated based on equation (2.25) in Fu et al. (1997). 6-24-98.

! *********************************************************************
IMPLICIT NONE

!INTEGER, INTENT(IN OUT)                  :: ib    ! ib is dropped (12/19/2025) by SHam
REAL, INTENT(IN)                         :: eex
REAL, INTENT(IN)                         :: omeex



INTEGER :: n,m,i,j,i1
INTEGER, PARAMETER :: nq = 2
REAL :: ww1,ww2,ww3,ww4,ww,tt,w1,w2,w3,w,t
REAL :: lamdan,gamman,caddn,cminn,caddn0,cminn0,aa,bb,expn
REAL :: g1g2n,fkbn,ffu,ffd,u0q,f0, asbs,xx,ugts1
REAL :: t0,q1,q2,x,y,z,y1,yy
REAL :: fg(maxlay), fh(maxlay), fj(maxlay), fk(maxlay)
REAL :: alfa(maxlay+1), beta(maxlay)
REAL :: fiu(maxlev,nq), fid(maxlev,nq),ub(maxlay,nq)
REAL :: fx(maxlay,nq), fy(maxlay), fz1(maxlay,nq), fz2(maxlay,nq)

REAL :: fuq1(maxlay), fuq2(maxlay)
REAL :: ug(nq), wg(nq), ugwg(nq)

COMMON /dfsin/ ww1(maxlay), ww2(maxlay), ww3(maxlay), ww4(maxlay),  &
ww(maxlay), tt(maxlay)
COMMON /qccfei/ w1(maxlay), w2(maxlay), w3(maxlay), w(maxlay),  &
t(maxlay), u0q(maxlay), f0(maxlay)
COMMON / gtscoe / lamdan(maxlay), gamman(maxlay), caddn(maxlay),  &
cminn(maxlay), caddn0(maxlay), cminn0(maxlay),  &
aa(maxlay), bb(maxlay), expn(maxlay), g1g2n(maxlay), fkbn(maxlay)
COMMON /dfsout/ ffu(maxlev), ffd(maxlev)
! 6-24-98 (9/10a)
REAL :: fiur
REAL :: timt0
REAL :: fxr(maxlay), fz1r(maxlay), fz2r(maxlay), ubr(maxlay)
integer :: mdfs
real :: ur



COMMON /radiance/ fiur(maxlay)
! 6-24-98 (9/10a)

!COMMON /planci/ bf(nv1x), bs

DATA ug / 0.2113248, 0.7886752 /
DATA wg / 0.5, 0.5 /
DATA ugwg / 0.105662, 0.394338 /

!(06/06/2025)
quadra=.false.
hemisp=.true. !origial
edding=.false.
mquadr=.false. !somehow initial Ed5 has this option, but CRS4 had the hemis option

!STOP ' Code LW Fu 2/4 stream solver'

!ur =  1.0 ! fi%ur  ! cos vza for a radiance computation TBD
ur =  0.2 ! fi%ur  ! cos vza for a radiance computation TBD

n = nv
m = nv1
!n = ndfs
mdfs = m
asbs = plnk%bs * eex
!print*,"Sfc Emission",plnk%bs,eex


ww1(1:nv) = dfsin%wc1(1:nv)
ww2(1:nv) = dfsin%wc2(1:nv)
ww3(1:nv) = dfsin%wc3(1:nv)
ww4(1:nv) = dfsin%wc4(1:nv)

ww(1:nv) = dfsin%wc(1:nv) !SSA

tt(1:nv) = dfsin%TT(1:nv)

!      print'(a2,i2,40G10.3)','TT',ib,tt(1:nv)


IF ( mquadr ) THEN
ugts1 = 0.60241
ELSE
ugts1 = 0.5
END IF
!n = ndfs
!m = mdfs

asbs = plnk%bs * eex
CALL adjust2
t0 = 0.0

DO i = 1, n
q1 = ALOG ( plnk%bf(i+1) / plnk%bf(i) )

! Paul Stackhouse: July 5, 98
!          q2 = 1.0 / ( t(i) - t0 )
timt0 = t(i) - t0
IF (timt0 < 1.0E-12) timt0 = 1.0E-12
q2 = 1.0 / timt0
! Paul Stackhouse: July 5, 98

IF ( mquadr ) THEN
f0(i) = 1.66 * ( 1.0 - w(i) ) * plnk%bf(i)
ELSE
f0(i) = 2.0 * ( 1.0 - w(i) ) * plnk%bf(i)
END IF
IF ( ABS(q1) <= 1.0E-10 ) THEN
u0q(i) = - 1.0E+10 / q2
ELSE
u0q(i) = - 1.0 / ( q1 * q2 )
END IF
t0 = t(i)
beta(i) = - 1.0 / u0q(i)
END DO

!CALL qccgts_lw ( ib, asbs , omeex)
!CALL qccgts ( ib, asbs , omeex) !(05/30/2025)
 CALL qccgts (     asbs , omeex) !! ib is dropped (12/19/2025) by SHam

IF (fi%ierror /= 0) RETURN
DO i = 1, n
x = ( 1.0 - w(i) ) * w(i) / fkbn(i) / ugts1
y1 = w1(i) / 3.0
y = g1g2n(i)
z = -y1 * beta(i)
fuq1(i) = x * ( y - z ) + 1.0 - w(i)
fuq2(i) = x * ( y + z ) + 1.0 - w(i)
END DO

DO i = 1, n + 1
alfa(i) = 6.2832 * plnk%bf(i)
END DO

DO i = 1, n
x = lamdan(i) * ugts1
y = gamman(i) * ( 1.0 + x )
z = 1.0 - x
fg(i) = aa(i) * ( z + z )
fh(i) = bb(i) * ( y + y )
fj(i) = aa(i) * ( y + y )
fk(i) = bb(i) * ( z + z )
END DO

DO j = 1, nq
fid(1,j) = 0.0
END DO

DO j = 1, nq
t0 = 0.0
DO i = 2, mdfs
i1 = i - 1
fx(i1,j) = EXP ( - ( t(i1) - t0 ) / ug(j) )
fy(i1) = expn(i1)
xx = lamdan(i1) * ug(j)
IF (xx == 1.0) xx = .99999
fz1(i1,j) = ( 1.0 - fx(i1,j) * fy(i1) ) / ( xx + 1.0 )
fz2(i1,j) = ( fx(i1,j) - fy(i1) ) / ( xx - 1.0 )
ub(i1,j) = ug(j) * beta(i1)

!---------- 4/2/97 (7)
IF (ub(i1,j) == -1.0) ub(i1,j) = -1.001
!---------- 4/2/97 (7)

fid(i,j) = fid(i1,j) * fx(i1,j) + fj(i1) * fz1(i1,j) +  &
fk(i1) * fz2(i1,j) + fuq2(i1) / ( ub(i1,j) + 1.0 ) *  &
( alfa(i) - alfa(i1) * fx(i1,j) )
t0 = t(i1)
END DO
END DO

yy = 0.0
DO j = 1, nq
yy = yy + ugwg(j) * fid(mdfs,j)
END DO

!      xx = yy * ( 1.0 - eex ) * 2.0 + 6.2831854 * eex * bs
xx = yy * ( omeex ) * 2.0 + 6.2831854 * eex * plnk%bs

DO j = 1, nq
fiu(mdfs,j) = xx
END DO
! 6-24-98 (11)
fiur(mdfs) = xx
! 6-24-98 (11)
DO j = 1, nq
DO i = mdfs - 1, 1, -1
IF (ub(i,j) == 1.0) ub(i,j) = 1.0001
fiu(i,j) = fiu(i+1,j) * fx(i,j) + fg(i) * fz2(i,j) + fh(i) * fz1(i,j) +  &
fuq1(i) / ( ub(i,j) - 1.0 ) * ( alfa(i+1) * fx(i,j) - alfa(i) )
END DO
END DO

DO i = 1, mdfs
ffu(i) = 0.0
ffd(i) = 0.0
END DO

DO i = 1, mdfs
DO j = 1, nq
ffu(i) = ffu(i) + ugwg(j) * fiu(i,j)
ffd(i) = ffd(i) + ugwg(j) * fid(i,j)
END DO
END DO
! 6-24-98 (12)
!! if ( ib .eq. 11 .or. ib .eq. 12 .or. ib .eq. 13 ) then
IF ( ur == 0.5 ) THEN
ur = 0.500001
END IF
t0 = 0.0
DO i = 2, mdfs
i1 = i - 1
fxr(i1) = EXP ( - ( t(i1) - t0 ) / ur )
xx = lamdan(i1) * ur
IF (xx == 1.0) xx = .99999
fz1r(i1) = ( 1.0 - fxr(i1) * fy(i1) ) / ( xx + 1.0 )
fz2r(i1) = ( fxr(i1) - fy(i1) ) / ( xx - 1.0 )
ubr(i1) = ur * beta(i1)
t0 = t(i1)
END DO
DO i = mdfs - 1, 1, -1
IF (ubr(i) == 1.0) ubr(i) = 1.0001
fiur(i) = fiur(i+1) * fxr(i) + fg(i) * fz2r(i) + fh(i) * fz1r(i) +  &
fuq1(i) / ( ubr(i) - 1.0 ) * ( alfa(i+1) * fxr(i) - alfa(i) )
END DO
! else
! do i = 1, mdfs
!           fiur(i) = 0.0
! enddo
! endif
! 6-24-98 (12)

dfsout%ffd(1:nv1)  = real(ffd(1:nv1))
dfsout%ffu(1:nv1)  = real(ffu(1:nv1))
dfsout%bf(1:nv1)  = real(plnk%bf(1:nv1))
dfsout%bs        = real(plnk%bs)

!print*,ib
!print'(10f8.2)',ffu(1:nv1)
!print'(10f8.2)',ffd(1:nv1)

!print*,'inside qftisf'
! print*,isl,ib,'asbs, omeex',asbs, omeex
! print'(10f8.2)',ffu(1:nv1)
! print'(10f8.2)',ffd(1:nv1)
! print'(10f8.2)',plnk%bf(1:nv1)
! print'(10f8.2)',plnk%bs


RETURN
END SUBROUTINE qftisf

!========================================================================

SUBROUTINE adjust2
!  *****************************************************************
!  In this subroutine, we incorporate a delta-function adjustment to
!  account for the  forward  diffraction  peak in the context of the
!  two-stream approximation ( Liou, Fu and Ackerman, 1988 ).  w1(n),
!  w(n), and t(n) are the adjusted parameters.
!  *****************************************************************
IMPLICIT NONE

INTEGER :: i,n
REAL :: ww1,ww2,ww3,ww4,ww,tt,w1,w2,w3,w,t,u0a,tt0,f,fw,f0a
REAL :: dtt(maxlay), dt(maxlay) = 0.0

COMMON /dfsin/ ww1(maxlay), ww2(maxlay), ww3(maxlay), ww4(maxlay),  &
ww(maxlay), tt(maxlay)
COMMON /qccfei/ w1(maxlay), w2(maxlay), w3(maxlay), w(maxlay),  &
t(maxlay), u0a(maxlay), f0a(maxlay)

n = nv
tt0 = 0.0



DO  i = 1, n
 f = ww2(i) / 5.0
 fw = 1.0 - f * ww(i)
 w1(i) = ( ww1(i) - 3.0 * f ) / ( 1.0 - f )
 w(i) = ( 1.0 - f ) * ww(i) / fw
 dtt(i) = tt(i) - tt0
 tt0 = tt(i)
dt(i) = dtt(i) * fw
END DO

!     print*,'inside adjust2'
!     print*,'original tau',dtt(1:n)
!     print*,'scaled tau',dt(1:n)
!     print*,'original ssa',ww(1:n)
!     print*,'scaled ssa',w(1:n)
!     print*,'truncation fact',ww2(1:n)/5.
!     print*,'origina w1',ww1(1:n)
!     print*,'truncated w1',w1(1:n)

t(1) = dt(1)

DO  i = 2, n
t(i) = dt(i) + t(i-1)
END DO

RETURN
END SUBROUTINE adjust2
!========================================================================
!========================================================================

!SUBROUTINE qccgts_lw ( ib, asbs, omeex )
!SUBROUTINE qccgts ( ib, asbs, omeex )
 SUBROUTINE qccgts (     asbs, omeex ) !! ib is dropped (12/19/2025) by SHam
!  ********************************************************************
!  In the solar band  asbs is the surface albedo, while in the infrared
!  band asbs is  blackbody intensity emitted at the surface temperature
!  times surface emissivity.  In this subroutine,  the generalized two-
!  stream is applied to nonhomogeneous atmospheres. eex is the IR
!  surface emissivity.
!  ********************************************************************

IMPLICIT NONE
!INTEGER, INTENT(IN)                      :: ib ! ib is dropped (12/19/2025) by SHam
REAL, INTENT(IN)                         :: asbs
!REAL, INTENT(IN)                     :: eex
REAL, INTENT(IN)                         :: omeex


!INTEGER ::  k,ibn,k1,k2
 INTEGER ::  k,    k1,k2 !! ib is dropped (12/19/2025) by SHam

INTEGER, PARAMETER :: ndfs2x = maxlay * 2
REAL :: lamdan,w1,w2,w3,w,t,u0q,f0,wn,w1n,w2n
REAL :: w3n,t0n,t1n,u0n, f0n,gamman,caddn,cminn,caddn0,cminn0
REAL :: aa,bb,expn,g1g2n,fkbn, wm1,wm2,rsfc,ssfc
REAL :: a(ndfs2x), b(ndfs2x), c(ndfs2x), r(ndfs2x), u(ndfs2x)
REAL :: xn(maxlay)
REAL :: yn(maxlay), zn(maxlay),gam(ndfs2x)
INTEGER :: ndfs2

COMMON /qccfei/ w1(maxlay), w2(maxlay), w3(maxlay), w(maxlay),t(maxlay), u0q(maxlay), f0(maxlay)
!COMMON /coedfi/ ibn, wn, w1n, w2n, w3n, t0n, t1n, u0n, f0n
 COMMON /coedfi/      wn, w1n, w2n, w3n, t0n, t1n, u0n, f0n !ib is dropped (12/19/2025) by SHam
COMMON / gtscoe / lamdan(maxlay), gamman(maxlay), caddn(maxlay),  &
cminn(maxlay), caddn0(maxlay), cminn0(maxlay),  &
aa(maxlay), bb(maxlay), expn(maxlay), g1g2n(maxlay), fkbn(maxlay)


ndfs2 = 2*nv

!ibn = ib !! ib is dropped (12/19/2025) by SHam
DO  k = 1, nv
wn = w(k)
w1n = w1(k)

IF ( k == 1 ) THEN
t0n = 0.0
ELSE
t0n = t(k-1)
END IF

t1n = t(k)
u0n = u0q(k)
f0n = f0(k)





CALL cfgts ( lamdan(k), gamman(k), caddn0(k), caddn(k),  &
cminn0(k), cminn(k), g1g2n(k) , fkbn(k))

expn(k) = EXP ( - lamdan(k) * ( t1n - t0n ) )
xn(k) = gamman(k) * expn(k)
yn(k) = ( expn(k) - gamman(k) ) / ( xn(k) - 1.0 )
zn(k) = ( expn(k) + gamman(k) ) / ( xn(k) + 1.0 )
END DO

a(1) = 0.0
b(1) = xn(1) + 1.0
c(1) = xn(1) - 1.0
r(1) = - cminn0(1)
DO  k = 1, nv - 1
k1 = k + k
k2 = k + k + 1
a(k1) = 1.0 + xn(k) - yn(k+1) * ( gamman(k) + expn(k) )
b(k1) = 1.0 - xn(k) - yn(k+1) * ( gamman(k) - expn(k) )
c(k1) = yn(k+1) * ( 1.0 + xn(k+1) ) - expn(k+1) - gamman(k+1)
r(k1) = caddn0(k+1) - caddn(k) - yn(k+1) * ( cminn0(k+1) - cminn(k) )
a(k2) = gamman(k) - expn(k) - zn(k) * ( 1.0 - xn(k) )
b(k2) = -1.0 - xn(k+1) + zn(k) * ( expn(k+1) + gamman(k+1) )
c(k2) = zn(k) * ( expn(k+1) - gamman(k+1) ) - xn(k+1) + 1.0
r(k2) = cminn0(k+1) - cminn(k) - zn(k) * ( caddn0(k+1) - caddn(k) )
END DO
IF ( isl == 1 ) THEN
rsfc = asbs
ssfc = 3.1415927 * u0q(1) * EXP(-t(nv)/u0q(1)) * rsfc * f0(1)
ELSE
!        rsfc = 1.0 - eex
rsfc = omeex
ssfc = 3.1415927 * asbs
END IF

!print*,'inside qccfts',isl,ib,'rsfc,ssfc',rsfc,ssfc,'nv',nv

wm1 = 1.0 - rsfc * gamman(nv)
wm2 = xn(nv) - rsfc * expn(nv)
a(ndfs2) = wm1 + wm2
b(ndfs2) = wm1 - wm2
c(ndfs2) = 0.0
r(ndfs2) = rsfc * cminn(nv) - caddn(nv) + ssfc
CALL tridag ( a, b, c, r, u, gam, ndfs2 )
IF (fi%ierror /= 0) RETURN
DO  k = 1, nv
k1 = k + k - 1
k2 = k + k
aa(k) = u(k1) + u(k2)
bb(k) = u(k1) - u(k2)
END DO

RETURN
!END SUBROUTINE qccgts_lw
END SUBROUTINE qccgts

!========================================================================
!========================================================================

SUBROUTINE cfgts0 ( gamma1, gamma2, gamma3, gamma4, ugts1 )
!  *********************************************************************
!  This subroutine is used to calculate the Coefficients For Generalized
!  Two-Stream scheme. We can make choices between Eddington, quadrature
!  and  hemispheric  mean  schemes through  logical variables 'edding',
!  'quadra', and 'hemisp'.  The Eddington and quadrature schemes are
!  discussed in detail by Liou (1992).  The hemispheric mean scheme is
!  derived by assuming that the phase function is equal to 1 + g in the
!  forward scattering hemisphere and 1 - g  in the backward scattering
!  hemisphere where g is the asymmetry factor. The hemispheric mean is
!  only used for infrared wavelengths (Toon et al. 1989).

!   11/4/95

!  *********************************************************************

IMPLICIT NONE
REAL, INTENT(OUT)                        :: gamma1
REAL, INTENT(OUT)                        :: gamma2
REAL, INTENT(OUT)                        :: gamma3
REAL, INTENT(OUT)                        :: gamma4
REAL, INTENT(OUT)                        :: ugts1


!INTEGER :: ib !ib is dropped (12/19/2025) by SHam
REAL :: w,w1,w2,w3,t0,t1,u0q,f0,x,y
REAL :: z

!COMMON /coedfi / ib, w, w1, w2, w3, t0, t1, u0q, f0
 COMMON /coedfi /     w, w1, w2, w3, t0, t1, u0q, f0 !ib is dropped (12/19/2025) by SHam

!~print*,'inside  cfgts0',ib, w, w1, w2, w3, t0, t1, u0q, f0

IF ( edding ) THEN
x = 0.25 * w1
y = w * x
gamma1 = 1.75 - w - y
gamma2 = - 0.25 + w - y
gamma3 = 0.0
gamma4 = 0.0
IF ( isl == 1 ) THEN
gamma3 = 0.5 - x * u0q
gamma4 = 1.0 - gamma3
END IF
ugts1 = 0.5
END IF

IF ( quadra ) THEN
x = 0.866 * w
y = 0.2887 * w1
z = y * w
gamma1 = 1.732 - x - z
gamma2 = x - z
gamma3 = 0.0
gamma4 = 0.0
IF ( isl == 1 ) THEN
gamma3 = 0.5 - y * u0q
gamma4 = 1.0 - gamma3
END IF
ugts1 = 0.57735
END IF

IF ( hemisp ) THEN
x = w * w1 / 3.0
gamma1 = 2.0 - w - x
gamma2 = w - x
gamma3 = 0.0
gamma4 = 0.0
ugts1 = 0.5
END IF

IF ( mquadr ) THEN
y = 0.2767 * w
x = y + y + y
z = y * w1
gamma1 = 1.66 - x - z
gamma2 = x - z
gamma3 = 0.0
gamma4 = 0.0
ugts1 = 0.6024
END IF

!print*,'edding',edding,x,y,gamma1,gamma2,gamma3,gamma4,ugts1,x,u0q

RETURN
END SUBROUTINE cfgts0
!========================================================================
!========================================================================

SUBROUTINE cfgts ( lamda, gamma, cadd0, cadd1, cmin0, cmin1, g1g2, fkb )
!  *********************************************************
!  This subroutine is used to calculate the Coefficients For
!  Generalized Two-Stream scheme.
!  11/4/95
!  ***********************************************************

IMPLICIT NONE
REAL, INTENT(OUT)                        :: lamda
REAL, INTENT(OUT)                        :: gamma
REAL, INTENT(OUT)                        :: cadd0
REAL, INTENT(OUT)                        :: cadd1
REAL, INTENT(OUT)                        :: cmin0
REAL, INTENT(OUT)                        :: cmin1
REAL, INTENT(OUT)                        :: g1g2
REAL, INTENT(OUT)                        :: fkb


!INTEGER :: ib   !ib is dropped (12/19/2025) by SHam
REAL :: w,w1,w2,w3,t0,t1,u0q,f0,gamma1,gamma2
REAL :: gamma3,gamma4,ugts1, alfa,beta
REAL :: fw, x,z,fq

!COMMON /coedfi/ ib, w, w1, w2, w3, t0, t1, u0q, f0
 COMMON /coedfi/     w, w1, w2, w3, t0, t1, u0q, f0 !ib is dropped (12/19/2025) by SHam

CALL cfgts0 ( gamma1, gamma2, gamma3, gamma4, ugts1 )
lamda = SQRT ( ( gamma1 + gamma2 ) * ( gamma1 - gamma2 ) )
gamma = gamma2 / ( gamma1 + lamda )
g1g2 = gamma1 + gamma2
fq = 1.0 / u0q

x = EXP ( - fq * ( t1 - t0 ) )
z = lamda * lamda - fq * fq

!---------- 4/2/97 (6)
IF (z == 0.0) z = 0.001
!---------- 4/2/97 (6)

fkb = z

IF ( isl == 1 ) THEN
alfa = gamma3
beta = gamma4
fw = 3.1415927 * f0 * w * EXP ( - fq * t0 )
cadd0 = fw * ( ( gamma1 - fq ) * alfa + beta * gamma2 ) / z
cmin0 = fw * ( ( gamma1 + fq ) * beta + alfa * gamma2 ) / z
ELSE
fw = 3.1415927 * f0
cadd0 = fw * ( g1g2 - fq ) / z
cmin0 = fw * ( g1g2 + fq ) / z
END IF

cadd1 = cadd0 * x
cmin1 = cmin0 * x
RETURN
END SUBROUTINE cfgts
!========================================================================
!========================================================================

SUBROUTINE tridag ( a, b, c, r, u, gam, n )
! *******************************************************************

!   | b1 c1 0  ...                |   | u1   |   | r1   |
!   | a2 b2 c2 ...                |   | u2   |   | r2   |
!   |          ...                | . | .    | = | .    |
!   |          ... an-1 bn-1 cn-1 |   | un-1 |   | rn-1 |
!   |              0    an   bn   |   | un   |   | rn   |

! This  subroutine solves for  a vector U of length N the tridiagonal
! linear set given by above equation. A, B, C and R are input vectors
! and are not modified (Numerical Recipes by Press et al. 1989).
! *******************************************************************

IMPLICIT NONE
REAL, INTENT(IN)                         :: a(n)
REAL, INTENT(IN)                         :: b(n)
REAL, INTENT(IN)                         :: c(n)
REAL, INTENT(IN)                         :: r(n)
REAL, INTENT(OUT)                        :: u(n)
REAL, INTENT(OUT)                        :: gam(n)
INTEGER, INTENT(IN)                      :: n

INTEGER :: j
REAL :: bet

IF ( b(1) == 0. ) THEN
fi%ierror = 1
RETURN
END IF
!  *********************************************************
!  If this happens then you should rewrite your equations as
!  a set of order n-1, with u2 trivially eliminated.
!  *********************************************************
bet = b(1)
u(1) = r(1) / bet

!  ***************************************
!  Decomposition and forward substitution.
!  ***************************************
DO  j = 2, n
gam(j) = c(j-1) / bet
bet = b(j) - a(j) * gam(j)
IF ( bet == 0. ) THEN
fi%ierror = 2
RETURN
END IF
!      ---------------------------------------
!      Algorithm fails; see Numerical Recipes.
!      ---------------------------------------
u(j) = ( r(j) - a(j) * u(j-1) ) / bet
END DO

!  ****************
!  Backsubstitution
!  ****************
DO  j = n - 1, 1, -1
u(j) = u(j) - gam(j+1) * u(j+1)
END DO

RETURN
END SUBROUTINE tridag
!========================================================================
! Seung-Hee Ham (05/29/2025) ! 
! Following subroutines are added from ff_fu_sw_solver_v5.f90
!========================================================================
!========================================================================
!SUBROUTINE qfts_fu ( ib, asx, f0 )
 SUBROUTINE qfts_fu (     asx, f0 ) !!ib is dropped (12/19/2025) by SHam
! 4-stream for SW

!  *******************************************************************
!  The delta-four-stream approximation for nonhomogeneous atmospheres
!  in the solar wavelengths (Fu, 1991). The input parameters are ndfs,
!  mdfs, and ndfs4 through 'para.file',  ib, asx, u0, f0 for solar and
!  ib, bf, bs, ee for IR through arguments of  'qfts' and 'qfti', and
!  ww1(ndfs), ww2(ndfs), ww3(ndfs), ww4(ndfs), ww(ndfs), and tt(ndfs)
!  through common statement 'dfsin'.
!  *******************************************************************

IMPLICIT NONE
!INTEGER, INTENT(IN OUT)                  :: ib  !!ib is dropped (12/19/2025) by SHam
REAL, INTENT(IN)                         :: asx
REAL, INTENT(IN)                         :: f0


INTEGER :: n,m,i,k,jj,ii
REAL :: ww1,ww2,ww3,ww4,ww,tt,w1,w2,w3,w,t,u0a,f0a
REAL :: fk1,fk2,a4,z4,g4,ffu,ffd, asbs
REAL :: x(4), fiq(4),eex,omeex,fw1,fw2,fw3,y,y1,fw4

!---------- 10/28/96 (5)
REAL :: ffdr, ffdf, ydr
COMMON /dirdiff/ ffdr(maxlev), ffdf(maxlev)
!---------- 10/28/96 (5)


COMMON /dfsin/ ww1(maxlay), ww2(maxlay), ww3(maxlay), ww4(maxlay), ww(maxlay), tt(maxlay)

COMMON /qccfei/ w1(maxlay), w2(maxlay), w3(maxlay), w(maxlay), t(maxlay), u0a(maxlay), f0a(maxlay)
COMMON /qccfeo/ fk1(maxlay), fk2(maxlay), a4(4,4,maxlay),  &
z4(4,maxlay), g4(4,maxlay)
COMMON /dfsout/ ffu(maxlev), ffd(maxlev)


n = nv
m = nv1
eex = 0.0
omeex = 1.0
asbs = asx


ww1(1:nv) = dfsin%wc1(1:nv)
ww2(1:nv) = dfsin%wc2(1:nv)
ww3(1:nv) = dfsin%wc3(1:nv)
ww4(1:nv) = dfsin%wc4(1:nv)

ww(1:nv) = dfsin%wc(1:nv) !SSA

tt(1:nv) = dfsin%TT(1:nv)

!print*,'inside qfts'
!print*,'ww1(1:nv)',ww1(1:nv)
!print*,'ww2(1:nv)',ww2(1:nv)
!print*,'ww3(1:nv)',ww3(1:nv)
!print*,'ww4(1:nv)',ww4(1:nv)
!print*,'ww(1:nv)',ww(1:nv)
!print*,'tt(1:nv)',tt(1:nv)

!print*,'u0=',u0
!print*,'f0=',f0
!print*,'asbs',asbs
!print*,'omeex',omeex
!print*,'nv=',nv,'nv1',nv1


CALL adjust4
DO  i = 1, n
u0a(i) = u0
f0a(i) = f0
END DO

!CALL qccfe ( ib, asbs, omeex)
 CALL qccfe (     asbs, omeex) !!ib is dropped (12/19/2025) by SHam

fw1 = 0.6638961
fw2 = 2.4776962
fw3 = u0 * 3.14159 * f0
DO  i = 1, m
IF ( i == 1 ) THEN
x(1) = 1.0
x(2) = 1.0
x(3) = EXP ( - fk1(1) * t(1) )
x(4) = EXP ( - fk2(1) * t(1) )
k = 1
y = 1.0
!---------- 10/28/96 (6a)
ydr=1.0
!---------- 10/28/96 (6a)
ELSE IF ( i == 2 ) THEN
x(1) = EXP ( - fk2(1) * t(1) )
x(2) = EXP ( - fk1(1) * t(1) )
x(3) = 1.0
x(4) = 1.0
k = 1
y = EXP ( - t(1) / u0 )
!---------- 10/28/96 (6b)
ydr = EXP ( - tt(1) / u0 )
!---------- 10/28/96 (6b)
ELSE
k = i - 1
y1 = t(k) - t(k-1)
x(1) = EXP ( - fk2(k) * y1 )
x(2) = EXP ( - fk1(k) * y1 )
x(3) = 1.0
x(4) = 1.0
y = EXP ( - t(k) / u0 )
!---------- 10/28/96 (6c)
ydr = EXP ( - tt(k) / u0 )
!---------- 10/28/96 (6c)
END IF
DO  jj = 1, 4
fiq(jj) = z4(jj,k) * y
END DO

DO  ii = 1, 4
fw4 = g4(ii,k) * x(ii)
DO  jj = 1, 4
fiq(jj) = fiq(jj) + a4(jj,ii,k) * fw4
END DO
END DO

ffu(i)= fw1 * fiq(2) + fw2 * fiq(1)
ffd(i)= fw1 * fiq(3) + fw2 * fiq(4) + fw3 * y
!---------- 10/28/96 (7)
ffdr(i) = fw3 * ydr
ffdf(i) = ffd(i) - ffdr(i)
!---------- 10/28/96 (7)


END DO


dfsout%ffd(1:nv1)  = real(ffd(1:nv1))
dfsout%ffu(1:nv1)  = real(ffu(1:nv1))
dfsout%ffdr(1:nv1)  = real(ffdr(1:nv1))
dfsout%ffdf(1:nv1)  = real(ffdf(1:nv1))



!print*,'inside qfts_fu'
!print*,'ISL',isl,'asbs,omeex,u0,f0',asbs,omeex,u0,f0
!PRINT'(A10,/,4(10es9.2,/))','fdn:',ffd(1:nv1)
!PRINT'(A10,/,4(10es9.2,/))','fup:',ffu(1:nv1)
!PRINT'(A10,/,4(10es9.2,/))','dir:',ffdr(1:nv1)
!PRINT'(A10,/,4(10es9.2,/))','dif:',ffdf(1:nv1)
!print*,'ffu(1:nv1)',ffu(1:nv1)
!print*,'ffd(1:nv1)',ffd(1:nv1)
!print*,'ffdr(1:nv1)',ffdr(1:nv1)
!print*,'ffdf(1:nv1)',ffdf(1:nv1)
!stop 'QFTS FU'


RETURN
END SUBROUTINE qfts_fu

!----generated from Ed4 code to run the 2-stream mode----
! (By SHam, 05/30/2025)
!========================================================================
!subroutine qftsts_fu ( ib, asx, f0 )
 subroutine qftsts_fu (     asx, f0 ) !!ib is dropped (12/19/2025) by SHam
! Two-stream for SW.
! edding, hemisp, should be assigned.

! **********************************************************************
! The generalized two stream approximation for nonhomgeneous atmospheres
! in  the  solar  wavelengths.  The  input  parameters are those through
! 'para.file', through argument of 'qftsts' and through common statement
! 'dfsin' and 'gtslog'.
! **********************************************************************
IMPLICIT NONE
!INTEGER, INTENT(IN)                  :: ib !  !ib is dropped (12/19/2025) by SHam
REAL, INTENT(IN)                         :: asx!(NEW) moved here for better visibility)
REAL, INTENT(IN)                         :: f0!(NEW) moved here for better visibility)

integer n,m,i,k
real ww1,ww2,ww3,ww4,ww,tt,w1,w2,w3,w,t,u0a,f0a
real lamdan,gamman,caddn,cminn,caddn0,cminn0,aa,bb,expn
real g1g2n,fkbn,ffu,ffd,eex,omeex,asbs,fw3,xx
real yy(maxlay) !  (NEW) ndfsx --> maxlay

!---------- 10/28/96 (80
 real ffdr,ffdf,yydr(maxlay) !(NEW) ndfsx --> maxlay
 common /dirdiff/ ffdr(maxlev), ffdf(maxlev) ! ! (NEW)  nv1x -> maxlev
!---------- 10/28/96 (8)


!(NEW) : ndfsx --> maxlay
common /dfsin/ ww1(maxlay), ww2(maxlay), ww3(maxlay), ww4(maxlay), &
     &                     ww(maxlay), tt(maxlay)
common /qccfei/ w1(maxlay), w2(maxlay), w3(maxlay), w(maxlay), &
     &                      t(maxlay), u0a(maxlay), f0a(maxlay)
common / gtscoe / lamdan(maxlay), gamman(maxlay), caddn(maxlay), &
     &            cminn(maxlay), caddn0(maxlay), cminn0(maxlay),&
     &            aa(maxlay), bb(maxlay), expn(maxlay), g1g2n(maxlay),&
     &            fkbn(maxlay)

!(NEW) : mdfsx --> maxlev
common /dfsout/ ffu(maxlev), ffd(maxlev)


quadra=.false.
hemisp=.false.
edding=.true. !original
mquadr=.false.


n = nv  ! (NEW) : ndfs -> nv
m = nv1 !(NEW) : mdfs -> nv1
eex = 0.0
omeex=1.0
asbs = asx

!---(NEW) start
ww1(1:nv) = dfsin%wc1(1:nv)
ww2(1:nv) = dfsin%wc2(1:nv)
ww3(1:nv) = dfsin%wc3(1:nv)
ww4(1:nv) = dfsin%wc4(1:nv)

ww(1:nv) = dfsin%wc(1:nv) !SSA

tt(1:nv) = dfsin%TT(1:nv)
!---(NEW) end
call adjust2

DO i = 1, n
 u0a(i) = u0
 f0a(i) = f0
END DO

!call qccgts ( ib, asbs, omeex)  !(NEW) array (4 input to 3 input parameters) !ed4: ( ib, asbs, eex , omeex)
 call qccgts (     asbs, omeex)  ! !ib is dropped (12/19/2025) by SHam


fw3 = u0 * 3.1415927 * f0
do k = 1, n
    yy(k) = exp(-t(k)/u0)
!---------- 10/28/96 (9)
       yydr(k) = exp(-tt(k)/u0)
!---------- 10/28/96 (9)
!if(isl==1 .and.ib==7) print*,'k,yy(k),yydr(k)',k,yy(k),yydr(k)
enddo

   xx = aa(1) * expn(1)
   ffu(1) = xx + gamman(1) * bb(1) + caddn0(1)
   ffd(1) = gamman(1) * xx + bb(1) + cminn0(1) + fw3
!---------- 10/28/96 (10)
   ffdr(1) =  fw3
   ffdf(1) = ffd(1) - ffdr(1)
!---------- 10/28/96 (10)

!if(isl==1 .and.ib==7) print*,'ffu(1),ffd(1),ffdr(1),ffdf(1)',ffu(1),ffd(1),ffdr(1),ffdf(1),&
!       &  aa(1),expn(1),xx,gamman(1),bb(1),caddn0(1),fw3,cminn0(1)
   DO i = 2, m
       k = i - 1
       xx = bb(k) * expn(k)
       ffu(i) = aa(k) + gamman(k) * xx + caddn(k)
       ffd(i) = gamman(k) * aa(k) + xx + cminn(k) + fw3 * yy(k)
!---------- 10/28/96 (11)
       ffdr(i) = fw3 * yydr(k)
       ffdf(i) = ffd(i) - ffdr(i)
!---------- 10/28/96 (11)

!if(isl==1 .and.ib==7) print*,'i,ffu(i),ffd(i),ffdr(i),ffdf(i)',i,ffu(i),ffd(i),ffdr(i),ffdf(i),&
!         &  xx,bb(k) ,expn(k),gamman(k),caddn(k),cminn(k),fw3,yy(k)
   ENDDO


! (NEW) start 
dfsout%ffd(1:nv1)  = real(ffd(1:nv1))
dfsout%ffu(1:nv1)  = real(ffu(1:nv1))
dfsout%ffdr(1:nv1)  = real(ffdr(1:nv1))
dfsout%ffdf(1:nv1)  = real(ffdf(1:nv1))
! (NEW) end

!print*,'inside qftsts_fu','asbs,omeex,u0,f0',asbs,omeex,u0,f0
!print*,'ISL,ib',isl,ib
!PRINT'(A10,/,4(10es9.2,/))','fdn:',ffd(1:nv1)
!PRINT'(A10,/,4(10es9.2,/))','fup:',ffu(1:nv1)
!PRINT'(A10,/,4(10es9.2,/))','dir:',ffdr(1:nv1)
!PRINT'(A10,/,4(10es9.2,/))','dif:',ffdf(1:nv1)



   return
   end subroutine qftsts_fu


!========================================================================
! SUBROUTINE qftits ( ib, eex ,omeex)
  SUBROUTINE qftits (     eex ,omeex) ! !ib is dropped (12/19/2025) by SHam
! two-stream for LW
! quadra,edding,hemisp,muqadr should be assigned properly.
! **********************************************************************
! The exponential approximation for the Planck function in optical depth
! is used for the infrared ( Fu, 1991). Since the direct solar radiation
! source has an exponential function form in terms of optical depth, the
! formulation of generalized two stream approximation for infrared  wave
! lengths is the same as that for solar wavelengths. 
! The generalized two stream approximation for nonhomgeneous atmospheres
! in the infrared wavelengths.  The  input  parameters are those through
! 'para.file', through argument of 'qftits' and through common statement
! 'dfsin', 'gtslog', and 'planci'.
! **********************************************************************
 IMPLICIT NONE

!INTEGER, INTENT(IN OUT)                  :: ib !!ib is dropped (12/19/2025) by SHam
 REAL, INTENT(IN)                         :: eex
 REAL, INTENT(IN)                         :: omeex 

 integer n,m,i,k
 real lamdan,ww1,ww2,ww3,ww4,ww,tt,w1,w2,w3,w,t
 real gamman,caddn,cminn,caddn0,cminn0,aa,bb,expn
 real g1g2n,fkbn,ffu,ffd,u0q,f0,asbs,xx,q1,q2,bf,bs,t0
 real timt0

!(NEW) : ndfsx --> maxlay
 common /dfsin/ ww1(maxlay), ww2(maxlay), ww3(maxlay), ww4(maxlay), &
&                     ww(maxlay), tt(maxlay)
 common /qccfei/ w1(maxlay), w2(maxlay), w3(maxlay), w(maxlay), &
&                      t(maxlay), u0q(maxlay), f0(maxlay)
 common / gtscoe / lamdan(maxlay), gamman(maxlay), caddn(maxlay),&
&                    cminn(maxlay), caddn0(maxlay), cminn0(maxlay),&
&                    aa(maxlay), bb(maxlay), expn(maxlay), g1g2n(maxlay),&
&                    fkbn(maxlay)

!(NEW) : mdfsx --> maxlev
  common /dfsout/ ffu(maxlev), ffd(maxlev)

quadra=.false.
hemisp=.true. !original
edding=.false.
mquadr=.false.

!(NEW) removed.
! common /planci/ bf(maxlev), bs

 n = nv !(NEW) : ndfs -> nv
 m = nv1 !(NEW) : mdfs -> nv1

!asbs = bs * eex
 asbs = plnk%bs * eex !(NEW)

!--NEW : Assign from dfsin----
ww1(1:nv) = dfsin%wc1(1:nv)
ww2(1:nv) = dfsin%wc2(1:nv)
ww3(1:nv) = dfsin%wc3(1:nv)
ww4(1:nv) = dfsin%wc4(1:nv)

ww(1:nv) = dfsin%wc(1:nv) !SSA

tt(1:nv) = dfsin%TT(1:nv)
!------------------------------

call adjust2
t0 = 0.0

do i = 1, n
! q1 = alog ( bf(i+1) / bf(i) )
  q1 = ALOG ( plnk%bf(i+1) / plnk%bf(i) )

! Paul Stackhouse: July 5, 98
!          q2 = 1.0 / ( t(i) - t0 )

  timt0 = t(i) - t0
  if (timt0 .lt. 1.0e-12) timt0 = 1.0e-12
  q2 = 1.0 / timt0
! Paul Stackhouse: July 5, 98

  f0(i) = 2.0 * ( 1.0 - w(i) ) * plnk%bf(i)

IF ( ABS(q1) <= 1.0E-10 ) THEN
u0q(i) = - 1.0E+10 / q2
ELSE
u0q(i) = - 1.0 / ( q1 * q2 )
END IF

!---------- 4/2/97 (5)
IF (ABS(u0q(i)) > 4.25E+09) THEN
IF (u0q(i) < 0.0) THEN
u0q(i) = -4.25E+09
u0q(i) = 4.25E+09
END IF
END IF
!---------- 4/2/97 (5)

t0 = t(i)
END DO


!CALL qccgts ( ib, asbs, omeex )
 CALL qccgts (     asbs, omeex ) !!ib is dropped (12/19/2025) by SHam

IF (fi%ierror .NE. 0) RETURN

 xx = aa(1) * expn(1)
 ffu(1) = xx + gamman(1) * bb(1) + caddn0(1)
 ffd(1) = gamman(1) * xx + bb(1) + cminn0(1)

 do i = 2, m
   k = i - 1
   xx = bb(k) * expn(k)
   ffu(i) = aa(k) + gamman(k) * xx + caddn(k)
   ffd(i) = gamman(k) * aa(k) + xx + cminn(k)
 enddo

! (NEW) start 
dfsout%ffd(1:nv1)  = real(ffd(1:nv1))
dfsout%ffu(1:nv1)  = real(ffu(1:nv1))
dfsout%bf(1:nv1)  = real(plnk%bf(1:nv1))
dfsout%bs        = real(plnk%bs)
! (NEW) end

!print*,'inside qftits'
! print*,isl,ib,'asbs, eex',asbs, eex
! print'(10f8.2)',ffu(1:nv1)
! print'(10f8.2)',ffd(1:nv1)
! print'(10f8.2)',plnk%bf(1:nv1)
! print'(10f8.2)',plnk%bs


return
end subroutine qftits

!========================================================================
! (12/17/2025) by SHam
! Gamma-weighted two-stream approximation scheme, which was adopted from
! the Ed4 Fu-Liou model (seiji_twostreamsolv_sw_v20).
!
! Minor changes were since Fu-Liou input variables were changed in the Ed5 Fu-Liou model.
!========================================================================
!========================================================
subroutine rapradgw_qftsts(asbs ,icc)
implicit none
real,intent (IN):: asbs !(NEW) moved here for better visibility)
integer,intent(IN)::icc !(NEW) moved here for better visibility)

real, parameter:: oner4=1.00
real*8, parameter:: oner8=1.00d0
!real wc1, wc2, wc3, wc4, wc, tt
real wc1_c, wc2_c, wc3_c, wc4_c, wc_c, tt_c
real w1, w2, w3, w, t, u0a, f0a

real wc1x(maxlay),wc1x_clr(maxlay) !Ed5: nvx -> maxlay

integer i,jovl
integer ict,icb,iclear
!real oner4

! Input
! asbs  surface albedo
! u0    cosine of the solar zenith angle
! Input common blocks
!   wc1 - wc4 : weighted moments 1 thru 4 of the phase function
!   wc : Tau weighted Single Scatter Albedo 
!   tt : summed toa to level(I) optical depth   
! cf_sk(maxlay) - cloud fraction at each level
! nu_sk(maxlay) - Optical depth variability ( shape parameter 
!              of gamma dist)(Tau/std)**2
! Computed:
! ccf_sk(maxlay) - Cumulative cloud fraction at each level ( top to sfc)


real wc1  ,wc2  ,wc3  ,wc4 ,wc   ,tt
!Ed5: nvx -> maxlay
common /dfsin/   wc1(maxlay), wc2(maxlay), wc3(maxlay), wc4(maxlay), &
                     wc(maxlay), tt(maxlay)

real wc1_clr  ,wc2_clr  ,wc3_clr  ,wc4_clr ,wc_clr  ,tt_clr
!real wc1_tot  ,wc2_tot  ,wc3_tot  ,wc4_tot ,wc_tot  ,tt_tot


!Ed5 : nvx -> maxlay
 common /toseiji/ wc1_clr(maxlay), wc2_clr(maxlay), wc3_clr(maxlay), wc4_clr(maxlay), &
                  wc_clr(maxlay),  tt_clr(maxlay)!, &
!                wc1_tot(maxlay), wc2_tot(maxlay), wc3_tot(maxlay), wc4_tot(maxlay), &
!                 wc_tot(maxlay),  tt_tot(maxlay)
!-----------------------------------------
! Output common blocks
real ffdr,ffdf,ffu,ffd
common /dirdiff/ ffdr(maxlev), ffdf(maxlev) ! ! (NEW)  nv1x -> maxlev
common /dfsout/   ffu(maxlev), ffd(maxlev) ! (NEW)  nv1x -> maxlev
!-----------------------------------------

!print*,'inside rapradgw_qftsts',asbs,icc
u0=fi%u0 !added by SHam

wc1(1:nv) = dfsin%wc1(1:nv)
wc2(1:nv) = dfsin%wc2(1:nv)
wc3(1:nv) = dfsin%wc3(1:nv)
wc4(1:nv) = dfsin%wc4(1:nv)

wc(1:nv) = dfsin%wc(1:nv) !SSA

tt(1:nv) = dfsin%TT(1:nv)

!print*,'u0=',fi%u0,'inside rapradgw_qftsts',icc,asbs
!print*,'wc1_clr=',wc1_clr(1:nv)
!print*,'wc2_clr=',wc2_clr(1:nv)
!print*,'wc3_clr=',wc3_clr(1:nv)
!print*,'wc4_clr=',wc4_clr(1:nv)
!print*,'wc1=',wc1(1:nv)
!print*,'wc2=',wc2(1:nv)
!print*,'wc3=',wc3(1:nv)
!print*,'wc4=',wc4(1:nv)
!print*,'ssa tot =',wc(1:nv)
!print*,'ssa clr =',wc_clr(1:nv)
!print*,'tau tot =',tt(1:nv)
!print*,'tau clr =',tt_clr(1:nv)

wc1x   = wc1/3.0
wc1x_clr   = wc1_clr/3.0

cf_sk  = 0
ccf_sk = 0
nu_sk  = 0

!print*,'wc1x=',wc1x(1:nv)
!print*,'wc1x_clr=',wc1x_clr(1:nv)
!print*,'icc=',icc
if (icc>0) then
!print*,'fi%fc(icc)%cldfrac=',fi%fc(icc)%cldfrac
!print*,' fi%fc(icc)%icld_top(1)',fi%fc(icc)%icld_top(1)
!print*,' fi%fc(icc)%icld_bot(1)',fi%fc(icc)%icld_bot(1)
endif

if ( icc == 0 ) then
 iclear =1 ! CLEAR 
 tt  = tt_clr
 wc  = wc_clr
 wc1x=wc1x_clr

elseif ( fi%fc(icc)%cldfrac > 0.0 .and.  fi%fc(icc)%cldfrac <= 1.0 )then
 iclear=9999 !CLOUD 
 nu_sk (1  :nv)  =  100.
 OVERLAP: do jovl=1,fi%fc(icc)%novl

 ict = fi%fc(icc)%icld_top(jovl)
 icb = fi%fc(icc)%icld_bot(jovl)
 cf_sk (ict:icb) =   1.0
 ccf_sk(ict:nv)  =   1.0
!! nu_sk (1  :nv)  =  shapefactor(icc)
  nu_sk (ict:icb)  = shapefactor(icc,jovl)


enddo OVERLAP

!if ( fi%fc(icc)%dpi%ldpi ) then
!where ( plwc > 0 .or. piwc > 0 )
! cf_sk = 1.0
! ccf_sk = 1.0
! nu_sk = 100.
!endwhere
!endif

endif

!print*,'fi%fc(1)%icld_top',icc,fi%fc(icc)%icld_top
!print*,'fi%fc(1)%icld_bot',icc,fi%fc(icc)%icld_bot

!print*,'oner4=',oner4
!print*,'oner8=',oner8
!print*,'nv=',nv
!print*,'u0=',u0
!print*,'asbs=',asbs
!print*,'nu_sk'
!print 111,nu_sk
!print*,'cf_sk'
!print 111,cf_sk
!print*,'ccf_sk'
!print 111,ccf_sk
!print*,'wc1x'
!print 111,wc1x
!print*,'tt_clr'
!print 111,tt_clr
!print*,'wc_clr'
!print 111,wc_clr
!print*,'wc1x_clr'
!print 111,wc1x_clr
!print '(A,I5)','iclear=',iclear

111 format(5(e12.5,","),"&")


call gwtsa_sw_v20(oner4, nv ,u0 ,wc ,wc1x ,asbs,        &
              tt ,oner8 ,oner4 ,nu_sk ,cf_sk ,  &
              ccf_sk,                           &
              tt_clr,wc_clr,wc1x_clr,            &
              iclear,                                   &
              ffu  ,ffd  ,ffdr  ,ffdf)

dfsout%ffd(1:nv1)  = real(ffd(1:nv1))
dfsout%ffu(1:nv1)  = real(ffu(1:nv1))
dfsout%ffdr(1:nv1)  = real(ffdr(1:nv1))
dfsout%ffdf(1:nv1)  = real(ffdf(1:nv1))

!print*,'rapradgw_qftsts result',nv1
!print*,'ffu='
!print 111,ffu
!print*,'ffd='
!print 111,ffd
!print*,'ffdr='
!print 111,ffdr
!print*,'ffdf='
!print 111,ffdf


return
end subroutine rapradgw_qftsts


   subroutine gwtsa_sw_v20 &
     &  (solconst,nlayers,amu0,w0_temp,g0_temp,suralb, &
     &   taul_temp,gau_wt,dis2sun,nu_temp,c_frctn_temp,&
     &   cum_c_frctn_temp, &
     &   taul_clear_temp,w0_clear_temp,g0_clear_temp,&
     &   iclear, sol_fluxup,sol_fluxdn,sol_direct,sol_diffuse)

!========================================================================

!  The geometry
!
!        ------------------------------
!        In this subroutine, the top layer with taul = 0 is added
!       
!        ------------------------------ 1 st level
!        2 nd layer (this is the 1 st layer in the main code)             
!
!        ------------------------------ 2 nd level
!                    .
!                    .
!                    .
!                    .
!                    .
!
!        -----------------------------  j - 1 th level
!        j th layer
!
!        -----------------------------  j th level
!              | fdn(j)      ^ fup(j)
!              V             |
!        ------------------------------ j th level
!        j + 1 th layer
!
!        ------------------------------- j + 1 th level
!
!
!       The total layer in this code is n + 1 and the bottom of the 
!       n + 1 th layer is n + 1 the level.
!       Then, the irradiance is computed from 1 st to n + 1 levels.
!
!  driver for 2-stream multiple scattering calculation.
!
! All variables are explained in fourstr_vasriables.dat

! Inputs
! dis2sun      The distance to the sun in astronomical units.
! solconst     The direct beam irradiance at the TOA
! nlayers      Total number of layers in the atmosphere
! amu0         Cosine of the solar zenith angle (Radian)
! w0(j)        Single scattering albedo for jth layer (j=1,nlayers)
! g0(j)        Asymmetry parameter (j=1,nalyers)
! suralb       Surface albedo
! taul(j)    Optical depth of jth layer (j=1,nlayers)
! iprint       print output flug =0, no outputs
! nu(j)        prarameter of the gamma distribution, (taul/sigma)^2
! c_frctn(j)  cloud fraction

! Output variables

! sol_fluxdn(j)  Downward shortwave irradinace at j level 
!              (W m^-2) (j=1,ntaujs)
!              j level is the top boundary of jth layer
!              the solar constant at TOA is 1.0 so to obtain W m^-2, need to
!              multiply by the solar constant at TOA
! sol_fluxup(j)  Upwnward shortwave irradinace at j level 
!              (W m^-2) (j=1,ntaujs)
! sol_direct(j)  Direct beam irradiance (W m^-2) (j=1,ntaujs)


! ivert  = maximum number of layers;

!     USE FUINPUT ,only: nvx    !Ed4
      USE FF_INPUT ,only: maxlay !Ed5

      implicit none

      integer ivert, ilayer, idbl
      parameter (ivert=maxlay)  !Ed5 nvx -> maxlay
      parameter (ilayer=ivert+1)
      parameter (idbl = ilayer*2)

      real*8 fup(ilayer), fdn(ilayer), direct(ilayer)

      real sol_fluxup(ilayer), sol_fluxdn(ilayer)
      real sol_direct(ilayer), sol_diffuse(ilayer)


      real*8 e1(ilayer), e2(ilayer), e3(ilayer), e4(ilayer)
      real*8 e5(ilayer), e6(ilayer), e7(ilayer), e8(ilayer)
      real*8 af(idbl), bf(idbl), ef(idbl)
      real*8 c_plus(ilayer), c_minus(ilayer)
      real*8 c_frctn(ilayer), cum_c_frctn(ilayer)
      real*8 ak(ilayer)
      real*8 gami(ilayer)
       real*8 ck1(ilayer), ck2(ilayer)

      real w0_temp(*), g0_temp(*), taul_temp(*)
      real taul_clear_temp(*), w0_clear_temp(*), g0_clear_temp(*)
!      real planklev_temp(*), plankbnd
      real w0(ilayer), g0(ilayer)
      real w0_clear(ilayer), g0_clear(ilayer)

      real taul(ilayer)
      real taulnd(ivert), opd(ilayer), opdnd(ilayer)

      real cef(ilayer), cefnd(ilayer)
      real amu0, suralb
      real solconst, dis2sun
      real nu_temp(*), c_frctn_temp(*), cum_c_frctn_temp(*)
      real*8 gau_wt, nu(ilayer)
      real*8 slope(ilayer), ptemp(ilayer), ptempg
      real*8 u1s, u1i
!!SEIJI  took out "save"
!! SAVE THESE CLEAR SKY ARRAYS FROM LAST CLEAR SKY CALL               !FRED
!! THEY ARE NEEDED FOR THE CLOUDY SKY SOLVER                          !FRED
! Calling order becomes important now
      real :: opdnd_clear(ilayer), opd_clear(ilayer)                  !FRED
      real :: taul_clear(ilayer), taulnd_clear(ilayer)                !FRED

      real*8 ::b1_clear(ilayer),b2_clear(ilayer),b3_clear(ilayer)     !FRED
      real*8 :: el1_clear(ilayer), el2_clear(ilayer)                  !FRED
      real*8 :: em1_clear(ilayer), em2_clear(ilayer)                  !FRED
      real*8 :: gami_clear(ilayer), ee1_clear(ilayer)                 !FRED
      real*8 :: ak_clear(ilayer)                                      !FRED
      real*8 :: c_plus_clear(ilayer), c_minus_clear(ilayer)           !FRED
      real*8 :: af_clear(idbl), bf_clear(idbl), ef_clear(idbl)        !FRED


    
      real*8 epsilon
   
      integer irflag, nlayers, ntaujs, j, iclear

      data epsilon / 1.0e-15 /

! w0max is the maximum allowed asymmetry parameter - values larger 
! than 0.9999 tend to induce model instabilities.

      !SH (01/23/2026)---initialization
       ck1=0.;ck2=0.;sol_fluxup=0.;sol_fluxdn=0.;sol_direct=0.
       sol_diffuse=0.;fup=0.;fdn=0.;
       ak_clear=0.;b1_clear=0.;b2_clear=0.;b3_clear=0.;
       em1_clear=0.;em2_clear=0.;el1_clear=0.;el2_clear=0.;
       af_clear=0.;bf_clear=0.;ef_clear=0.
      !SH (01/23/2026)---initialization

      ntaujs = nlayers + 1
      irflag = 0
      if (amu0 .gt. 0.0) then

! --------------------------------------------------------------------
! Set all flux to be zero and 
! ---------------------------------------------------------------------

        do 20 j = 1,ntaujs
           fup(j) = 0.0
           fdn(j) = 0.0
           direct(j) = 0.0
 20     continue

  


        if (iclear .eq. 1) then 

! computing clear-sky properties ---------------------------------

          call raprad_twostr_sw_clear &
     &      (nlayers,w0_clear_temp,g0_clear_temp,&
     &       taul_clear_temp,&
     &       taul_clear,opd_clear, taulnd_clear,opdnd_clear, &
     &       w0_clear, g0_clear)

!         print*,'after raprad_twostr_sw_clear------------'
!         print*,'nlayers=',nlayers
!         print*,'w0_clear_temp=',w0_clear_temp(1:maxlay)
!         print*,'g0_clear_temp=',g0_clear_temp(1:maxlay)
!         print*,'taul_clear_temp=',taul_clear_temp(1:maxlay)
!         print*,'taul_clear=',taul_clear(1:maxlay)
!         print*,'opd_clear=',opd_clear
!         print*,'taulnd_clear=',taulnd_clear
!         print*,'opdnd_clear=',opdnd_clear
!         print*,'w0_clear=',w0_clear
!         print*,'g0_clear=',g0_clear

! for clearsky computation
          call twostr &
     &     (ntaujs,irflag,taul_clear,w0_clear,g0_clear,suralb,&
     &      b1_clear,b2_clear,el1_clear,el2_clear,em1_clear,em2_clear,&
     &      af_clear,bf_clear,ef_clear,ak_clear,u1i,u1s,&
     &      gami_clear,ee1_clear)

!         print*,'after raprad_twostr_sw_clear----------'
!         print*,'ntaujs=',ntaujs
!         print*,'irflag=',irflag
!         print*,'taul_clear=',taul_clear
!         print*,'w0_clear=',w0_clear
!         print*,'g0_clear=',g0_clear
!         print*,'suralb=',suralb
!         print*,'b1_clear=',b1_clear
!         print*,'b2_clear=',b2_clear
!         print*,'el1_clear=',el1_clear
!         print*,'el2_clear=',el2_clear
!         print*,'em1_clear=',em1_clear
!         print*,'em2_clear=',em2_clear
!         print*,'af_clear=',af_clear
!         print*,'bf_clear=',bf_clear
!         print*,'ef_clear=',ef_clear
!         print*,'ak_clear=',ak_clear
!         print*,'u1i=',u1i
!         print*,'u1s=',u1s
!         print*,'gami_clear=',gami_clear

          call add &
     &      (ntaujs,taul_clear,w0_clear,g0_clear,suralb,&
     &       opd_clear,opdnd_clear,&
     &       ak_clear,b1_clear,b2_clear,b3_clear,em1_clear,em2_clear,&
     &       el1_clear,el2_clear,af_clear,bf_clear,ef_clear,amu0,&
     &       slope,ptempg,ptemp,u1i,u1s,&
     &       fup,fdn,direct,&
     &       irflag,ck1,ck2)

!         print*,'after add'
!         print*,'amu0=',amu0
!         print*,'slope=',slope
!         print*,'ptempg=',ptempg
!         print*,'ptemp=',ptemp
!         print*,'u1i=',u1i
!         print*,'u1s=',u1s
!         print*,'fup=',fup
!         print*,'fdn=',fdn
!         print*,'direct=',direct
!         print*,'irflag=',irflag
!         print*,'ck1=',ck1
!         print*,'ck2=',ck2
       
        else
! computing clearsky and cloudy sky properties --------------------------------
 
          call raprad_twostr_sw_clear &
     &      (nlayers,w0_clear_temp,g0_clear_temp,&
     &       taul_clear_temp,&
     &       taul_clear,opd_clear, taulnd_clear,opdnd_clear, &
     &       w0_clear, g0_clear)
      
          call raprad_twostr_sw_cloud &
     &      (nlayers,w0_temp,g0_temp,&
     &       taul_temp,nu_temp,c_frctn_temp, &
     &       cum_c_frctn_temp, taul_clear,taulnd_clear,&
     &       taul,opd,taulnd,opdnd,w0, g0,c_frctn,cum_c_frctn,&
     &       nu,cef,cefnd)

       
! ---------------------------------------------------------------------
! setting up cloudy conditions and combine with clear_sky with cloud
! fraction

! for all sky computation
          call gwtsa_twostr &
     &      (ntaujs,taul,w0,g0,suralb,nu,c_frctn,cum_c_frctn,amu0,&
     &       e1,e2,e3,e4,e5,e6,e7,e8,af,bf,ef,cef,&
     &       c_plus,c_minus,ak,&
     &       gami)

       
          call gwtsa_add &
     &       (ntaujs,suralb,amu0,opd,opdnd,taul,taulnd,w0,g0, &
     &       nu,c_frctn,cum_c_frctn,taul_clear,taulnd_clear, &
     &       e1,e2,e3,e4,e5,e6,e7,e8,af,bf,ef,cef,cefnd,&
     &       c_plus,c_minus,ak,&
     &       gami,&
     &       fup,fdn,direct)
              
        end if

      end if

! correction factor of the sun to the earth distance

!         dist_cor = 1.0 / (dis2sun)**2


! obtain irradiances at the bottom of jth layer
!         print*,'solconst',solconst
      do 50 j = 1,ntaujs
         sol_fluxup(j) = solconst * fup(j)   

         sol_fluxdn(j) = solconst * fdn(j)   

         sol_direct(j) = solconst * direct(j)   

         sol_diffuse(j)= sol_fluxdn(j) - sol_direct(j)
!       print*,j,sol_fluxup(j),sol_fluxdn(j),sol_direct(j),sol_diffuse(j)
       
 50   continue

 200  format('layer z(km)  prs(mb)   sw down    sw up')
 220  format(i4,2x,f6.2,2x,f7.1,2x,f9.3,3x,f9.3)
 240  format('mu_0=',f6.4,5x,'radau=',f6.4)

  400 format(i5,3e20.5e3)

      return
      end


!========================================================================
      Subroutine raprad_twostr_sw_clear &
     &  (nlayers,w0_temp,g0_temp,taul_temp,&
     &   taul,opd,taulnd,opdnd,w0,g0)
!========================================================================


!
!  driver for 2-stream multiple scattering calculation.
!
! All variables are explained in fourstr_vasriables.dat

! Inputs
! nlayers      Total number of layers in the atmosphere
! w0_temp(j)   Single scattering albedo for jth layer (j=1,nlayers)
! g0_temp(j)   asymmetry paremeter (j=1,nalyers)
! taul_temp(j) Optical depth of jth layer (j=1,nlayers)

! Output variables

! taul(j)      Optical depth of jth layer with delta approximation
! opd(j)       Cumulative optical thickness from TOA with delta
!              approximation
! taulnd(j)    Optical depth of jth layer no delta approximation
! opdnd(j)     Cumulative optical thickness from TOA no delta
!              approximation
! w0(j)        single scattering albedo
! g0(j)        asymmetry parameter

! ivert  = maximum number of layers;

!     USE FUINPUT ,only: nvx    !Ed4
      USE FF_INPUT ,only: maxlay !Ed5

      implicit double precision(a-h, o-z)
      implicit integer (i-n) !by SHam

      integer ivert, ilayer, idbl
      parameter (ivert=maxlay) !Ed5 ;nvx -> maxlay
      parameter (ilayer=ivert+1)  
      parameter (idbl = ilayer*2)                       

                     
      real w0_temp(*), g0_temp(*), taul_temp(*)
      real w0(ilayer), g0(ilayer)
      real taul(ilayer), g0l(ilayer), w0l(ilayer)
      real taulnd(ivert), opd(ilayer), opdnd(ilayer)
      real w0max
!      real amu0, suralb

      data epsilon / 1.0D-15 /

! radcorr corrects the solar constant based on the ephemeris derived
! distance to the sun 

! w0max is the maximum allowed asymmetry parameter - values larger 
! than 0.9999 tend to induce model instabilities.

      !SH (01/23/2026)---initialization
      w0=0. ;  g0=0. ; taul=0.
      g0l=0. ; w0l=0. ; taulnd=0. ; opd=0. ; opdnd=0.
      !SH (01/23/2026)---initialization

      w0max = 0.9999
      ntaujs = nlayers + 1

      do 1000 j = 1, ntaujs
        if(j .eq. 1) then
          taul(j) = 0.0
          w0l(j)   = 0.0
          g0l(j)   = 0.0
          opdnd(j)  = 0.0
          j1=j
        else
          j1=j-1
          opdnd(j)  = taul_temp(j1)
          taul(j) = opdnd(j) - opdnd(j1)
          w0l(j)   = w0_temp(j1)
          g0l(j)   = g0_temp(j1)


        end if

        if(taul(j).lt.epsilon)  taul(j) = epsilon
           w0t = w0l(j)
        if(w0t .gt. (1.0D0 - epsilon))   w0t=1.0D0 - epsilon
           denom = w0l(j) * taul(j)
        if(denom.le.epsilon)  denom=epsilon

        if(denom.gt.epsilon) then
          g0t = g0l(j)
        else
          g0t = 0.0
        endif


        fo        = g0t**2
        den       = 1.0D0 - w0t*fo
        taulnd(j) = taul(j)
        taul(j)   = taul(j) * SNGL(den)
        w0(j)     = SNGL((1.0D0 - fo)*w0t/den)
        g0(j)     = SNGL(g0t/(1.0D0 + g0t))
        opd(j)    = 0.0
        opd(j)    = opd(j1) + taul(j)

        if(w0(j).gt.w0max) w0(j) = w0max

 1000 continue


! making the delta approximation

      return
      end



!========================================================================
      Subroutine raprad_twostr_sw_cloud &
     &  (nlayers,w0_temp,g0_temp,taul_temp,nu_temp,c_frctn_temp, &
     &   cum_c_frctn_temp, &
     &   taul_clear,taulnd_clear,&
     &   taul,opd,taulnd,opdnd,w0,g0,c_frctn,cum_c_frctn,&
     &   nu,cef,cefnd)
!========================================================================


!
!  driver for 2-stream multiple scattering calculation.
!
! All variables are explained in fourstr_vasriables.dat

! Inputs
! nlayers      Total number of layers in the atmosphere
! w0_temp(j)   Single scattering albedo for jth layer (j=1,nlayers)
! g0_temp(j)   asymmetry paremeter (j=1,nalyers)
! taul_temp(j) Optical depth of jth layer (j=1,nlayers)
! c_frctn_temp Cloud fraction
! nu_temp      (tau/sigma)**2

! Output variables

! taul(j)      Optical depth of jth layer with delta approximation
! opd(j)       Cumulative optical thickness from TOA with delta
!              approximation
! taulnd(j)    Optical depth of jth layer no delta approximation
! opdnd(j)     Cumulative optical thickness from TOA no delta
!              approximation
! w0(j)        single scattering albedo
! g0(j)        asymmetry parameter
! c_frctn(j)   Cloud fraction
! cum_c_frctn(j) Cumulative cloud fraction
! nu(j)        (tau/sigma)**2

! ivert  = maximum number of layers;

!     USE FUINPUT ,only: nvx    !Ed4
      USE FF_INPUT ,only: maxlay !Ed5

      implicit double precision(a-h, o-z)
      implicit integer (i-n) !by SHam
!     implicit none

      integer ivert, ilayer, idbl
      parameter (ivert=maxlay) !Ed5 nvx -> maxlay
      parameter (ilayer=ivert+1)  
      parameter (idbl = ilayer*2)                       
                     
      dimension c_frctn(ilayer), cum_c_frctn(ilayer)
      real*8 nu(ilayer)

      real nu_temp(*), c_frctn_temp(*), cum_c_frctn_temp(*)

      real w0_temp(*), g0_temp(*), taul_temp(*)
      real w0(ilayer), g0(ilayer)
      real taul(ilayer), g0l(ilayer), w0l(ilayer)
      real taulnd(ivert), opd(ilayer), opdnd(ilayer)
      real cef(ilayer), cefnd(ilayer)
      real taul_clear(ilayer), taulnd_clear(ilayer)
      real w0max
!      real amu0, suralb

      data epsilon / 1.0D-15 /


      !SH (01/23/2026)---initialization
      w0=0. ;  g0=0. ; taul=0.
      opd=0. ; opdnd=0.; tauland=0.;c_frctn=0.;cum_c_frctn=0.;nu=0.
      !SH (01/23/2026)---initialization


! radcorr corrects the solar constant based on the ephemeris derived
! distance to the sun 

! w0max is the maximum allowed asymmetry parameter - values larger 
! than 0.9999 tend to induce model instabilities.

      w0max = 0.9999
      ntaujs = nlayers + 1

!--------------------------------------------------------------------c
! open an input file to read conditional probability
! input format is
! Given a layer the conditional probability of cloud occurrence 
! at different height goes 
! ------------------------------------------------------------>

      do 2000 j = 1, ntaujs
        cef(j) = 0.0
        cefnd(j) = 0.0
 2000 continue

!----------------------------------------------------------------------c
! End input of conditional probability.                                c
!----------------------------------------------------------------------c

      do 1000 j = 1, ntaujs
        if(j .eq. 1) then
          opdnd(j)  = 0.0
          taul(j) = 0.0
          w0l(j)   = 0.0
          g0l(j)   = 0.0
          nu(j)   = 1.0D4
          c_frctn(j) = 0.0
          cef(j) = 0.0
          cefnd(j) = 0.0
          cum_c_frctn(j) = 0.0

          j1=j
      
        else
          j1=j-1
          opdnd(j)  = taul_temp(j1)
          taul(j) = opdnd(j) - opdnd(j1)
          w0l(j)   = w0_temp(j1)
          g0l(j)   = g0_temp(j1)

!         print*,c_frctn_temp(j1),c_frctn_temp(ntaujs-1)

          c_frctn(j) = c_frctn_temp(j1)
          cum_c_frctn(j) = cum_c_frctn_temp(j1)

! cum_c_frctn test
          if (cum_c_frctn(j1) .ne. 0.0  &
     &        .and. cum_c_frctn(j) .eq. 0.0) then
            cum_c_frctn(j) = cum_c_frctn(j1)
          endif
        endif

        if(taul(j).lt.SNGL(epsilon))  taul(j) = SNGL(epsilon)
           w0t = w0l(j)
        if(w0t .gt. (1.0D0 - epsilon))   w0t= 1.0D0 - epsilon
           denom = w0l(j) * DBLE(taul(j))
        if(denom.le.epsilon)  denom=epsilon

        if(denom.gt.epsilon) then
          g0t = g0l(j)
        else
          g0t = 0.0
        endif

        fo        = g0t**2
        den       = 1.0D0 - w0t*fo
        taulnd(j) = taul(j)
        taul(j)   = taul(j) * SNGL(den)
        w0(j)     = SNGL((1.0D0 - fo)*w0t/den)
        g0(j)     = SNGL(g0t/(1.0D0 + g0t))
        opd(j)    = 0.0
        opd(j)    = opd(j1) + taul(j)

        if(w0(j).gt.w0max) w0(j) = w0max

        if (c_frctn_temp(j1) .eq. 0.0) then
          nu(j) = 1.0D4
          cef(j) = 0.0
          cefnd(j) = 0.0
        else
          nu(j)     = nu_temp(j1)

          if (nu(j) .gt. 100.0D0) then
            nu(j) = 100.0D0
          end if

          do 1100 jj = 2, j1
            if (c_frctn(jj) * c_frctn(j) .gt. 0.0) then
!              cef(j) = cef(j) + (taul(jj) - taul_clear(jj))
!     &               / (taul(j) - taul_clear(j))

              cef(j) = cef(j) + taul(jj) / taulnd(j)

              if (taulnd(j) - taulnd_clear(j) .gt. SNGL(epsilon)) then

                cefnd(j) = cefnd(j) + (taulnd(jj) - taulnd_clear(jj)) &
     &                   / (taulnd(j) - taulnd_clear(j))         
              endif


!              print*, cefnd(j), jj, taulnd(jj), j, taulnd(j),
!     &                cef(j), jj, taul(jj), j, taul(j)
            endif
 1100     continue
        end if

 1000 continue

      return
      end


!========================================================================
      subroutine gwtsa_twostr  &
     & (nlayer,taul,w0,g0,rsfx,nu,c_frctn,cum_c_frctn,u0,&
     &  e1,e2,e3,e4,e5,e6,e7,e8,af,bf,ef,cef,&
     &  c_plus,c_minus,ak,&
     &  gami)
!========================================================================

!
!    ******************************************************************
!    *  purpose             :  defines matrix properties and sets up  *
!    *                         matrix coefficients that do not depend *
!    *                         on zenith angle or temperature.        *
!    *  subroutines called  :  get_ww,                                *
!    *                         get_dif_weight_top, get_dif_weight_btm *
!    *                         get_ww_ee_gwtsa                        *
!    *  input               :  nlayer,taul,w0,g0,rsfx,nu,c_frctn      *
!    *                         cum_c_frctn, u0,                       *
!    *                         u0                                     *
!    *  output              :  e1,e2,e3,e4,e5,e6,e7,e8,af,bf,ef,      *
!    *                         c_plus,c_minus,ak,                     *
!    * ****************************************************************

! define the dimensions used by the radiation model but might be
! specified by an external model
!
! ivert  = maximum number of layers;
! ilayer = maximum number of layer boundaries
! idbl   = twice the maximum number of layer boundaries

!     USE FUINPUT ,only: nvx    !Ed4
      USE FF_INPUT ,only: maxlay !Ed5

       implicit none

       integer ivert, irad, ilayer, idbl
       parameter (ivert=maxlay) !Ed5 nvx -> maxlay
       parameter (irad=20)
       parameter (ilayer=ivert+1, idbl=2*ilayer)

!  double precision
!       implicit real*8 (a-h, o-z)

       real taul(*), w0(*), g0(*), cef(*)
       real rsfx, u0, x3

       real*8 nu(*), c_frctn(*), cum_c_frctn(*)

       real*8 gami(ilayer), ak(ilayer)
       real*8 b1(ilayer), b2(ilayer), b3(ilayer), b4
       real*8 ee1(ilayer)
       real*8 e1(ilayer), e2(ilayer), e3(ilayer), e4(ilayer)
       real*8 e5(ilayer), e6(ilayer), e7(ilayer), e8(ilayer)
       real*8 af(idbl), bf(idbl), ef(idbl)
       real*8 c_plus(ilayer), c_minus(ilayer)

       real*8 epsilon, x1
       real*8 c1, c2, c1_clear, c2_clear
       real*8 ww13p_r, ww13m_r, ww24p_r, ww24m_r
       real*8 ww13p0(ilayer), ww13m0(ilayer)
       real*8 ww24p0(ilayer), ww24m0(ilayer)
       real*8 ww13p1(ilayer), ww13m1(ilayer)
       real*8 ww24p1(ilayer), ww24m1(ilayer)
       real*8 wd1, wr1, wd2, wr2
       real*8 ww13p0_d, ww13m0_d, ww24p0_d, ww24m0_d 
       real*8 ww13p1_d, ww13m1_d, ww24p1_d, ww24m1_d
       real*8 ww13p0_d_tmp, ww13m0_d_tmp, ww24p0_d_tmp, ww24m0_d_tmp
       real*8 ww13p1_d_tmp, ww13m1_d_tmp, ww24p1_d_tmp, ww24m1_d_tmp
       real*8 c_corr
!       real*8 cf1,cf2, cf3 !!!FRED
       real*8 ref1, trans1, trans_dir1
       real*8 ref_diff1, trans_diff1
       real*8 ref2, trans2, trans_dir2
       real*8 ref_diff2, trans_diff2
       real u1i, pi, tpi, u1s
	   real*8 du0
       integer nlayer, jdble, jd, jn, j, j1


       data epsilon / 1.0d-15 /
!       data u1i     / 1.732050808 /
       data u1i     / 2.0 /
       data pi      / 3.141592654 /
       data tpi     / 6.283185307 /

       !initialization (01/23/2026) SHam
        c1=0.;c2=0.;c1_clear=0.;c2_clear=0.
        e1=0.;e2=0.;e4=0.;e5=0.;e6=0.;e7=0.;e8=0.
        af=0.;bf=0.;ef=0.;c_plus=0.;c_minus=0.;ak=0.
       !initialization (01/23/2026) SHam


! for shortwave
       jdble = 2 * nlayer - 2
       jn = jdble - 1

       u1s  =  tpi/u1i
       du0  =  1.0D0/DBLE(u0)


!      here we define layer properties following general scheme
!      of meador and weavor. then we set up layer properties
!      needed for matrix.
       
       do 14 j           = 1,nlayer

         if(j.ne.1) then

           j1=j-1

         else

           j1=j

         endif

                    
!      these are for twostream and hemispheric means
! These b1 and b2 are gamma1 and 2 defined in Table 1 in Toon at al. (1989)
! Quadrature
!         b1(j)    =  0.5*u1i*(2. - w0(j)*(1. + g0(j)))
!         b2(j)    =  0.5*u1i*w0(j)*(1. - g0(j))
!         b3(j)    =  0.5*(1.-u1i*g0(j)*u0)
!         b4       =  1. - b3(j)

! Eddington
         b1(j)    =  DBLE(0.25*(7. - w0(j)*(4. + 3.*g0(j))))
         b2(j)    =  DBLE(-0.25*(1. - w0(j)*(4.-3.*g0(j))))
         b3(j)    =  DBLE(0.25*(2.-3.*g0(j)*u0))
         b4       =  1.0D0 - b3(j)

! equation 21 of Toon et al. (1989)

         ak(j)    =  dsqrt(dabs(b1(j)**2 - b2(j)**2))

! equation 22 of Toon et al. (1989)

         gami(j)  =  b2(j)/(b1(j) + ak(j))
         x1         =  ak(j)*DBLE(taul(j))
       
         if(x1.gt.1000.0D0)    x1=1000.0D0

         ee1(j)   =  dexp(-x1)

!         if( x1.gt. 1000.) ee1(j)= 0.

         c1                =  b1(j) - du0
         c2                =  b1(j) + du0
         c_plus(j)         =  b3(j)*c1+b4*b2(j)
         c_minus(j)        =  b4*c2+b3(j)*b2(j)

         if (c_frctn(j) .eq. 0.0) then
           call get_ww(gami(j), ak(j), taul(j), &
     &                 1.0d0, 1.0d0, 0.0, &
     &                 ww13p_r, ww13m_r, ww24p_r, ww24m_r)

           ww13p0(j) = ww13p_r
           ww13m0(j) = ww13m_r
!           ww24p0(j) = ww24p_r
           ww24p0(j) = 0.0
           ww24m0(j) = ww24m_r

           call get_ww(gami(j), ak(j), taul(j), &
     &                 1.0d0, 1.0d0, 1.0, &
     &                 ww13p_r, ww13m_r, ww24p_r, ww24m_r)

           ww13p1(j) = ww13p_r
           ww13m1(j) = ww13m_r
           ww24p1(j) = ww24p_r
           ww24m1(j) = ww24m_r

         else

           wd1 = 1.0D0
           wr1 = 1.0D0
           wd2 = 1.0D0
           wr2 = 1.0D0
        
           if (nu(j) .lt. 100.0D0) then
! gwtsa 
!             c_corr = 0.0
       
                if (cum_c_frctn(j1) .gt. 0.0  &
     &              .and. c_frctn(j) .gt. 0.0) then
                  c_corr = DBLE(0.063 * u0 * (2.0 - u0) * cef(j))
                else
                  c_corr=0.0D0
                endif 

             call get_ww_ee_gwtsa &
     &           (gami(j), ak(j), taul(j), wd2, wd1, nu(j), u0, 0.0,&
     &            c_corr,&
     &            ww13p0_d, ww13m0_d, ww24p0_d, ww24m0_d, &
     &            ww13p1_d, ww13m1_d, ww24p1_d, ww24m1_d)           

           else

             call get_ww(gami(j), ak(j), taul(j), wd1, wd2, 0.0, &
     &             ww13p0_d, ww13m0_d, ww24p0_d, ww24m0_d)

             call get_ww(gami(j), ak(j), taul(j), wd1, wd2, 1.0, &
     &             ww13p1_d, ww13m1_d, ww24p1_d, ww24m1_d)
           end if
       
           ww13p0(j) = ww13p0_d 
           ww13m0(j) = ww13m0_d
           ww24p0(j) = ww24p0_d
           ww24m0(j) = ww24m0_d


           ww13p1(j) = ww13p1_d
           ww13m1(j) = ww13m1_d
           ww24p1(j) = ww24p1_d
           ww24m1(j) = ww24m1_d

         endif

! --------------------------------------------------------------------------
         e2(j) = ww13p1(j)

         e4(j) = ww24p1(j)

         e1(j) = ww13p0(j)

         e3(j) = ww24p0(j)

         e5(j) = ww13m0(j)

         e7(j) = ww24m0(j) 

         e6(j) = ww13m1(j)

         e8(j) = ww24m1(j)
!-----------------------------------------------------------------
   14  continue
        
!
!     we seek to solve ax(l-1)+bx(l)+ex(l+1) = d.
!     l=2n for even l, l=n+1 for odd l. the mean intensity (tmi/4pi)
!     and the net flux (fnet) are related to x's as noted in add.
!     first we set up the coefficients that are independent of solar
!     angle or temparature: a(i),b(i),e(i). d(i) is defined in add.
!
      j                   =  1
      do 18 jd               =  2,jn,2
        j               =  j + 1

!     here are the even matrix elements eq. 42 of Toon et al.

        af(jd)   = e2(j) * e7(j+1) - e6(j) * e3(j+1)
        bf(jd)   = e4(j) * e7(j+1) - e8(j) * e3(j+1)
        ef(jd)   = e5(j+1) * e3(j+1) - e1(j+1) * e7(j+1)

!     here are the odd matrix elements except for the top.
!     eq. 41 in Toon et al.

        af(jd+1) =  e4(j) * e6(j) - e8(j) * e2(j)
        bf(jd+1) =  e5(j+1) * e2(j) - e1(j+1) * e6(j)
        ef(jd+1) = -e3(j+1) * e6(j) + e7(j+1) * e2(j)

   18  continue
!
!     here are the top and bottom boundary conditions as well as the
!     beginning of the tridiagonal solution definitions. I assume
!     no diffuse radiation is incident at upper boundary.
!

      af(1)     = 0.0
      bf(1)     = -e8(1)
      ef(1)     = e7(2)

      af(2)     = 0.0

      if (rsfx .gt. 0.0) then
        af(jdble) = rsfx * e2(nlayer) - e6(nlayer)
        bf(jdble) = rsfx * e4(nlayer) - e8(nlayer)

      else
       ef(jdble-1) = rsfx &
     &   * (-e3(nlayer) * e6(nlayer-1) + e7(nlayer) * e2(nlayer-1))
        af(jdble) = e2(nlayer)
        bf(jdble) = 1.0D0 - rsfx * e4(nlayer)
      end if

      ef(jdble) = 0.0

        
      return
      end



!========================================================================
      subroutine get_ww(gami, ak, taul, wm, wp, xi,&
     &          ww13p, ww13m, ww24p, ww24m)
!========================================================================


! Input
! gami    Gamma defined by Eq. (22) in Toon et al.
! ak      lambda defined by Eq. (21) in Toon et al.
! taul    Optical thickness of the layer
! xi      xi = 0 at the top of the layer
!         xi = 1 at the bottom of the layer
! wp      Weighting function of incident upward diffuse
!         from the bottom of the layer
! wm      Weighting function of incident downward
!         diffuse from the top of the layer
!
! Output
! ww13p
! ww13m
! ww24p
! ww24m
   
      implicit none

      real taul, xi
      real*8 ak, gami, wp, wm
      real*8 l1, l2, l3, l4
      real*8 denom
      real*8 e1wm, e2wp, e3wm, e4wp
      real*8 ww13m, ww24m, ww13p, ww24p


      denom = 1.0D0 - dexp(-2.0D0 * ak * DBLE(taul)) * gami**2
      l1 = gami*dexp(-2.0D0*ak*DBLE(taul)+DBLE(xi)*ak*DBLE(taul))
      l2 = gami * dexp(-ak * DBLE(taul) - DBLE(xi) * ak * DBLE(taul))
      l3 = -dexp(DBLE(-xi) * ak * DBLE(taul))
      l4 = -dexp(-ak * DBLE(taul) + DBLE(xi) * ak * DBLE(taul))

      l1 = l1 / denom
      l2 = l2 / denom
      l3 = l3 / denom
      l4 = l4 / denom

      e1wm = l1 * wm
      e2wp = l2 * wp
      e3wm = l3 * wm
      e4wp = l4 * wp

      ww13m = e1wm + e3wm * gami
      ww24m = e4wp + e2wp * gami
      ww13p = e1wm * gami + e3wm
      ww24p = e4wp * gami + e2wp

      return
      end


!========================================================================
      subroutine  &
     &  get_ww_ee_gwtsa(gamma, lambda, tau, c_plus, c_minus, &
     &            nu, u0, cu0, c_corr, &
     &            ww13p0, ww13m0, ww24p0, ww24m0, &
     &            ww13p1, ww13m1, ww24p1, ww24m1)
!========================================================================
      implicit none

!  JLD opt code logical and integer values follow
      logical g1_active, g2_active
      integer I
!  JLD opt code logical and integer values end
      real tau, u0, cu0
      real*8 gamma, lambda, c_plus, c_minus, nu
      real*8 beta
      real*8 g1_first_term0, g1_second_term0
      real*8 g1_first_term1, g1_second_term1
      real*8 g1_oldfirst_term0, g1_oldsecond_term0
      real*8 g1_oldfirst_term1, g1_oldsecond_term1
      real*8 g2_first_term0, g2_second_term0
      real*8 g2_first_term1, g2_second_term1
      real*8 g2_oldfirst_term0, g2_oldsecond_term0
      real*8 g2_oldfirst_term1, g2_oldsecond_term1
      real*8 ww13p0, ww13m0, ww24p0, ww24m0
      real*8 ww13p1, ww13m1, ww24p1, ww24m1
      real*8 e1wm0, e2wp0, e3wm0, e4wp0
      real*8 e1wm1, e2wp1, e3wm1, e4wp1
      real*8 c_corr
!   JLD opt code data arrays and scalars follow
      real*8 odd_100(100), evn_100(100), gam_odd, gam_evn
      real*8 comdiv0, comdiv1, xi, x, y, z, enorm, ri
      real*8 zcu0p1, oddx, evenx, twoix, zp1
!   JLD opt code data structures end

      real*8 epsilon, delta

      data epsilon / 1.0d-100 /
      data delta / 1.0d-5 /
!   JLD opt code initialization follows:

      data odd_100 / &
     + 1.0D0,  3.0D0,  5.0D0,  7.0D0,  9.0D0, &
     +11.0D0, 13.0D0, 15.0D0, 17.0D0, 19.0D0, &
     +21.0D0, 23.0D0, 25.0D0, 27.0D0, 29.0D0,&
     +31.0D0, 33.0D0, 35.0D0, 37.0D0, 39.0D0,&
     +41.0D0, 43.0D0, 45.0D0, 47.0D0, 49.0D0,&
     +51.0D0, 53.0D0, 55.0D0, 57.0D0, 59.0D0,&
     +61.0D0, 63.0D0, 65.0D0, 67.0D0, 69.0D0,&
     +71.0D0, 73.0D0, 75.0D0, 77.0D0, 79.0D0,&
     +81.0D0, 83.0D0, 85.0D0, 87.0D0, 89.0D0,&
     +91.0D0, 93.0D0, 95.0D0, 97.0D0, 99.0D0,&
     +101.0D0, 103.0D0, 105.0D0, 107.0D0, 109.0D0,&
     +111.0D0, 113.0D0, 115.0D0, 117.0D0, 119.0D0,&
     +121.0D0, 123.0D0, 125.0D0, 127.0D0, 129.0D0,&
     +131.0D0, 133.0D0, 135.0D0, 137.0D0, 139.0D0,&
     +141.0D0, 143.0D0, 145.0D0, 147.0D0, 149.0D0,&
     +151.0D0, 153.0D0, 155.0D0, 157.0D0, 159.0D0,&
     +161.0D0, 163.0D0, 165.0D0, 167.0D0, 169.0D0,&
     +171.0D0, 173.0D0, 175.0D0, 177.0D0, 179.0D0,&
     +181.0D0, 183.0D0, 185.0D0, 187.0D0, 189.0D0,&
     +191.0D0, 193.0D0, 195.0D0, 197.0D0, 199.0D0 /

      data evn_100 / &
     + 0.0D0,  2.0D0,  4.0D0,  6.0D0,  8.0D0,&
     +10.0D0, 12.0D0, 14.0D0, 16.0D0, 18.0D0,&
     +20.0D0, 22.0D0, 24.0D0, 26.0D0, 28.0D0,&
     +30.0D0, 32.0D0, 34.0D0, 36.0D0, 38.0D0,&
     +40.0D0, 42.0D0, 44.0D0, 46.0D0, 48.0D0,&
     +50.0D0, 52.0D0, 54.0D0, 56.0D0, 58.0D0,&
     +60.0D0, 62.0D0, 64.0D0, 66.0D0, 68.0D0,&
     +70.0D0, 72.0D0, 74.0D0, 76.0D0, 78.0D0,&
     +80.0D0, 82.0D0, 84.0D0, 86.0D0, 88.0D0,&
     +90.0D0, 92.0D0, 94.0D0, 96.0D0, 98.0D0,&
     +100.0D0, 102.0D0, 104.0D0, 106.0D0, 108.0D0,&
     +110.0D0, 112.0D0, 114.0D0, 116.0D0, 118.0D0,&
     +120.0D0, 122.0D0, 124.0D0, 126.0D0, 128.0D0,&
     +130.0D0, 132.0D0, 134.0D0, 136.0D0, 138.0D0,&
     +140.0D0, 142.0D0, 144.0D0, 146.0D0, 148.0D0,&
     +150.0D0, 152.0D0, 154.0D0, 156.0D0, 158.0D0,&
     +160.0D0, 162.0D0, 164.0D0, 166.0D0, 168.0D0,&
     +170.0D0, 172.0D0, 174.0D0, 176.0D0, 178.0D0,&
     +180.0D0, 182.0D0, 184.0D0, 186.0D0, 188.0D0,&
     +190.0D0, 192.0D0, 194.0D0, 196.0D0, 198.0D0 /

      g1_first_term0 = 0.0
      g1_second_term0 = 0.0
      g1_first_term1 = 0.0
      g1_second_term1 = 0.0
      g1_oldfirst_term0 = 0.0
      g1_oldsecond_term0 = 0.0
      g1_oldfirst_term1 = 0.0
      g1_oldsecond_term1 = 0.0
      g1_active = .TRUE.

      g2_first_term0 = 0.0
      g2_second_term0 = 0.0
      g2_first_term1 = 0.0
      g2_second_term1 = 0.0
      g2_oldfirst_term0 = 0.0
      g2_oldsecond_term0 = 0.0
      g2_oldfirst_term1 = 0.0
      g2_oldsecond_term1 = 0.0
      g2_active = .TRUE.
!
!  JLD opt code - compute the invariants from g_one_n and g_two_n
!  JLD opt code - prior to calling them (halves the computations)
      xi = 1.0D0
      x = (xi * lambda * DBLE(tau)) / nu
      y = (xi * DBLE(cu0 * tau)) / (DBLE(u0) * nu)
      z = (c_corr * DBLE(tau)) / (DBLE(u0) * nu)
      zp1 = z + 1.0D0
      enorm = (1.0D0 / zp1)**(nu)
      zcu0p1 = 1.0D0 + DBLE(cu0) * z

!  JLD opt code initialization ends
!
!  JLD opt code - g_one_n and g_two_n shared 2 common terms that are
!  JLD opt code - invariant.  In g_one_n, the second_term0 divisor
!  JLD opt code - matched the first_term0 divisor in g_two_n.  In
!  JLD opt code - g_one_n, the first_term1 divisor matched the
!  JLD opt code - second_term1 divisor in g_two_n.  Since they are
!  JLD opt code - invariant they can be computed here instead of
!  JLD opt code - 100 times per call in each of g_one_n and g_two_n.
!  JLD opt code
!  JLD opt code - All the terms in g_one_n and g_two_n shared the
!  JLD opt code - even and odd numerators (gamma**even and
!  JLD opt code - gamma**odd where 0 <= even <= 198 by 2 and
!  JLD opt code - 1 <= odd <= 199 by 2)
!  JLD opt code
!  JLD opt code - g_one_n and g_two_n have been eliminated since they
!  JLD opt code - required many common and invariant terms that
!  JLD opt code - involve **, *, -, +, and / operations.  First
!  JLD opt code - analysis revealed that during daytime samples
!  JLD opt code - CPU resource was > 23% for each of the 2 
!  JLD opt code - subroutines.  The CPU resource was concentrated
!  JLD opt code - in the POW intrinsic code due to the usage of the
!  JLD opt code - ** operator.  The revised code minimizes the
!  JLD opt code - the ** usage as well as multiplications.  The
!  JLD opt code - compiler can optimize some of the invariant code
!  JLD opt code - but not too well across subroutines.  Now, let the
!  JLD opt code - compiler do its work on this code.  Test results
!  JLD opt code - indicate that the CPU resource for this SR has
!  JLD opt code - been reduced from > 46.5% to 36.4%.  :>)
!  JLD opt code - The 36.4% CPU resource demand for this SR is
!  JLD opt code - now almost entirely due to the ** operations!

      DO 1000 I = 1, 100
        ri = DBLE(I)
        twoix = 2.0D0 * ri * x
        oddx = odd_100(I) * x
        evenx = evn_100(I) * x
        gam_odd = gamma**odd_100(I)
        gam_evn = gamma**evn_100(I)
        comdiv0 = (zcu0p1 + oddx + y)**nu
        comdiv1 = (zp1 + oddx)**nu 
        
        if(g1_active) then
          g1_first_term0 = g1_first_term0 + gam_odd / ((zp1+twoix)**nu)

          g1_second_term0 = g1_second_term0 + gam_evn / comdiv0
          
          g1_first_term1 = g1_first_term1 + gam_odd / comdiv1

          g1_second_term1 = g1_second_term1 + &
     &    gam_evn / ((zcu0p1 + evenx + y)**nu)

          if (g1_first_term0 - g1_oldfirst_term0 .gt. delta .or. &
     &      g1_second_term0 - g1_oldsecond_term0 .gt. delta .or. &
     &      g1_first_term1 - g1_oldfirst_term1   .gt. delta .or. &
     &      g1_second_term1 - g1_oldsecond_term1 .gt. delta) then
     
            g1_oldfirst_term0 = g1_first_term0
            g1_oldsecond_term0 = g1_second_term0
            g1_oldfirst_term1 = g1_first_term1
            g1_oldsecond_term1 = g1_second_term1
          else
            g1_active = .FALSE.
          end if
        end if
        
        if(g2_active) then
          g2_first_term0 = g2_first_term0 + gam_odd / comdiv0

          g2_second_term0 = g2_second_term0+gam_evn / ((zp1+evenx)**nu)

          g2_first_term1 = g2_first_term1 +  &
     &      gam_odd / ((zcu0p1 + twoix + y)**nu)

          g2_second_term1 = g2_second_term1 + gam_evn / comdiv1

          if (g2_first_term0 - g2_oldfirst_term0 .gt. delta .or. &
     &      g2_second_term0 - g2_oldsecond_term0 .gt. delta .or. &
     &      g2_first_term1 - g2_oldfirst_term1   .gt. delta .or. &
     &      g2_second_term1 - g2_oldsecond_term1 .gt. delta) then
     
            g2_oldfirst_term0 = g2_first_term0
            g2_oldsecond_term0 = g2_second_term0
            g2_oldfirst_term1 = g2_first_term1
            g2_oldsecond_term1 = g2_second_term1     
          else
            g2_active = .FALSE.
          end if
        end if
        
        if(.NOT.(g1_active .or. g2_active)) exit
 1000 continue

      if (enorm .ne. 0.0) then
        e1wm0 = c_minus * g1_first_term0 / enorm
        e1wm1 = c_minus * g1_first_term1 / enorm
        e3wm0 = -c_minus * g2_second_term0 / enorm
        e3wm1 = -c_minus * g2_second_term1 / enorm
        if (cu0 .eq. 0.0) then
          e4wp0 = -c_plus * g1_second_term0
          e4wp1 = -c_plus * g1_second_term1
          e2wp0 = c_plus * g2_first_term0
          e2wp1 = c_plus * g2_first_term1
        else
          e4wp0 = -c_plus * g1_second_term0 / enorm
          e4wp1 = -c_plus * g1_second_term1 / enorm
          e2wp0 = c_plus * g2_first_term0 / enorm
          e2wp1 = c_plus * g2_first_term1 / enorm
        end if
      else
        e1wm0 = c_minus * g1_first_term0
        e4wp0 = -c_plus * g1_second_term0
        e1wm1 = c_minus * g1_first_term1
        e4wp1 = -c_plus * g1_second_term1
        e2wp0 = c_plus * g2_first_term0
        e3wm0 = -c_minus * g2_second_term0
        e2wp1 = c_plus * g2_first_term1
        e3wm1 = -c_minus * g2_second_term1
      end if

      if (dabs(e4wp0) .lt. epsilon) e4wp0 = epsilon
      if (dabs(e4wp1) .lt. epsilon) e4wp1 = epsilon
      if (dabs(e2wp0) .lt. epsilon) e2wp0 = epsilon
      if (dabs(e2wp1) .lt. epsilon) e2wp1 = epsilon

        ww13m0 = e1wm0 + e3wm0 * gamma
        ww24m0 = e4wp0 + e2wp0 * gamma
        ww13p0 = e1wm0 * gamma + e3wm0
        ww24p0 = e4wp0 * gamma + e2wp0

        ww13m1 = e1wm1 + e3wm1 * gamma
        ww24m1 = e4wp1 + e2wp1 * gamma
        ww13p1 = e1wm1 * gamma + e3wm1
        ww24p1 = e4wp1 * gamma + e2wp1

      return
      end

!========================================================================
       subroutine  &
     &  g_one_n_int(gamma, lambda, c_plus, c_minus, nu, tau, u0, cu0, &
     &          c_corr, &
     &          e1wm0, e4wp0, e1wm1, e4wp1)
!========================================================================

      implicit double precision(a-h, o-z) !by SHam
      implicit integer (i-n) !by SHam

      real tau, xi, u0, cu0
      real*8 c_corr
      real*8 gamma, lambda, c_plus, c_minus, nu
      real*8 first_term0, second_term0
      real*8 first_term1, second_term1
      real*8 oldfirst_term0, oldsecond_term0
      real*8 oldfirst_term1, oldsecond_term1
      real*8 x, y, z, e1wm0, e4wp0, e1wm1, e4wp1, enorm
      real*8 epsilon
      real*8 denom1, denom2, denom3, denom4
      real   delta

      integer inu


      data epsilon / 1.0d-100 /
      data delta   / 1.0e-5 /

      first_term0 = 0.0
      second_term0 = 0.0
      first_term1 = 0.0
      second_term1 = 0.0

      oldfirst_term0 = first_term0
      oldsecond_term0 = second_term0
      oldfirst_term1 = first_term0
      oldsecond_term1 = second_term0

      xi = 1.0
! JLD Fixes follow for mixed mode arithmetic
      x = (DBLE(xi) * lambda * DBLE(tau)) / nu
      y = DBLE((cu0 * xi * tau)) / (DBLE(u0) * nu)
      z = (c_corr * DBLE(tau)) / (DBLE(u0) * nu)

      inu = idnint(nu)

      do 1000 i = 1, 100
        ri = real(i)
        denom1 = 1.0D0
        denom2 = 1.0D0
        denom3 = 1.0D0
        denom4 = 1.0D0

        do 1100 j = 1, inu
          denom1 = denom1 * (1.0D0 + z + 2.0D0*DBLE(ri)*x)
          denom2 = denom2 * (1.0D0 + z + (2.0D0*DBLE(ri)-1.0D0)*x + y)
          denom3 = denom3 * (1.0D0 + z + (2.0D0*DBLE(ri)-1.0D0)*x)
          denom4 = denom4 * (1.0D0 + z + (2.0D0*DBLE(ri)-2.0D0)*x + y)
 1100   continue

        first_term0 = first_term0 +  &
     &    (gamma**(2.0*ri-1.0)) / denom1

        second_term0 = second_term0 + &
     &    (gamma**(2.0*ri-2.0)) / denom2

        first_term1 = first_term1 + &
     &    (gamma**(2.0*ri-1.0)) / denom3

        second_term1 = second_term1 + &
     &    (gamma**(2.0*ri-2.0)) / denom4

        if (first_term0 - oldfirst_term0 .lt. delta .and. &
     &      second_term0 - oldsecond_term0 .lt. delta .and. & 
     &      first_term0 - oldfirst_term1 .lt. delta .and. &
     &      second_term0 - oldsecond_term1 .lt. delta) goto 2000

        oldfirst_term0 = first_term0
        oldsecond_term0 = second_term0
        oldfirst_term1 = first_term0
        oldsecond_term1 = second_term0

 1000 continue 

! computing normalization factor
 2000 enorm = (1.0D0 / (1.0D0 + z))**(nu)

      if (enorm .ne. 0.0) then
        e1wm0 = c_minus * first_term0 / enorm
        e4wp0 = -c_plus * second_term0 / enorm
        e1wm1 = c_minus * first_term1  / enorm
        e4wp1 = -c_plus * second_term1 / enorm
      else
        e1wm0 = c_minus * first_term0
        e4wp0 = -c_plus * second_term0
        e1wm1 = c_minus * first_term1
        e4wp1 = -c_plus * second_term1
      end if

!      if (abs(e1wp0) .lt. epsilon) 
!     &    e1wp0 = epsilon
!      if (abs(e1wp1) .lt. epsilon) 
!     &    e1wp1 = epsilon
      if (dabs(e4wp0) .lt. epsilon)  &
     &    e4wp0 = epsilon
      if (dabs(e4wp1) .lt. epsilon)  &
     &    e4wp1 = epsilon

      return
      end

!========================================================================
      subroutine  &
     &  g_two_n_int(gamma, lambda, c_plus, c_minus, nu, tau, u0, cu0,&
     &          c_corr, &
     &          e2wp0, e3wm0, e2wp1, e3wm1)
!========================================================================
      implicit double precision(a-h, o-z) !by SHam
      implicit integer (i-n) !by SHam

      real tau, xi, u0, cu0
      real*8 c_corr
      real*8 gamma, lambda, c_plus, c_minus, nu
      real*8 first_term0, second_term0
      real*8 first_term1, second_term1
      real*8 x, y, z, e2wp0, e3wm0, e2wp1, e3wm1, enorm
      real*8 epsilon
      real*8 denom1, denom2, denom3, denom4
      real   delta

      integer inu

      data epsilon / 1.0d-100 /
      data delta   / 1.0e-5 /

      g2 = 0.0
      first_term0 = 0.0
      second_term0 = 0.0
      first_term1 = 0.0
      second_term1 = 0.0

      oldfirst_term0 = first_term0
      oldsecond_term0 = second_term0
      oldfirst_term1 = first_term0
      oldsecond_term1 = second_term0

      xi = 1.0
! JLD Fixes for mixed mode arithmetic follow
      x = (DBLE(xi) * lambda * DBLE(tau)) / nu
      y = DBLE((cu0 * xi * tau)) / (DBLE(u0) * nu)
      z = (c_corr * DBLE(tau)) / (DBLE(u0) * nu)

      inu = idnint(nu)

      do 1000 i = 1, 100
        ri = real(i)
        denom1 = 1.0D0
        denom2 = 1.0D0
        denom3 = 1.0D0
        denom4 = 1.0D0

        do 1100 j = 1, inu
          denom1 = denom1 * (1.0D0 + z + DBLE((2.0*ri-1.0))*x + y)
          denom2 = denom2 * (1.0D0 + z + DBLE((2.0*ri-2.0))*x)
          denom3 = denom3 * (1.0D0 + z + DBLE(2.0*ri)*x + y)
          denom4 = denom4 * (1.0D0 + z + DBLE((2.0*ri-1.0))*x)
 1100   continue

        first_term0 = first_term0 + &
     &    (gamma**(2.0*ri-1.0)) / denom1

        second_term0 = second_term0 + &
     &    (gamma**(2.0*ri-2.0)) / denom2

        first_term1 = first_term1 + &
     &    (gamma**(2.0*ri-1.0)) / denom3

        second_term1 = second_term1 + & 
     &    (gamma**(2.0*ri-2.0)) / denom4

        if (first_term0 - oldfirst_term0 .lt. delta .and. &
     &      second_term0 - oldsecond_term0 .lt. delta .and. & 
     &      first_term0 - oldfirst_term1 .lt. delta .and. &
     &      second_term0 - oldsecond_term1 .lt. delta) goto 2000

        oldfirst_term0 = first_term0
        oldsecond_term0 = second_term0
        oldfirst_term1 = first_term0
        oldsecond_term1 = second_term0

 1000 continue

! computing normalization factor
 2000 enorm = (1.0D0 / (1.0D0 + z))**(nu)

      if (enorm .ne. 0.0) then
        e2wp0 = c_plus * first_term0 / enorm
        e3wm0 = -c_minus * second_term0 / enorm
        e2wp1 = c_plus * first_term1 / enorm
        e3wm1 = -c_minus * second_term1 / enorm
      else
        e2wp0 = c_plus * first_term0
        e3wm0 = -c_minus * second_term0
        e2wp1 = c_plus * first_term1
        e3wm1 = -c_minus * second_term1
      end if

      if (dabs(e2wp0) .lt. epsilon)  &
     &    e2wp0 = epsilon
      if (dabs(e2wp1) .lt. epsilon)  &
     &    e2wp1 = epsilon
!      if (abs(e3wp0) .lt. epsilon) 
!     &    e3wp0 = epsilon
!      if (abs(e3wp1) .lt. epsilon) 
!     &    e3wp1 = epsilon

      return
      end


!========================================================================
      subroutine gwtsa_add &
     &  (nlayer,rsfx,u0,opd,opdnd,taul,taulnd,w0,g0, &
     &     nu,c_frctn,cum_c_frctn,taul_clear,taulnd_clear, &
     &     e1,e2,e3,e4,e5,e6,e7,e8,af,bf,ef,cef,cefnd, &
     &     c_plus,c_minus,ak, &
     &     gami, &
     &     sol_fluxup, sol_fluxdn, direct_nd)
!========================================================================

!     ***************************************************************
!     *  purpose             :  defines source terms, form matrix   *
!     *                         for multiple layers and solve tri-  *
!     *                         diagnol equations to obtain mean    *
!     *                         intensity and net flux.             *
!     *  subroutines called  :  get_ee, get_ww_ee_gwtsa             *
!     *  input               :  nlayer,rsfx,u0                      *
!     *                      :  opd,opdnd,taul,taulnd,w0,g0         *
!     *                      :  nu,c_frctn,cum_c_frctn              *
!     *                      :  e1,e2,e3,e4,e5,e6,e7,e8,af,bf,ef    *
!     *                      :  c_plus,c_minus,ak                   *
!     *  output              :  fnet,sol_fluxup,sol_fluxdn          *
!     *                      :  direct_nd                           *
!     * *************************************************************

! define the dimensions used by the radiation model but might be
! specified by an external model

! ivert  = maximum number of layers;
! ilayer = maximum number of layer boundaries
! idbl   = twice the maximum number of layer boundaries

!     USE FUINPUT ,only: nvx !Ed4
      USE FF_INPUT ,only: maxlay !Ed5

      implicit none

      integer ivert, ilayer, idbl
      parameter (ivert=maxlay) !Ed5 nvx -> maxlay
      parameter (ilayer=ivert+1, idbl=2*ilayer)

!  double precision


      real taul(*), taulnd(*), w0(*), g0(*), opd(*), opdnd(*)
      real cef(*), cefnd(*)
      real rsfx, u0, dicld
      real taul_clear(*),taulnd_clear(*)

      real*8 nu(*), c_frctn(*), cum_c_frctn(*)

      real*8 e1(ilayer), e2(ilayer), e3(ilayer), e4(ilayer)
      real*8 e5(ilayer), e6(ilayer), e7(ilayer), e8(ilayer)
      real*8 c_plus(ilayer), c_minus(ilayer)
      real*8 ak(ilayer)
      real*8 gami(ilayer)
      real*8 el3(ilayer), ee3(ilayer), ee3nd(ilayer)
      real*8 el3nd(ilayer)
      real*8 ee13p_r, ee13m_r, ee24p_r, ee24m_r
      real*8 ee13p0(ilayer), ee13m0(ilayer)
      real*8 ee24p0(ilayer), ee24m0(ilayer)
      real*8 ee13p1(ilayer), ee13m1(ilayer)
      real*8 ee24p1(ilayer), ee24m1(ilayer)
      real*8 cm2_d, cp2_d, cm2_r, cp2_r
      real*8 c_corr

      real*8 sol_fluxup(ilayer), sol_fluxdn(ilayer)
      real*8 direct(ilayer)
      real*8 direct_nd(ilayer)
      real*8 cpb(ilayer), cp(ilayer), cmb(ilayer), cm(ilayer)
      real*8 as(idbl),af(idbl), bf(idbl), df(idbl), ds(idbl)
      real*8 ef(idbl), xk(idbl)

      real*8 epsilon, sfcs
      real*8 x1, x2, x, x2_clear
      real*8 x1nd, x2nd, x2nd_clear
      real*8  xj1, xj2, xj1nd, xj2nd
      real*8 c2, c2_clear
      real*8 cp1, cm1
      real*8 ee13p0_d, ee13m0_d, ee24p0_d, ee24m0_d 
      real*8 ee13p1_d, ee13m1_d, ee24p1_d, ee24m1_d
! JLD fix for making du0 double precision
!      real sol, sq3, du0
      real*8 du0
      real sol, sq3
      integer nlayer, jdble, jn, isl, irs, j, j1, jd
      integer icld
! JLD Fix for single prec literal assigned to dbl prec var
!       data epsilon / 1.0e-15 /
       data epsilon / 1.0D-15 /
       
       jdble = nlayer * 2 - 2
       jn = jdble - 1
       sol = 1.0
       sq3 = 3.0**(1.0/2.0)
       icld = 0 

       c_corr=0.0 !Seiji
!  flag for solar(isl) and IR(irs)
       isl = 1
       irs = 0

!     this subroutine forms the matrix for the multiple layers and
!     uses a tridiagonal routine to find radiation in the entire
!     atmosphere.
!
!     ******************************
!     *   calculations for solar   *
!     ******************************
      if(isl .ne. 0)  then
        du0                =  1.0D0/DBLE(u0)
       
  

        do 10 j            =  1,nlayer

          if(j.ne.1) then

            j1=j-1

          else

            j1=j

          endif
      
! computing direct irradiance ----------------------------------------------
! with delta approximation
! JLD Fixes for mixed mode arithmetic follow
          x1          =  DBLE(opd(j))*du0
          x2          =  DBLE(taul(j))*du0
          x2_clear    =  DBLE(taul_clear(j))*du0
          if(x1.gt.1000.0D0)  x1 = 1000.0D0
          if(x2.gt.1000.0D0)  x2 = 1000.0D0
          if(x2_clear .gt. 1000.0D0) x2_clear = 1000.0D0

          xj1          =  DBLE(opd(j1))*du0
          xj2          =  DBLE(taul(j1))*du0
          if(xj1.gt.1000.0D0)  xj1 = 1000.0D0
          if(xj2.gt.1000.0D0)  xj2 = 1000.0D0

          ee3(j)          =  dexp(-x1)
          el3(j)          =  dexp(-x2)

! without delta approximation
          x1nd          =  DBLE(opdnd(j))*du0
          x2nd          =  DBLE(taulnd(j))*du0
          x2nd_clear    =  DBLE(taulnd_clear(j))*du0
          if(x1nd.gt.1000.0D0)  x1nd = 1000.0D0
          if(x2nd.gt.1000.0D0)  x2nd = 1000.0D0
          if(x2nd_clear.gt.1000.0D0)  x2nd_clear = 1000.0D0

          xj1nd          =  DBLE(opdnd(j1))*du0
          xj2nd          =  DBLE(taulnd(j1))*du0
          if(xj1nd.gt.1000.0D0)  xj1nd = 1000.0D0
          if(xj2nd.gt.1000.0D0)  xj2nd = 1000.0D0

          ee3nd(j)          =  dexp(-x1nd)
          el3nd(j)            =  dexp(-x2nd)

          if (j .eq. 1) then
            direct(j) = DBLE(u0)
            direct_nd(j) = DBLE(u0)

            c2          =  ak(j)*ak(j) - du0*du0

            if(dabs(c2).le.epsilon)          c2=epsilon

! equation 23 and 24 in Toon et al. (1989)

            cp1         =  DBLE(w0(j)) * c_plus(j)  / c2
            cm1         =  DBLE(w0(j)) * c_minus(j) / c2

            cp(j)       =  cp1 * direct(j1) * du0
            cm(j)       =  cm1 * direct(j1) * du0
            cpb(j)      =  cp1 * direct(j) * du0
            cmb(j)      =  cm1 * direct(j) * du0
          else
            if (c_frctn(j) .eq. 0.0) then

              direct(j)    = direct(j1) * el3(j)
              direct_nd(j)  = direct_nd(j1) * el3nd(j)

              c2          =  ak(j)*ak(j) - du0*du0

              if(dabs(c2).le.epsilon)          c2=epsilon

! equation 23 and 24 in Toon et al. (1989)

              cp1         =  DBLE(w0(j)) * c_plus(j)  / c2
              cm1         =  DBLE(w0(j)) * c_minus(j) / c2

              cp(j)       =  cp1 * direct(j1) * du0
              cm(j)       =  cm1 * direct(j1) * du0
              cpb(j)      =  cp1 * direct(j) * du0
              cmb(j)      =  cm1 * direct(j) * du0



              call get_ee(gami(j), ak(j), taul(j), cm(j), cpb(j), 0.0,&
     &          ee13p_r, ee13m_r, ee24p_r, ee24m_r)

              ee13p0(j) = ee13p_r
              ee13m0(j) = ee13m_r
!              ee24p0(j) = ee24p_r
              ee24p0(j) = 0.0
              ee24m0(j) = ee24m_r

              call get_ee(gami(j), ak(j), taul(j), cm(j), cpb(j), 1.0,&
     &          ee13p_r, ee13m_r, ee24p_r, ee24m_r)

              ee13p1(j) = ee13p_r
              ee13m1(j) = ee13m_r
              ee24p1(j) = ee24p_r
              ee24m1(j) = ee24m_r

            else

              if (nu(j) .ge. 100.0D0) then

                direct(j) = direct(j1) * el3(j)
                direct_nd(j) = direct_nd(j1) * el3nd(j)

              else

                direct(j) = direct(j1) &
     &                * (1.0D0 + x2 / (nu(j)))**(-nu(j))

                direct_nd(j) = direct_nd(j1) &
     &                * (1.0D0 + x2nd / (nu(j)))**(-nu(j))

!               print*, 'cloudtop', j, 1.0 +x2 / nu(j), 
!     &                 1.0 + x2nd/nu(j), taul(j), nu(j),
!     &                 direct_nd(j), direct(j)

              endif

              if (cum_c_frctn(j1) .gt. 0.0  &
     &            .and. c_frctn(j) .gt. 0.0) then

                c_corr = DBLE(cef(j)) 

!                direct(j) = direct(j1) * exp(-x2_clear)
!     &                  * ((1.0 + c_corr 
!     &                  * (x2-x2_clear) / nu(j))
!     &                  / (1.0 + (c_corr * (x2-x2_clear)
!     *                   + (x2-x2_clear)) 
!     &                  / nu(j)))**(nu(j))
 
                direct(j) = direct(j1) &
     &                  * ((1.0D0 + c_corr * x2 / nu(j)) &
     &                  / (1.0D0 + (c_corr * x2 + x2) &
     &                  / nu(j)))**(nu(j))


!               print*, 'no corr', j, 1.0 + c_corr * x2 / nu(j), 
!     &                 1.0 + (c_corr * x2 + x2)/nu(j), taul(j), nu(j),
!     &                 direct(j)

                c_corr = DBLE(cefnd(j)) 

                direct_nd(j) = direct_nd(j1) * dexp(-x2nd_clear) &
     &                  * ((1.0D0 + c_corr  &
     &                  * (x2nd-x2nd_clear) / nu(j)) &
     &                  / (1.0D0 + (c_corr * (x2nd-x2nd_clear) &
     &                  + (x2nd-x2nd_clear))  &
     &                  / nu(j)))**(nu(j))

!               print*, 'corr', j, 1.0 + c_corr * x2nd / nu(j), 
!     &                 1.0 + (c_corr * x2nd + x2nd)/nu(j), taulnd(j),
!     &                 direct_nd(j)
              end if

!------------------------------------------------------------------------


              c2          =  ak(j)*ak(j) - du0*du0

              if(dabs(c2).le.epsilon)          c2=epsilon


! equation 23 and 24 in Toon et al. (1989)


              cp1         =  DBLE(w0(j)) * c_plus(j)  / c2
              cm1         =  DBLE(w0(j)) * c_minus(j) / c2


              cp(j)   = direct(j1) * cp1 * du0

              cm(j)   = direct(j1) * cm1 * du0 

              cpb(j)  = direct(j) * cp1 * du0 

              cmb(j)  = direct(j) * cm1 * du0 


              if (nu(j) .lt. 100.0D0) then      
! gwtsa 
     
                cm2_d = direct(j1) * cm1 * du0 
                cp2_d = direct(j1) * cp1 * du0 


                if (cum_c_frctn(j1) .gt. 0.0  &
     &              .and. c_frctn(j) .gt. 0.0) then
                  c_corr = cef(j) 
                else
                  c_corr=0.0
                endif 

                call get_ww_ee_gwtsa           &                         
     &          (gami(j), ak(j), taul(j), cp2_d, cm2_d, nu(j), &
     &           u0, 1.0, c_corr,                               &                 
     &           ee13p0_d, ee13m0_d, ee24p0_d, ee24m0_d,         &       
     &           ee13p1_d, ee13m1_d, ee24p1_d, ee24m1_d)                
              else

                cm2_d = direct(j1) * cm1 * du0 
                cp2_d = direct(j1) * cp1 * el3(j) * du0 

                call get_ee(gami(j), ak(j), taul(j), cm2_d, cp2_d, 0.0,&
     &            ee13p0_d, ee13m0_d, ee24p0_d, ee24m0_d)

                call get_ee(gami(j), ak(j), taul(j), cm2_d, cp2_d, 1.0,&
     &            ee13p1_d, ee13m1_d, ee24p1_d, ee24m1_d)
              end if


              ee13p0(j) = ee13p0_d
              ee13m0(j) = ee13m0_d
              ee24p0(j) = ee24p0_d
              ee24m0(j) = ee24m0_d

              ee13p1(j) = ee13p1_d
              ee13m1(j) = ee13m1_d
              ee24p1(j) = ee24p1_d
              ee24m1(j) = ee24m1_d
            end if  
          end if
! ----------------------------------------------------------------
 10     continue
     
!        print*, 'I am here', direct_nd(nlayer), direct(nlayer)

!       calculate sfcs, the source at the bottom.
        
        sfcs         =  direct(nlayer) * DBLE(rsfx)
      end if
!
!     ******************************
!     * calculations for infrared. *
!     ******************************
!
!      if(irs .ne. 0)  then
!
!        do 30 j           =   1,nlayer
!
!          if(j.eq.1) then
!            kindex = 1
!          else
!            kindex = j-1
!          endif
!
!          b3(j)     = 1.0/(b1(j)+b2(j))
!          cp(j)     = (ptemp(kindex)+slope(j)*b3(j))*u1s
!          cpb(j)    = cp(j) + slope(j)*taul(j)*u1s
!          cm(j)     = (ptemp(kindex)-slope(j)*b3(j))*u1s
!          cmb(j)    = cm(j) + slope(j)*taul(j)*u1s
!          el3(j)    = 0.0
!          direct(j) = 0.0
!          ee3(j)    = 0.0
!
! 30     continue
!
!        sfcs          = emis*ptempg*pi
!
!      end if

      j                =  1

      do 42 jd         =  2,jn,2
        j             =  j + 1

!           here are the even matrix elements
        df(jd) = (ee13m0(j+1) + ee24m0(j+1) + cp(j+1)  &
     &         - ee13m1(j) - ee24m1(j) - cpb(j))*e3(j+1) &
     &         + (ee13p1(j) + ee24p1(j) + cmb(j) &
     &         - ee13p0(j+1) - ee24p0(j+1) - cm(j+1))*e7(j+1)


!           here are the odd matrix elements except for the top.

        df(jd+1) = (ee13m0(j+1) + ee24m0(j+1) + cp(j+1)  &
     &         - ee13m1(j) - ee24m1(j) - cpb(j))*e2(j)   &
     &         + (ee13p1(j) + ee24p1(j) + cmb(j) &
     &         - ee13p0(j+1) - ee24p0(j+1) - cm(j+1))*e6(j)

 42   continue

!     here are the top and bottom boundary conditions as well as the
!     beginning of the tridiagonal solution definitions. i assume no
!     diffuse radiation is incident at the top.
!

       ee13m1(1) =0 !! FRED
       ee24m1(1) =0 !! FRED
 
      df(1)     = ee13m0(2) + ee24m0(2) + cp(2) &
     &          - ee13m1(1) - ee24m1(1) - cpb(1)
 

      if (rsfx .gt. 0.0) then
        df(jdble)  &
     &    = DBLE(rsfx) * (ee13p1(nlayer) + ee24p1(nlayer) + cmb(nlayer)) &
     &    - ee13m1(nlayer) - ee24m1(nlayer) - cpb(nlayer) + sfcs
      else
        df(jdble)  &
     &    = ee13p1(nlayer) + ee24p1(nlayer) + cmb(nlayer) + sfcs 
      end if

      ds(jdble) = df(jdble)/bf(jdble)
      as(jdble) = af(jdble)/bf(jdble)

                   
!
!     ********************************************
!     *     we solve the tridiagonal equations   *
!     ********************************************
!
! This block is following eq. 45, 46, and 47 in Toon et al. (1998)

      do 47 j           = 2, jdble
        if (dabs(bf(jdble+1-j) - ef(jdble+1-j)*as(jdble+2-j)) &
     &      .lt. 1.0d-308) then
!          x = abs(bf(jdble+1-j) - ef(jdble+1-j)*as(jdble+2-j))
!     &      / (bf(jdble+1-j) - ef(jdble+1-j)*as(jdble+2-j))
          x = 1.0d308
        else
          x               = 1.0D0/(bf(jdble+1-j) - &
     &                        ef(jdble+1-j)*as(jdble+2-j))
        end if

        as(jdble+1-j)   = af(jdble+1-j)*x
        ds(jdble+1-j)   = (df(jdble+1-j) - ef(jdble+1-j) &
     &                        *ds(jdble+2-j))*x
  47  continue

      xk(1)    = ds(1)

      do 50 j       = 2, jdble
            xk(j) = ds(j) - as(j)*xk(j-1)
  50  continue

!  ***************************************************************
!     calculate layer coefficients, net flux and mean intensity
!  ***************************************************************
      
      do 60 j = 1, nlayer

        sol_fluxdn(j) = 0.0
        sol_fluxup(j) = 0.0
!        direct_nd(j) = 0.0

 60   continue

      do 62 j= 1,nlayer

        if (j .eq. 1) then
          sol_fluxup(j) = xk(1)
          sol_fluxdn(j) = direct(1)
        else if (j .eq. nlayer) then
          if (rsfx .gt. 0.0) then
            sol_fluxup(j) = xk(2*j - 2)
            sol_fluxdn(j) = xk(2*j - 2) / DBLE(rsfx)
          else
            sol_fluxdn(j) = xk(2*j - 2) + direct(j)
            sol_fluxup(j) = xk(2*j - 2) * DBLE(rsfx)
          end if
        else
          sol_fluxup(j) = xk(2*j - 2)
          sol_fluxdn(j) = xk(2*j - 1) + direct(j)
        endif

   62 continue


 400  format (255f8.1)
 401  format (/, ' fnet for ', i5, 'wavelengths. ')
 402  format (' layer  ', i5, ' of ', i5)

 410  format(i5,17e20.5e3)

      return
      end


!========================================================================

      subroutine get_ee(gami, ak, taul, cm, cpb, xi, &
     &          ee13p, ee13m, ee24p, ee24m)

!========================================================================

! Input
! gami    Gamma defined by Eq. (22) in Toon et al.
! ak      lambda defined by Eq. (21) in Toon et al.
! taul    Optical thickness of the layer
! xi      xi = 0 at the top of the layer
!         xi = 1 at the bottom of the layer
! cm      Source function (pi * f0 = 1) defined by eq 24 in
!         Toon et al. at the top of the layer
! cpb     Source function (pi * f0 = 1) defined by eq 23 in
!         Toon et al. at the bottom of the layer
!
! Output
! ee13p
! ee13m
! ee24p
! ee24m

      implicit none

      real taul, xi
      real*8 ak, gami
      real*8 l1, l2, l3, l4
      real*8 denom
      real*8 e1wm, e2wp, e3wm, e4wp
      real*8 ee13p, ee13m, ee24p, ee24m
      real*8 cm, cpb

! JLD Fixes for mixed mode arithmetic follow
      denom = 1.0D0 - dexp(-2.0D0 * ak * DBLE(taul)) * gami**2
      l1 = gami*dexp(-2.0D0*ak*DBLE(taul)+DBLE(xi)*ak*DBLE(taul))
      l2 = gami * dexp(-ak * DBLE(taul) - DBLE(xi) * ak * DBLE(taul))
      l3 = -dexp(-DBLE(xi) * ak * DBLE(taul))
      l4 = -dexp(-ak * DBLE(taul) + DBLE(xi) * ak * DBLE(taul))

      l1 = l1 / denom
      l2 = l2 / denom
      l3 = l3 / denom
      l4 = l4 / denom

      e1wm = l1 * cm
      e2wp = l2 * cpb
      e3wm = l3 * cm
      e4wp = l4 * cpb

      ee13m = e1wm + e3wm * gami
      ee24m = e4wp + e2wp * gami
      ee13p = e1wm * gami + e3wm
      ee24p = e4wp * gami + e2wp

      return
      end




  
!========================================================================

      subroutine twostr  &
     & (nlayer,irflag,taul,w0,g0,rsfx,b1,b2,el1,el2,em1,em2,af,bf,ef,ak,&
     &  u1i,u1s,gami,ee1)

!========================================================================

!
!    ******************************************************************
!    *  purpose             :  defines matrix properties and sets up  *
!    *                         matrix coefficients that do not depend *
!    *                         on zenith angle or temperature.        *
!    *  subroutines called  :  none                                   *
!    *  input               :  w0, g0                                 *
!    *  output              :  b1, b2, el1, el2, em1, em2, af, bf, ef *
!    * ****************************************************************

! define the dimensions used by the radiation model but might be
! specified by an external model
!
! ivert  = maximum number of layers;
! ilayer = maximum number of layer boundaries
! idbl   = twice the maximum number of layer boundaries

!     USE FUINPUT ,only: nvx    !Ed4
      USE FF_INPUT ,only: maxlay !Ed5

!  double precision
      implicit real*8 (a-h, o-z) 
      implicit integer (i-n) !by SHam

      integer ivert, ilayer, idbl, irad
      parameter (ivert=maxlay) !Ed5: nvx -> maxlay
      parameter (irad=20)
      parameter (ilayer=ivert+1, idbl=2*ilayer)

       real taul(*), w0(*), g0(*)
       real rsfx
       dimension gami(ilayer), ak(ilayer)
       dimension b1(ilayer), b2(ilayer)
       dimension ee1(ilayer)
       dimension el1(ilayer), el2(ilayer), em1(ilayer), em2(ilayer)
       dimension af(idbl), bf(idbl), ef(idbl)
       integer   irflag
! JLD Fix to make u1i real*4
       real*8 u1i

! JLD Fixes for mixed mode arithmetic follow
       if(irflag.eq.0) then
!         u1i = sqrt(3.0)
           u1i = 2.0
       else
           u1i = 2.0
       endif

       pi = 4.0D0*datan(1.0D0)
       tpi = 2.0D0 * pi
       jdble = 2 * nlayer
       jn = jdble - 1
       u1s  =  tpi/DBLE(u1i)


!      here we define layer properties following general scheme
!      of meador and weavor. then we set up layer properties
!      needed for matrix.

       do 14 j           = 1,nlayer

!      these are for twostream and hemispheric means
! These b1 and b2 are gamma1 and 2 defined in Table 1 in Toon at al. (1989)
!
       if(irflag.eq.0) then

! Eddington
         b1(j)    =  DBLE(0.25*(7. - w0(j)*(4. + 3.*g0(j))))
         b2(j)    =  DBLE(-0.25*(1. - w0(j)*(4.-3.*g0(j))))
       else
! Quadrature
         b1(j)    =  DBLE(0.5*u1i*(2. - w0(j)*(1. + g0(j))))
         b2(j)    =  DBLE(0.5*u1i*w0(j)*(1. - g0(j)))
       endif


! equation 21 of Toon et al. (1989)

         ak(j)    =  dsqrt(dabs(b1(j)**2 - b2(j)**2))

! equation 22 of Toon et al. (1989)

         gami(j)  =  b2(j)/(b1(j) + ak(j))
         x1         =  ak(j)*DBLE(taul(j))

         if(x1.gt.1000.0D0)    x1=1000.0D0

         ee1(j)   =  dexp(-x1)

         if( x1.gt. 1000.0D0) ee1(j)= 0.0D0

! equation 44 of Toon et al., (1989)

         el1(j)   =  1.0D0 + gami(j) *ee1(j)
         em1(j)   =  1.0D0 - gami(j) * ee1(j)
         el2(j)   =  gami(j) + ee1(j)
         em2(j)   =  gami(j) - ee1(j)

   14  continue
!
!     we seek to solve ax(l-1)+bx(l)+ex(l+1) = d.
!     l=2n for even l, l=n+1 for odd l. the mean intensity (tmi/4pi)
!     and the net flux (fnet) are related to x's as noted in add.
!     first we set up the coefficients that are independent of solar
!     angle or temparature: a(i),b(i),e(i). d(i) is defined in add.
!
      j                   =  0
      do 18 jd               =  2,jn,2
        j               =  j + 1

!     here are the even matrix elements eq. 42 of Toon et al.

        af(jd)   = em1(j+1)*el1(j)-em2(j+1)*el2(j)
        bf(jd)   = em1(j+1)* em1(j)-em2(j+1)*em2(j)
        ef(jd)   = el1(j+1)*em2(j+1) - el2(j+1)*em1(j+1)

!     here are the odd matrix elements except for the top.
!     eq. 41 in Toon et al.

        af(jd+1) =  em1(j)*el2(j)-el1(j)*em2(j)
        bf(jd+1) =  el1(j+1)*el1(j) - el2(j+1)*el2(j)
        ef(jd+1) =  el2(j)*em2(j+1)-el1(j)*em1(j+1)

   18  continue
!
!     here are the top and bottom boundary conditions as well as the
!     beginning of the tridiagonal solution definitions. I assume
!     no diffuse radiation is incident at upper boundary.
!

      jdble = 2 * nlayer

      af(1)     = 0.0
      bf(1) = el1(1)
      ef(1) = -em1(1)
      af(jdble) = el1(nlayer)-rsfx*el2(nlayer)
      bf(jdble) = em1(nlayer)-rsfx*em2(nlayer)
      ef(jdble) = 0.0


      return
      end

!========================================================================

      subroutine add &
     &  (nlayer,taul,w0,g0,rsfx,opd,opdnd,ak,b1,b2,b3,em1,em2, &
     &   el1,el2,af,bf,ef,u0,slope,ptempg,ptemp,u1i,u1s, &
     &   sol_fluxup,sol_fluxdn,direct_nd, &
     &   irflag,ck1,ck2)

!========================================================================

!     ***************************************************************
!     *  purpose             :  defines source terms, form matrix   *
!     *                         for multiple layers and solve tri-  *
!     *                         diagnol equations to obtain mean    *
!     *                         intensity and net flux.             *
!     *  subroutines called  :  none                                *
!     *  input               :  nlayer,taul,w0,g0,rsfx,opd,ak,b1,b2
!     *                         b3,em1,em2,el1,el2,af,bf,ef         *
!     *  output              :  fnet,sol_fluxup,sol_fluxdn          *
!     * *************************************************************

! define the dimensions used by the radiation model but might be
! specified by an external model

! ivert  = maximum number of layers;
! ilayer = maximum number of layer boundaries
! idbl   = twice the maximum number of layer boundaries

!     USE FUINPUT ,only: nvx    !Ed4
      USE FF_INPUT ,only: maxlay !Ed5

!  double precision
      implicit real*8 (a-h, o-z) 
      implicit integer (i-n) !by SHam


      integer ivert, ilayer, idbl
      parameter (ivert=maxlay) !Ed5 nvx -> maxlay
      parameter (ilayer=ivert+1, idbl=2*ilayer)


       real taul(*), w0(*), g0(*)
       real opd(ilayer), opdnd(ilayer)
       real rsfx, u0
       real*8 ptempg
       real*8 u1i,u1s
       dimension ak(ilayer)
       dimension b1(ilayer), b2(ilayer), b3(ilayer)
       dimension el3(ilayer), ee3(ilayer)
       dimension fnet(ilayer), sol_fluxup(ilayer), sol_fluxdn(ilayer)
       dimension direct(ilayer), diffuse(ilayer), tmi(ilayer)
       dimension direct_nd(ilayer)
       dimension cpb(ilayer), cp(ilayer), cmb(ilayer), cm(ilayer)
       dimension slope(ilayer), ptemp(ilayer)
       dimension em1(ilayer), em2(ilayer)
       dimension el1(ilayer), el2(ilayer)
       dimension as(idbl),af(idbl), bf(idbl), df(idbl), ds(idbl)
       dimension ef(idbl), xk(idbl)
       dimension ck1(ilayer), ck2(ilayer)
! JLD Fix for single prec constant stored to double prec var
!       data epsilon / 1.0e-15 /
       data epsilon / 1.0D-15 /
       data pi      / 3.14159265 /
    
! JLD fixes for mixed mode arithmetic follow
       jdble = nlayer * 2
       jn = jdble - 1
       sol = 1.0D0
       sq3 = 3.0D0**(1.0D0/2.0D0)

!  flag for solar(isl) and IR(irs)
!       isl = 1
!       irs = 0

!     this subroutine forms the matrix for the multiple layers and
!     uses a tridiagonal routine to find radiation in the entire
!     atmosphere.
!
!     ******************************
!     *   calculations for solar   *
!     ******************************
      if(irflag .eq. 0)  then
! JLD Fix for mixed mode arithmetic
!        du0                =  1./u0
        du0                =  1.0D0/DBLE(u0)

        do 10 j            =  1,nlayer

          if(j.ne.1) then

            j1=j-1

          else

            j1=j

          endif

!          b3(j)     =  0.5*(1.-sq3*g0(j)*u0)
!          b4          =  1. - b3(j)

! Eddington
          b3(j)    =  DBLE(0.25*(2.-3.*g0(j)*u0))
          b4       =  1.0D0 - b3(j)

          x2          =  DBLE(taul(j))*du0

          if(x2.gt.1000.0D0)  x2 = 1000.0D0

          ee3(j)    =  dexp(-x2)
          x3          =  DBLE(opd(j))*du0

          if(x3.gt.1000.0D0)  x3 = 1000.0D0

          el3(j)    =  dexp(-x3)*sol

          if(el3(j).ge.1000.0D0)  el3(j)=0.0

          direct(j) = DBLE(u0)*el3(j)
          c1          =  b1(j) - du0
! JLD Fix for c1 == 0.0 to avoid divide by zero
          if(c1 == 0.0D0) then
          c1 = epsilon
          print*, ' FP:', db_fp, ':SR add, c1 replaced w/epsilon'
           end if

          c2          =  ak(j)*ak(j) - du0*du0
! JLD Fix for mixed mode reference to intrinsic fcn abs
!          if(abs(c2).le.epsilon)   c2=epsilon
          if(dabs(c2).le.epsilon)   c2=epsilon


! equation 23 in Toon et al. (1989)

          cp1         =  DBLE(w0(j))*(b3(j)*c1+b4*b2(j))/c2
          cpb(j)    =  cp1 * el3(j)

          if(j.ne.1) then
            x4 = el3(j1)
          else
            x4 = sol
          endif

          cp(j)     =  cp1 * x4

! equation 24 in Toon et al. (1989)

          cm1         =  ( cp1*b2(j) + DBLE(w0(j))*b4 )/c1
          cmb(j)    =  cm1 * el3(j)
          cm(j)     =  cm1 * x4

 10     continue

!       calculate sfcs, the source at the bottom.

        sfcs         =  direct(nlayer) * DBLE(rsfx)
!
       end if
!
!     ******************************
!     * calculations for infrared. *
!     ******************************

      if(irflag .eq. 1)  then
        emis = 1.0D0 - DBLE(rsfx)

        do 30 j           =   1,nlayer

          if(j.eq.1) then
            kindex = 1
          else
            kindex = j-1
          endif

          b3(j)     = 1.0D0/(b1(j)+b2(j))
          cp(j)     = (ptemp(kindex)+slope(j)*b3(j))*u1s
          cpb(j)    = cp(j) + slope(j)*DBLE(taul(j))*u1s
          cm(j)     = (ptemp(kindex)-slope(j)*b3(j))*u1s
          cmb(j)    = cm(j) + slope(j)*DBLE(taul(j))*u1s
          el3(j)    = 0.0
          direct(j) = 0.0
          ee3(j)    = 0.0

 30     continue

        sfcs          = emis*ptempg*pi

      end if

      j                =  0

      do 42 jd         =  2,jn,2
        j             =  j + 1

!           here are the even matrix elements
        df(jd) = (cp(j+1) - cpb(j))*em1(j+1) - &
     & (cm(j+1) - cmb(j))*em2(j+1)

!           here are the odd matrix elements except for the top.

        df(jd+1) =  el2(j) * (cp(j+1)-cpb(j)) + &
     &                    el1(j) * (cmb(j) - cm(j+1))
 42   continue



!     here are the top and bottom boundary conditions as well as the
!     beginning of the tridiagonal solution definitions. i assume no
!     diffuse radiation is incident at the top.
!
      df(1)     = -cm(1)
      df(jdble) = sfcs+DBLE(rsfx)*cmb(nlayer)-cpb(nlayer)
      ds(jdble) = df(jdble)/bf(jdble)
      as(jdble) = af(jdble)/bf(jdble)
!
!     ********************************************
!     *     we solve the tridiagonal equations   *
!     ********************************************
!
! This block is following eq. 45, 46, and 47 in Toon et al. (1998)

      do 47 j           = 2, jdble
        x               = 1./(bf(jdble+1-j) - &
     &                        ef(jdble+1-j)*as(jdble+2-j))
        as(jdble+1-j)   = af(jdble+1-j)*x 
        ds(jdble+1-j)   = (df(jdble+1-j) - ef(jdble+1-j) &
     &                        *ds(jdble+2-j))*x
  47  continue

      xk(1)    = ds(1)

      do 50 j       = 2, jdble
            xk(j) = ds(j) - as(j)*xk(j-1)
  50  continue

!  ***************************************************************
!     calculate layer coefficients, net flux and mean intensity
!  ***************************************************************
      
      do 60 j = 1, nlayer

        sol_fluxdn(j) = 0.0
        sol_fluxup(j) = 0.0
        direct_nd(j) = 0.0

 60   continue

      do 62 j= 1,nlayer

! Yl; l = odd => Yl = Y1n,   l = even => Yl = Y2n

        ck1(j)   = xk(2*j-1)
        ck2(j)   = xk(2*j)

! equation 48 of Toon et al. (1989)

        fnet(j)  = ck1(j)  *( el1(j) -el2(j))   + &
     &                 ck2(j) *( em1(j)-em2(j) ) + cpb(j) - &
     &                 cmb(j) - direct(j)

! diffuse component of solar radiation

        diffuse(j) = ck1(j)*el2(j) + ck2(j)*em2(j) &
     &                                     + cmb(j)
!
        tmi(j)     =  el3(j) + u1i * ( ck1(j)  * &
     &                   (el1(j) + el2(j))   + &
     &                    ck2(j) * ( em1(j)+em2(j) ) +&
     &                    cpb(j) + cmb(j) )

        sol_fluxup(j) = sol_fluxup(j) + ck1(j)*el1(j) &
     &                + ck2(j)*em1(j) + cpb(j) 
        sol_fluxdn(j) = sol_fluxdn(j) + ck1(j)*el2(j) &
     &                + ck2(j)*em2(j)+cmb(j)+direct(j)

        direct_nd(j) = DBLE(u0) * dexp(-DBLE(opdnd(j))*du0)

   62 continue


 400  format (255f8.1)
 401  format (/, ' fnet for ', i5, 'wavelengths. ')
 402  format (' layer  ', i5, ' of ', i5)
      return
      end


!========================================================================

      subroutine twostream_ref_trans &
     &       (omega0, g, tauc, mu0, ref, trans, trans_dir, &
     &        ref_diff, trans_diff)

!========================================================================
      implicit real*8 (a-h, o-z)  !by SHam
      implicit integer (i-n) !by SHam

      real*8 ref, trans, trans_dir, ref_diff, trans_diff
      real*8 mu1,l1,lm1,k1, omega1
      !real*8 forward1, forwardz !Ed5: fw1->forward1, fz->forwardz to not to mix with variables earlier.
      real f0, g, tauc, omega0, mu0
    
      data epsilon / 1.0e-15 /

      pi = 4.0 * atan(1.0)
      f0 = 1.0
      sq3 = sqrt(3.0)
      mu1 = sqrt(1.0/3.0)

      if (omega0 .lt. 1.0 .and. omega0 .gt. 0.0) then
! The notation of omega1 depends on the auther.
! Liou uses the follouing notation.
        omega1 = 3.0d0 * g * omega0
        taun = tauc

        k1 = (1.0d0/mu1) * sqrt((1.0-omega0)*(1.0d0-omega1*(mu1**2)))
        w1plus = forward1(mu1,omega0,omega1,k1) ! Ed5 fw1->foward1
        w1mins = forward1(-mu1,omega0,omega1,k1) ! Ed5 fw1->foward1
        zplus = forwardz(mu1,omega0,omega1,k1,mu0,f0) !Ed5: fz->fowardz
        zmins = forwardz(-mu1,omega0,omega1,k1,mu0,f0)!Ed5: fz->forwardz
        aplus = w1mins+w1plus*exp(-k1*taun)
        amins = w1mins-w1plus*exp(-k1*taun)
        cplus = -(zmins+zplus*exp(-taun/mu0))
        cmins = -(zmins-zplus*exp(-taun/mu0))
        l1 = 0.5d0*((cplus/aplus)+(cmins/amins))
        lm1 = 0.5d0*((cplus/aplus)-(cmins/amins))*exp(-k1*taun)

! for reflectivity, set tau = 0.0
        tau = 0.0d0

        ref = 2.0d0*pi*mu1*(l1*w1plus*exp(-k1*tau) &
     &      +lm1*w1mins*exp(k1*tau)+zplus*exp(-tau/mu0))

        ref = ref / (pi*mu0*f0) 

        if (ref .lt. epsilon) then
          ref = epsilon
        end if

! for transmissivity, set tau = tauc
        tau = tauc

! When tauc is very large, it cause the problem at exp(k1*tauc)
        if (k1 * tau .gt. 500.0d0) then
          tau = 500.0d0 / k1
        end if

        trans = -2.0d0*pi*mu1*(l1*w1mins*exp(-k1*tau) &
     &        +lm1*w1plus*exp(k1*tau)+zmins*exp(-tau/mu0)) &
     &        -pi*mu0*f0*exp(-tau/mu0)

        trans = -trans / (pi*mu0*f0)

        trans_dir = exp(-tauc/mu0)

        if (trans .lt. epsilon) then
          trans_dir = epsilon
          trans     = epsilon
        end if

! for diffuse illumination
        gamma1 = sq3 * (2.0d0 - omega0 * (1.0d0 + g)) / 2.0d0
        gamma2 = sq3 * omega0 * (1.0d0 - g) / 2.0d0
        gamma3 = (1.0d0 - sq3 * g * mu0) / 2.0d0
        gamma4 = 1.0d0 - gamma3

        ref_diff = gamma2 * (1.0d0 - exp(-2.0d0 * k1 * taun)) &
     &           / (k1 + gamma1 + (k1 - gamma1)  &
     &           * exp(-2.0d0 * k1 * taun))

        trans_diff = 2.0d0 * k1 * exp(-k1 * taun) &
     &           / (k1 + gamma1 + (k1 - gamma1)  &
     &           * exp(-2.0d0 * k1 * taun))

      else
        gamma1 = sq3 * (2.0d0 - omega0 * (1.0d0 + g)) / 2.0d0
        gamma2 = sq3 * omega0 * (1.0d0 - g) / 2.0d0
        gamma3 = (1.0d0 - sq3 * g * mu0) / 2.0d0
        gamma4 = 1.0d0 - gamma3

        ref = gamma1 * tauc + (gamma3 - gamma1 * mu0)  &
     &      * (1.0d0 - exp(-tauc/mu0))
        ref = ref / (1.0d0 + gamma1 * tauc)
        trans = 1.0d0 - ref

        ref_dif = gamma1 * tauc / (1.0d0 + gamma1 * tauc)
        trans_dif = 1.0d0 - ref_dif
      end if
        
      return
      end


!========================================================================

real*8  function forward1(x,omega0,omega1,k1) ! Ed5 fw1->foward1

!========================================================================
     implicit none
      
      real*8 x, k1, omega1
      real   omega0
      real epsilon !added by SHam 
      data epsilon / 1.0e-15 /

      if (abs(1.0d0+x*k1) .lt. epsilon) then
       !! Ed5 forward1->foward1
        forward1 = (1.0d0/epsilon)*(omega0-omega1*(1.0d0-omega0) &
     &       *(x/k1))
      else
        forward1 = (1.0d0/(1.0d0+x*k1))*(omega0-omega1*(1.0d0-omega0) &
     &       *(x/k1))
      end if
      
      end function forward1
     

!========================================================================

real*8 function forwardz(x,omega0,omega1,k1,mu0,f0) !Ed5: fz->forawrdz

!========================================================================
     implicit none

      real*8 x, k1, omega1
      real   omega0, f0, mu0

      real epsilon !added by SHam
      data epsilon / 1.0e-15 /

      if (abs(1.0d0-(k1**2)*(mu0**2)) .lt. epsilon) then
       !Ed5: fz->forwardz
        forwardz = (mu0*f0/4.0d0)*(((x-mu0)*(omega0-omega1*(1.0d0-omega0) &
     &      *x*mu0))/((x**2)*epsilon))
      else
        forwardz = (mu0*f0/4.0)*(((x-mu0)*(omega0-omega1*(1.0d0-omega0) &
     &      *x*mu0))/((x**2)*(1.0d0-(k1**2)*(mu0**2))))
      end if
      end function forwardz

!===========================================================================
real*8 function p_mle_seiji2(avgtau,avg_ltau)
implicit none

real,intent(IN):: avgtau,avg_ltau !added by SHam (12/18/2025)
real:: D,rnu

D = log(avgtau) - avg_ltau

if ( D == 0.0) then
  D = 1.0E-06
endif
if( D <= 0.5772) then
rnu = (0.5000876 + 0.1648852 * D - 0.0544274 * D**2) / D
elseif ( D > 0.5772 .and. d <=17) then
rnu = (8.898919 + 9.059950 * D + 0.9775373 * D** 2) / (17.79728 * D + 11.968477 * D**2 + D**3)
else
rnu= -9999.
endif
p_mle_seiji2 =rnu

end function p_mle_seiji2

!===========================================================================
subroutine gwtsa_correction(icldcnd)
! "taucorrection" is the d(lntau) needed to correct the cloud optical depth
! for GWTSA algorithm based on biases computed using independent realizations
! of a gamma distribution of tau using the homogeneous solver for various
! Mean Tau, Nu, # of Cloud layers , Cos Sol 
! Corrections are largest for many layer clouds at low NU for mean tau in range 20:80.

USE FU_NU_TAU_NCL
implicit none
!integer  icldcnd,ncl,ibx
 integer  icldcnd,ncl      !ibx removed by SHam (12/19/2025)
real tau_vis_use,sfcalb_aprox
integer j

!--  ???????????????
!????????????????????????????????
!SH Note (12/19/2025)
! This subroutine still assumes fixed bands.
! w seems to be based on sfcdn weighting to get bb alb from spec albedo
! This needs update using spdn
!????????????????????????????????

!Ed4 approx
!real w_aprox(15)
!data w_aprox /0.000 , 0.000  ,0.000  ,0.000  ,0.002 ,0.027 , 0.099 , 0.114 , 0.169  ,0.145 &
!            ,0.377 ,0.055 , 0.012 ,0.000 , 0.000 /

real w_aprox(1:nswbands)
integer ipw,isfc,imu

!---we select the SWDN weigting factor in a crude way for now.

ipw = minloc(abs(spec_data%PW(1:spec_data%nPW)-2.5),dim=1)!['0.5','2.0','4.0']
isfc=1 !ocean !['Ocn','Lnd','Snw']
imu = minloc(abs(spec_data%MU(1:spec_data%nMu)-u0),dim=1)!['0.2','0.6','1.0']

!print*,'PW ',spec_data%PW(1:spec_data%nPW),'selected',spec_data%PW(ipw),'target2.5'
!print*,'mu0',spec_data%MU(1:spec_data%nMu),'selected',spec_data%MU(imu),'arget',u0

w_aprox(1:nswbands)=spec_data%SWDN(1:nswbands,ipw,isfc,imu)
!print*,'w_aprox',w_aprox(1:nswbands)




!--  ???????????????


do  j = 1,fi%fc(icldcnd)%novl
!----
!sfcalb_aprox = sum( w_aprox(1:15)* fi%sfcalb ( 1:15 , 1 , icldcnd) )
 sfcalb_aprox = sum( w_aprox(1:nswbands)* fi%sfcalb ( 1:nswbands , 1 , icldcnd) )

!print*,'spec alb',fi%sfcalb ( 1:nswbands , 1 , icldcnd)
!print*,'sfcalb_aprox',sfcalb_aprox
!pause

tau_vis_use =  fi%fc(icldcnd)%tau_vis(j)
if ( fi%fc(icldcnd)%sc(j)%mn_lin_tau >0 ) tau_vis_use = fi%fc(icldcnd)%sc(j)%mn_lin_tau

 ncl =  1+( fi%fc(icldcnd)%icld_bot(j) - fi%fc(icldcnd)%icld_top(j) )

taucorrection(icldcnd,j) = 0.0
if ( shapefactor(icldcnd,j) > 0 .and. shapefactor(icldcnd,j) < 100. ) &
taucorrection(icldcnd,j) = taucorrect(tau_vis_use,ncl,shapefactor(icldcnd,j),u0,sfcalb_aprox )

! print'(a8,2i5,6f9.3)','TAUCORR',icldcnd,j,taucorrection(icldcnd,j), &
!  tau_vis_use,real(ncl),shapefactor(icldcnd,j),fi%u0,sfcalb_aprox
! print'(a8,2i5,6f9.3)','TAUCORR',icldcnd,j,taucorrection(icldcnd,j), &
!  tau_vis_use,real(ncl),shapefactor(icldcnd,j),fi%u0,sfcalb_aprox
!pause
enddo 

end subroutine gwtsa_correction
END MODULE FF_SW_LW_SOLVER
