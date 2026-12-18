MODULE ED5_ENTROPY_HELPER
  IMPLICIT NONE
  PRIVATE
  PUBLIC :: calc_ed5_syni_entropy

CONTAINS

  SUBROUTINE calc_ed5_syni_entropy(nlev, tlev, tskin, sw_dn, sw_up, lw_dn, lw_up, &
                                   toa_lwe_out, atm_lwe_out, sfc_lwe_out, &
                                   sfc_lwe_up, sfc_lwe_dn, atm_lwe_gen, sfc_lwe_gen, &
                                   toa_swe_inc, atm_swe_inc, sfc_swe_inc, &
                                   atm_swe_gen, sfc_swe_gen, undef_val)
    INTEGER, INTENT(IN)  :: nlev
    REAL,    INTENT(IN)  :: tlev(nlev)
    REAL,    INTENT(IN)  :: tskin
    REAL,    INTENT(IN)  :: sw_dn(nlev), sw_up(nlev)
    REAL,    INTENT(IN)  :: lw_dn(nlev), lw_up(nlev)
    REAL,    INTENT(IN)  :: undef_val

    REAL,    INTENT(OUT) :: toa_lwe_out, atm_lwe_out, sfc_lwe_out
    REAL,    INTENT(OUT) :: sfc_lwe_up, sfc_lwe_dn, atm_lwe_gen, sfc_lwe_gen
    REAL,    INTENT(OUT) :: toa_swe_inc, atm_swe_inc, sfc_swe_inc
    REAL,    INTENT(OUT) :: atm_swe_gen, sfc_swe_gen

    REAL, PARAMETER :: Tsun = 5860.0

    INTEGER :: nlay, k
    REAL, ALLOCATABLE :: tbar(:), swnet(:), lwnet(:), ss(:), sss(:), ll(:)

    ! Default unmapped/internal-solver-dependent fields cleanly
    toa_lwe_out = undef_val
    atm_lwe_out = undef_val
    sfc_lwe_out = undef_val
    sfc_lwe_up  = undef_val
    sfc_lwe_dn  = undef_val
    atm_lwe_gen = undef_val
    sfc_lwe_gen = undef_val

    toa_swe_inc = undef_val
    atm_swe_inc = undef_val
    sfc_swe_inc = undef_val
    atm_swe_gen = undef_val
    sfc_swe_gen = undef_val

    IF (nlev < 2) RETURN
    nlay = nlev - 1

    ALLOCATE(tbar(nlay + 1), swnet(nlay + 1), lwnet(nlay + 1), &
             ss(nlay + 1), sss(nlay + 1), ll(nlay + 1))

    ! Layer mean temperatures for 1..nlay and surface skin temperature at nlay+1
    DO k = 1, nlay
      tbar(k) = 0.5 * (tlev(k) + tlev(k + 1))
    END DO
    tbar(nlay + 1) = tskin

    ! Net flux divergence across each layer (1..nlay) and surface interface (nlay+1)
    DO k = 1, nlay
      swnet(k) = (sw_dn(k) - sw_up(k)) - (sw_dn(k + 1) - sw_up(k + 1))
      lwnet(k) = (lw_dn(k) - lw_up(k)) - (lw_dn(k + 1) - lw_up(k + 1))
    END DO
    swnet(nlay + 1) = sw_dn(nlev) - sw_up(nlev)
    lwnet(nlay + 1) = lw_dn(nlev) - lw_up(nlev)

    ! Flux/temperature entropy terms (scaled by 1000 as in ENTROPY_LW)
    DO k = 1, nlay + 1
      sss(k) = swnet(k) * (1.0 / Tsun) * 1000.0
      IF (tbar(k) > 0.0) THEN
        ss(k) = swnet(k) * (1.0 / tbar(k)) * 1000.0
        ll(k) = lwnet(k) * (1.0 / tbar(k)) * 1000.0
      ELSE
        ss(k) = 0.0
        ll(k) = 0.0
      END IF
    END DO

    ! Populate atmospheric/surface entropy exchange & generation slots
    atm_swe_inc = SUM(sss(1:nlay))
    sfc_swe_inc = sss(nlay + 1)
    atm_swe_gen = SUM(ss(1:nlay))
    sfc_swe_gen = ss(nlay + 1)

    atm_lwe_gen = SUM(ll(1:nlay))
    sfc_lwe_gen = ll(nlay + 1)

    DEALLOCATE(tbar, swnet, lwnet, ss, sss, ll)
  END SUBROUTINE calc_ed5_syni_entropy

END MODULE ED5_ENTROPY_HELPER