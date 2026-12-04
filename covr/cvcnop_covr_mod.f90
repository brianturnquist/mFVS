!===================!
!   covr : cvcnop   !
!===================!
! COVR $Id$
! AK, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS
! implementation of CVCNOP (SP08 + MOD14), renamed CVCNOP_COVR. Each of these
! variants' BINDIMPL routine binds it to the dispatcher in
! dispatch/excov_mod.f90 when the program is loaded; callers use the
! dispatcher. The bodies are unchanged.
module CVCNOP_COVR_MOD
  implicit none
  private
  public :: CVCNOP_COVR

contains

  subroutine CVCNOP_COVR (LTHIN)
    use CVCW_MOD, only: CVCW
    use CVSHAP_MOD, only: CVSHAP
    use CVCBMS_MOD, only: CVCBMS
    use CVSUM_MOD, only: CVSUM
    use CVCLAS_MOD, only: CVCLAS
    use DBCHK_MOD, only: DBCHK
    use CVCOM_MOD, only: LBROW, LCNOP, LCOV, LTHIND
    implicit none

    !  **CVCNOP** CONTROLS THE CALLS TO THE CROWN WIDTH, CROWN SHAPE,
    !  CROWN FOLIAGE BIOMASS, SUMMARY, AND CLASSIFICATION SUBPROGRAMS.

    ! Common blocks
    include 'PRGPRM.f90'
    include 'ARRAYS.f90'
    include 'CONTRL.f90'

    ! Variables
    logical :: LTHIN,DEBUG

    !  CHECK FOR DEBUG.

    call DBCHK(DEBUG,'CVCNOP',6,ICYC)

    if (.not. LCOV) return

    if (LTHIN) LTHIND(ICYC) = .true.

    !  CALL **CVCW** TO COMPUTE CROWN WIDTH.

    if (DEBUG) write (JOSTND,9000) ICYC
    9000 format ('**CALLING CVCW, CYCLE =',I2)
    call CVCW (LTHIN)

    !  CALL **CVSHAP** TO COMPUTE CROWN SHAPE.

    if (.not.LCNOP) go to 10
    if (DEBUG) write (JOSTND,9001) ICYC
    9001 format ('**CALLING CVSHAP, CYCLE =',I2)
    call CVSHAP (LTHIN)

    !  CALL **CVCBMS** TO COMPUTE CROWN BIOMASS.

    if (DEBUG) write (JOSTND,9002) ICYC
    9002 format ('**CALLING CVCBMS, CYCLE =',I2)
    call CVCBMS (LTHIN)

    !  CALL **CVSUM** TO COMPUTE SUMS.

    10 continue
    if (DEBUG) write (JOSTND,9003) ICYC
    9003 format ('**CALLING CVSUM, CYCLE =',I2)
    call CVSUM (LTHIN)

    !  CALL **CVCLAS** TO COMPUTE THE 'STAND SUCCESSIONAL STAGE' CODE.

    if (.not.LBROW) return
    if (DEBUG) write (JOSTND,9004) ICYC
    9004 format ('**CALLING CVCLAS, CYCLE =',I2)
    call CVCLAS(LTHIN)
    return
  end subroutine CVCNOP_COVR

end module CVCNOP_COVR_MOD
