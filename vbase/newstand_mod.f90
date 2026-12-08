!=====================================================!
!   vbase : clear what one stand would leave the next !
!=====================================================!
! These values are set only for some stands or trees, so a new stand must not
! start with those of the stand before. Resumed stands do not come here.
module NEWSTAND_MOD
  implicit none
  private
  public :: NEWSTAND

contains

  subroutine NEWSTAND
    use ARRAYS_MOD, only: HTG, LBIRTH
    use CRCOEF_MOD, only: CRNMLT, DLOW, DHI, ICFLG
    use CROWN_FAMILY_MOD, only: CRMULT, CRDLOW, CRDHI, ICRFLG
    use OUTCOM_MOD, only: OACC, OMORT
    use WORKCM_MOD, only: WORK1
    implicit none

    ! CRNMULT settings, with their load-time values. AK has its own.
    CRNMLT = 1.0
    DLOW = 0.0
    DHI = 999.0
    ICFLG = 0
    CRMULT = 1.0
    CRDLOW = 0.0
    CRDHI = 99.0
    ICRFLG = 0

    ! Accretion and mortality by diameter, which DBHDIST can read in the first cycle
    OACC = 0.0
    OMORT = 0.0

    ! Whether a tree's age was input
    LBIRTH = .false.

    ! The tree list takes the growth of dead inventory trees from these.
    HTG = 0.0
    WORK1 = 0.0
  end subroutine NEWSTAND

end module NEWSTAND_MOD
