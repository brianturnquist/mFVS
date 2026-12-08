!========================!
!   volume : fvsoldsec   !
!========================!
! VOLUME $Id$
! Checked home of FVSOLDSEC (MOD12f). Internal callers import it from this
! module, so the compiler checks their arguments; volume/fvsoldsec_ext.f90 keeps
! the legacy external procedure.
module FVSOLDSEC_MOD
  implicit none
  private
  public :: FVSOLDSEC

contains

  subroutine FVSOLDSEC(ISPC,VN,D,H)
    implicit none
    ! Variables
    integer :: ISPC
    real    :: H,D,VN
    integer :: IDANUW

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    IDANUW = ISPC

    ! ENTRY SECGRO COMPUTES VOLUMES FOR SECOND GROWTH TREES
    ! (D GE 4 AND H GE 18) UP TO (D LE 9 AND H LT 40)

    VN = -5.577 + 1.9067 * ALOG(D) + 0.9416 * ALOG(H)
    if (VN .le.0.0) go to 120
    VN = EXP(VN)
    go to 130
    120 continue
    VN = 0.0
    130 continue
    return
  end subroutine FVSOLDSEC

end module FVSOLDSEC_MOD
