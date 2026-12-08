!================================!
!   Set simulator return codes   !
!================================!
! BASE $Id$
! Checked home of RCDSET (MOD13a). Internal callers import it from this module,
! so the compiler checks its arguments; base/rcdset.f90 keeps the legacy
! external procedure.
module RCDSET_MOD
  implicit none
  private
  public :: RCDSET

contains

  subroutine RCDSET (IC,LRETRN)
    use CMDLINE_MOD, only: fvsSetRtnCode
    use CONTRL_MOD, only: ICCODE
    implicit none

    !     SETS THE RETURN CODE FOR THE PROGNOSIS MODEL.

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    integer :: IC
    logical :: LRETRN

    if (IC.gt.ICCODE) ICCODE = IC
    if (.not.LRETRN) call fvsSetRtnCode (1)
    return
  end subroutine RCDSET

end module RCDSET_MOD
