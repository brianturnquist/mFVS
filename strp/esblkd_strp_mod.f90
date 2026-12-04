!===================!
!   strp : esblkd   !
!===================!
! STRP $Id$
! Checked home of ESBLKD_STRP (SP09 + MOD14). Internal callers import it from
! this module, so the compiler checks their arguments; strp/esblkd_strp.f90 keeps
! the legacy external procedure.
module ESBLKD_STRP_MOD
  implicit none
  private
  public :: ESBLKD_STRP

contains

  subroutine ESBLKD_STRP
    use ESRANN_MOD, only: ESS0, ESSS
    !  FORMERLY BLOCK DATA ESBLKD (SP07): ITS DATA STATEMENTS ARE NOW
    !  ASSIGNMENTS, RUN ONCE PER PROCESS BY THE VARIANT'S BLKINIT.
    use ESHAP_MOD, only: JOREGT
    implicit none

    ! Common blocks
    include 'PRGPRM.f90'

    JOREGT = 17
    ESS0 = 55329D0
    ESSS = 55329.0
  end subroutine ESBLKD_STRP

end module ESBLKD_STRP_MOD
