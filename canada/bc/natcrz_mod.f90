!========================!
!   canada/bc : natcrz   !
!========================!
! CANADA-BC $Id$
! Checked home of NATCRZ (MOD12f). Internal callers import it from this
! module, so the compiler checks their arguments; canada/bc/natcrz.f90 keeps
! the legacy external procedure.
module NATCRZ_MOD
  implicit none
  private
  public :: NATCRZ

contains

  subroutine NATCRZ (IWHO)
    implicit none

    !     CREATE A FILE FOR PROCESSING THROUGH THE NATIONAL CRUISE SYSTEM
    !     VOLUME ROUTINE

    !     IWHO=1 IF CALLED FROM MAIN, IWHO=2 IF CALLED FROM CUTS
    !     **THIS VERSION IS A STUB: NATCRZ NOTE USED IN BC**

    ! Variables
    integer :: IWHO
    return
  end subroutine NATCRZ

end module NATCRZ_MOD
