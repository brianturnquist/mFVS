!===================================!
!   Initialize debugging controls   !
!===================================!
! BASE $Id$
! Checked home of DBINIT (MOD13a). Internal callers import it from this module,
! so the compiler checks its arguments; base/dbinit.f90 keeps the legacy
! external procedure.
module DBINIT_MOD
  implicit none
  private
  public :: DBINIT

contains

  subroutine DBINIT
    use DB_STACK_MOD, only: ALLSUB, ITOP, MAXLEN, MAXTOP
    implicit none

    ! Common blocks

    ALLSUB = '$**SUB'
    MAXTOP = 255
    ITOP = 0
    MAXLEN = 20
    return
  end subroutine DBINIT

end module DBINIT_MOD
