!====================================!
!   Set debugging for all routines   !
!====================================!
! BASE $Id$
! Checked home of DBALL (MOD13a). Internal callers import it from this module,
! so the compiler checks its arguments; base/dball.f90 keeps the legacy
! external procedure.
module DBALL_MOD
  implicit none
  private
  public :: DBALL

contains

  subroutine DBALL (ICYC)
    use DBINIT_MOD, only: DBINIT
    use DBADD_MOD, only: DBADD
    use DB_STACK_MOD, only: ALLSUB
    implicit none

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    integer :: ICYC,IRC

    if ((ICYC.lt.1).or.(ICYC.gt.MAXCYC)) then
       call DBINIT
       call DBADD (ALLSUB,6,0,IRC)
    else
       call DBADD (ALLSUB,6,ICYC,IRC)
    end if
    return
  end subroutine DBALL

end module DBALL_MOD
