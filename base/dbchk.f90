!==============================!
!   Check debugging requests   !
!==============================!
! BASE $Id$
! Checked home of DBCHK (MOD13a). Internal callers import it from this module,
! so the compiler checks its arguments; base/dbchk.f90 keeps the legacy
! external procedure.
module DBCHK_MOD
  implicit none
  private
  public :: DBCHK

contains

  subroutine DBCHK (LDEBG,SUBIN,NC,ICYC)
    use DBSCAN_MOD, only: DBSCAN
    use DB_STACK_MOD, only: ALLSUB, ITOP
    implicit none

    !     CALLED TO FIND OUT IF 'SUBIN' IS BEING DEBUGED DURING CYCLE
    !     'ICYC'.  LDEBG IS RETURNED TRUE IF YES, FALSE OTHERWISE.  NC
    !     IS THE NUMBER OF CHARACTER IN STRING SUBIN.

    ! Common blocks

    ! Variables
    character(len=*) :: SUBIN
    integer :: ICYC,NC
    logical :: LDEBG

    LDEBG = .false.
    if (ITOP.gt.0) then
       call DBSCAN (LDEBG,ALLSUB,6,0)
       if (.not.LDEBG) call DBSCAN (LDEBG,ALLSUB,6,ICYC)
       if (.not.LDEBG) call DBSCAN (LDEBG,SUBIN,NC,ICYC)
    end if
    return
  end subroutine DBCHK

end module DBCHK_MOD
