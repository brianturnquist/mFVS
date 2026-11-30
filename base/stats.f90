!====================================!
!   Compute input stand statistics   !
!====================================!
! BASE $Id$
! External compatibility wrapper for STATS_MOD's STATS (MOD11c). It keeps the
! legacy external symbol and argument types for API clients and any caller not
! yet using the module.
subroutine STATS
  use STATS_MOD, only: STATS_CHECKED => STATS
  implicit none
  call STATS_CHECKED
  return
end subroutine STATS
