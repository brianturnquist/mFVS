!================================!
!   Stand visualization: SVNTR   !
!================================!
! BASE $Id$
! External compatibility wrappers for SVNTR_MOD's SVNTR (MOD13d). It keeps the
! legacy external symbol and argument types for API clients and any caller not
! yet using the module.

subroutine SVNTR(XP,NP)
  use SVNTR_MOD, only: SVNTR_CHECKED => SVNTR
  implicit none
  real :: XP
  integer :: NP
  call SVNTR_CHECKED(XP,NP)
  return
end subroutine SVNTR
