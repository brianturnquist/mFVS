!=================!
!   rd : rdarea   !
!=================!
! RD $Id$
! External compatibility wrapper for RDAREA_MOD's RDAREA (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine RDAREA()
  use RDAREA_MOD, only: RDAREA_CHECKED => RDAREA
  implicit none
  call RDAREA_CHECKED()
  return
end subroutine RDAREA
