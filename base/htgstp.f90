!=================================!
!   Process height growth steps   !
!=================================!
! BASE $Id$
! External compatibility wrappers for HTGSTP_MOD's HTGSTP (MOD13e). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine HTGSTP()
  use HTGSTP_MOD, only: HTGSTP_CHECKED => HTGSTP
  implicit none
  call HTGSTP_CHECKED()
  return
end subroutine HTGSTP
