!=================!
!   rd : rdinoc   !
!=================!
! RD $Id$
! External compatibility wrapper for RDINOC_MOD's RDINOC (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine RDINOC(LICALL)
  use RDINOC_MOD, only: RDINOC_CHECKED => RDINOC
  implicit none
  logical :: LICALL
  call RDINOC_CHECKED(LICALL)
  return
end subroutine RDINOC
