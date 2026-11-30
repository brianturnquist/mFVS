!=================================!
!   Find user defined variables   !
!=================================!
! BASE $Id$
! External compatibility wrapper for EVKEY_MOD's EVKEY (MOD11b). It keeps the
! legacy external symbol and argument types for API clients and any caller not
! yet using the module.
subroutine EVKEY(CTOK,NUM,IRC)
  use EVKEY_MOD, only: EVKEY_CHECKED => EVKEY
  implicit none
  character(len=8) :: CTOK
  integer :: NUM,IRC
  call EVKEY_CHECKED(CTOK,NUM,IRC)
  return
end subroutine EVKEY
