!================================!
!   Compile species references   !
!================================!
! BASE $Id$
! External compatibility wrapper for ALGSPP_MOD's ALGSPP (MOD11a). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.
subroutine ALGSPP(CTOK,LEN,NUM,IRC)
  use ALGSPP_MOD, only: ALGSPP_CHECKED => ALGSPP
  implicit none
  character(len=20) :: CTOK
  integer :: LEN,NUM,IRC
  call ALGSPP_CHECKED(CTOK,LEN,NUM,IRC)
  return
end subroutine ALGSPP
