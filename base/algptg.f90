!====================================!
!   Compile point group references   !
!====================================!
! BASE $Id$
! External compatibility wrapper for ALGPTG_MOD's ALGPTG (MOD11a). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.
subroutine ALGPTG(CTOK,LEN,NUM,IRC)
  use ALGPTG_MOD, only: ALGPTG_CHECKED => ALGPTG
  implicit none
  character(len=20) :: CTOK
  integer :: LEN,NUM,IRC
  call ALGPTG_CHECKED(CTOK,LEN,NUM,IRC)
  return
end subroutine ALGPTG
