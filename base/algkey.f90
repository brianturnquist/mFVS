!===========================================!
!   Compile expression keyword references   !
!===========================================!
! BASE $Id$
! External compatibility wrapper for ALGKEY_MOD's ALGKEY (MOD11a). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.
subroutine ALGKEY(CTOK,LEN,NUM,IRC)
  use ALGKEY_MOD, only: ALGKEY_CHECKED => ALGKEY
  implicit none
  character(len=20) :: CTOK
  integer :: LEN,NUM,IRC
  call ALGKEY_CHECKED(CTOK,LEN,NUM,IRC)
  return
end subroutine ALGKEY
