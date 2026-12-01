!========================!
!   canada/on : rgntsw   !
!========================!
! CANADA-ON $Id$
! External compatibility wrapper for RGNTSW_MOD's RGNTSW (MOD12f). It keeps
! the legacy external symbol and argument types for any caller not using the
! module.
subroutine RGNTSW(LESTB,ITRNIN)
  use RGNTSW_MOD, only: RGNTSW_CHECKED => RGNTSW
  implicit none
  logical :: LESTB
  integer :: ITRNIN
  call RGNTSW_CHECKED(LESTB,ITRNIN)
  return
end subroutine RGNTSW
