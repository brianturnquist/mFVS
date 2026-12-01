!========================!
!   canada/on : rgnthw   !
!========================!
! CANADA-ON $Id$
! External compatibility wrapper for RGNTHW_MOD's RGNTHW (MOD12f). It keeps
! the legacy external symbol and argument types for any caller not using the
! module.
subroutine RGNTHW(LESTB,ITRNIN)
  use RGNTHW_MOD, only: RGNTHW_CHECKED => RGNTHW
  implicit none
  logical :: LESTB
  integer :: ITRNIN
  call RGNTHW_CHECKED(LESTB,ITRNIN)
  return
end subroutine RGNTHW
