!=================!
!   so : avht40   !
!=================!
! SO $Id$
! External compatibility wrapper for AVHT40_MOD's AVHT40 (MOD12f). It keeps
! the legacy external symbol and argument types for any caller not using the
! module.
subroutine AVHT40()
  use AVHT40_MOD, only: AVHT40_CHECKED => AVHT40
  implicit none
  call AVHT40_CHECKED()
  return
end subroutine AVHT40
