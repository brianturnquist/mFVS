!==========================!
!   fire/base : fmsvsync   !
!==========================!
! FIRE-BASE $Id$
! External compatibility wrapper for FMSVSYNC_MOD's FMSVSYNC (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine FMSVSYNC()
  use FMSVSYNC_MOD, only: FMSVSYNC_CHECKED => FMSVSYNC
  implicit none
  call FMSVSYNC_CHECKED()
  return
end subroutine FMSVSYNC
