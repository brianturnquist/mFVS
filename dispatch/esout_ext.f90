!==========================!
!   dispatch : esout_ext   !
!==========================!
! DISPATCH $Id$
! External compatibility wrapper for ESOUT_MOD's ESOUT (SP09 + MOD14). It keeps
! the legacy external symbol and argument types for callers outside the model
! and for callers not using the module. It is kept apart from the module so
! that no file uses a module it defines.
subroutine ESOUT(LFG)
  use ESOUT_MOD, only: ESOUT_CHECKED => ESOUT
  implicit none
  logical :: LFG
  call ESOUT_CHECKED(LFG)
  return
end subroutine ESOUT
