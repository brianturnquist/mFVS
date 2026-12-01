!==========================!
!   fire/vbase : fmsngdk   !
!==========================!
! FIRE-VBASE $Id$
! External compatibility wrapper for FMSNGDK_MOD's FMSNGDK (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine FMSNGDK(VAR,KSP,D,DKTIME)
  use FMSNGDK_MOD, only: FMSNGDK_CHECKED => FMSNGDK
  implicit none
  character(len=2) :: VAR
  integer :: KSP
  real :: D
  real :: DKTIME
  call FMSNGDK_CHECKED(VAR,KSP,D,DKTIME)
  return
end subroutine FMSNGDK
