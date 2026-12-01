!========================!
!   fire/base : fmtret   !
!========================!
! FIRE-BASE $Id$
! External compatibility wrappers for FMTRET_MOD's FMTRET and FMFMOV (SP11 +
! MOD14). They keep the legacy external symbol and argument types for any
! caller not using the module.
subroutine FMTRET(IYR)
  use FMTRET_MOD, only: FMTRET_CHECKED => FMTRET
  implicit none
  integer :: IYR
  call FMTRET_CHECKED(IYR)
  return
end subroutine FMTRET

subroutine FMFMOV(IYR)
  use FMTRET_MOD, only: FMFMOV_CHECKED => FMFMOV
  implicit none
  integer :: IYR
  call FMFMOV_CHECKED(IYR)
  return
end subroutine FMFMOV
