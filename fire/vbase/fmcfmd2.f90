!==========================!
!   fire/vbase : fmcfmd2   !
!==========================!
! FIRE-VBASE $Id$
! External compatibility wrappers for FMCFMD2_MOD's FMCFMD2 and FMCFMD3 (SP11 +
! MOD14). They keep the legacy external symbol and argument types for any
! caller not using the module.
subroutine FMCFMD2(IYR,FMD)
  use FMCFMD2_MOD, only: FMCFMD2_CHECKED => FMCFMD2
  implicit none
  integer :: IYR
  integer :: FMD
  call FMCFMD2_CHECKED(IYR,FMD)
  return
end subroutine FMCFMD2

subroutine FMCFMD3(IYR,FMD)
  use FMCFMD2_MOD, only: FMCFMD3_CHECKED => FMCFMD3
  implicit none
  integer :: IYR
  integer :: FMD
  call FMCFMD3_CHECKED(IYR,FMD)
  return
end subroutine FMCFMD3
