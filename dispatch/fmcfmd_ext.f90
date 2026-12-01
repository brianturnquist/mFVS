!===========================!
!   dispatch : fmcfmd_ext   !
!===========================!
! DISPATCH $Id$
! External compatibility wrappers for FMCFMD_MOD's FMCFMD (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for callers outside the
! model and for callers not using the module. It is kept apart from the module
! so that no file uses a module it defines.
subroutine FMCFMD(IYR,FMD)
  use FMCFMD_MOD, only: FMCFMD_CHECKED => FMCFMD
  implicit none
  integer :: IYR
  integer :: FMD
  call FMCFMD_CHECKED(IYR,FMD)
  return
end subroutine FMCFMD
