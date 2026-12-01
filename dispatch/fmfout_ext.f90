!===========================!
!   dispatch : fmfout_ext   !
!===========================!
! DISPATCH $Id$
! External compatibility wrappers for FMFOUT_MOD's FMFOUT (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for callers outside the
! model and for callers not using the module. It is kept apart from the module
! so that no file uses a module it defines.
subroutine FMFOUT(IYR,FLAME,FMD,IFIRE,CFTMP)
  use FMFOUT_MOD, only: FMFOUT_CHECKED => FMFOUT
  implicit none
  integer :: IYR
  real :: FLAME
  integer :: FMD
  integer :: IFIRE
  character(len=*) :: CFTMP
  call FMFOUT_CHECKED(IYR,FLAME,FMD,IFIRE,CFTMP)
  return
end subroutine FMFOUT
