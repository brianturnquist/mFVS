!==========================!
!   dispatch : smdgf_ext   !
!==========================!
! DISPATCH $Id$
! External compatibility wrapper for SMDGF_MOD's SMDGF (MOD12 + SP10). It
! keeps the legacy external symbol and argument types for callers outside the
! model and for callers not using the module. It is kept apart from the module
! so that no file uses a module it defines.
subroutine SMDGF(ISPC,H,CR,RD,SDIAM)
  use SMDGF_MOD, only: SMDGF_CHECKED => SMDGF
  implicit none
  integer :: ISPC
  real :: H
  real :: CR
  real :: RD
  real :: SDIAM
  call SMDGF_CHECKED(ISPC,H,CR,RD,SDIAM)
  return
end subroutine SMDGF
