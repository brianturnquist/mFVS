!===========================!
!   dispatch : formcl_ext   !
!===========================!
! DISPATCH $Id$
! External compatibility wrapper for FORMCL_MOD's FORMCL (MOD12 + SP10). It
! keeps the legacy external symbol and argument types for callers outside the
! model and for callers not using the module. It is kept apart from the module
! so that no file uses a module it defines.
subroutine FORMCL(ISPC,IFOR,D,FC)
  use FORMCL_MOD, only: FORMCL_CHECKED => FORMCL
  implicit none
  integer :: ISPC
  integer :: IFOR
  real :: D
  real :: FC
  call FORMCL_CHECKED(ISPC,IFOR,D,FC)
  return
end subroutine FORMCL
