!===========================!
!   dispatch : habtyp_ext   !
!===========================!
! DISPATCH $Id$
! External compatibility wrapper for HABTYP_MOD's HABTYP (MOD12 + SP10). It
! keeps the legacy external symbol and argument types for callers outside the
! model and for callers not using the module. It is kept apart from the module
! so that no file uses a module it defines.
subroutine HABTYP(KARD2,ARRAY2)
  use HABTYP_MOD, only: HABTYP_CHECKED => HABTYP
  implicit none
  character(len=*) :: KARD2
  real :: ARRAY2
  call HABTYP_CHECKED(KARD2,ARRAY2)
  return
end subroutine HABTYP
