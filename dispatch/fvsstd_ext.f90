!===========================!
!   dispatch : fvsstd_ext   !
!===========================!
! DISPATCH $Id$
! External compatibility wrapper for FVSSTD_MOD's FVSSTD (MOD12 + SP10). It
! keeps the legacy external symbol and argument types for callers outside the
! model and for callers not using the module. It is kept apart from the module
! so that no file uses a module it defines.
subroutine FVSSTD(IWHO)
  use FVSSTD_MOD, only: FVSSTD_CHECKED => FVSSTD
  implicit none
  integer :: IWHO
  call FVSSTD_CHECKED(IWHO)
  return
end subroutine FVSSTD
