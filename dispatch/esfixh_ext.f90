!===========================!
!   dispatch : esfixh_ext   !
!===========================!
! DISPATCH $Id$
! External compatibility wrapper for ESFIXH_MOD's ESFIXH (SP09 + MOD14). It
! keeps the legacy external symbol and argument types for callers outside the
! model and for callers not using the module. It is kept apart from the module
! so that no file uses a module it defines.
subroutine ESFIXH(I,PN,HHT)
  use ESFIXH_MOD, only: ESFIXH_CHECKED => ESFIXH
  implicit none
  integer :: I
  real :: PN
  real :: HHT
  call ESFIXH_CHECKED(I,PN,HHT)
  return
end subroutine ESFIXH
