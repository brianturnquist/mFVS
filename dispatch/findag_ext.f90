!===========================!
!   dispatch : findag_ext   !
!===========================!
! DISPATCH $Id$
! External compatibility wrapper for FINDAG_MOD's FINDAG (MOD12 + SP10). It
! keeps the legacy external symbol and argument types for callers outside the
! model and for callers not using the module. It is kept apart from the module
! so that no file uses a module it defines.
subroutine FINDAG(I,ISPC,D1,D2,H,SITAGE,SITHT,AGMAX1,HTMAX1,HTMAX2,DEBUG)
  use FINDAG_MOD, only: FINDAG_CHECKED => FINDAG
  implicit none
  integer :: I
  integer :: ISPC
  real :: D1
  real :: D2
  real :: H
  real :: SITAGE
  real :: SITHT
  real :: AGMAX1
  real :: HTMAX1
  real :: HTMAX2
  logical :: DEBUG
  call FINDAG_CHECKED(I,ISPC,D1,D2,H,SITAGE,SITHT,AGMAX1,HTMAX1,HTMAX2,DEBUG)
  return
end subroutine FINDAG
