!===========================!
!   dispatch : cutstk_ext   !
!===========================!
! DISPATCH $Id$
! External compatibility wrappers for CUTSTK_MOD's CUTSTK, AUTSTK, CLSSTK
! (MOD12 + SP10). They keep the legacy external symbol and argument types for
! callers outside the model and for callers not using the module. They are
! kept apart from the module so that no file uses a module it defines.
subroutine CUTSTK()
  use CUTSTK_MOD, only: CUTSTK_CHECKED => CUTSTK
  implicit none
  call CUTSTK_CHECKED()
  return
end subroutine CUTSTK

subroutine AUTSTK(FSTOCK)
  use CUTSTK_MOD, only: AUTSTK_CHECKED => AUTSTK
  implicit none
  real :: FSTOCK
  call AUTSTK_CHECKED(FSTOCK)
  return
end subroutine AUTSTK

subroutine CLSSTK(CSTOCK,JTYP,JSPCUT,DL,DU,HL,HU,JPNUM)
  use CUTSTK_MOD, only: CLSSTK_CHECKED => CLSSTK
  implicit none
  real :: CSTOCK
  integer :: JTYP
  integer :: JSPCUT
  real :: DL
  real :: DU
  real :: HL
  real :: HU
  integer :: JPNUM
  call CLSSTK_CHECKED(CSTOCK,JTYP,JSPCUT,DL,DU,HL,HU,JPNUM)
  return
end subroutine CLSSTK
