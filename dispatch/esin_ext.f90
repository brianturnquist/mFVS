!=========================!
!   dispatch : esin_ext   !
!=========================!
! DISPATCH $Id$
! External compatibility wrappers for ESIN_MOD's ESIN, ESNOAU, ESKEY (SP09 +
! MOD14). They keep the legacy external symbol and argument types for callers
! outside the model and for callers not using the module. They are kept apart
! from the module so that no file uses a module it defines.
subroutine ESIN(PASKEY,ARRAY,LNOTBK,KARD,LKECHO)
  use ESIN_MOD, only: ESIN_CHECKED => ESIN
  implicit none
  character(len=8) :: PASKEY
  real :: ARRAY(12)
  logical :: LNOTBK(12)
  character(len=10) :: KARD(12)
  logical :: LKECHO
  call ESIN_CHECKED(PASKEY,ARRAY,LNOTBK,KARD,LKECHO)
  return
end subroutine ESIN

subroutine ESNOAU(PASKEY,LKECHO)
  use ESIN_MOD, only: ESNOAU_CHECKED => ESNOAU
  implicit none
  character(len=8) :: PASKEY
  logical :: LKECHO
  call ESNOAU_CHECKED(PASKEY,LKECHO)
  return
end subroutine ESNOAU

subroutine ESKEY(KEY,PASKEY)
  use ESIN_MOD, only: ESKEY_CHECKED => ESKEY
  implicit none
  integer :: KEY
  character(len=8) :: PASKEY
  call ESKEY_CHECKED(KEY,PASKEY)
  return
end subroutine ESKEY
