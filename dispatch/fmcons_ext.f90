!===========================!
!   dispatch : fmcons_ext   !
!===========================!
! DISPATCH $Id$
! External compatibility wrappers for FMCONS_MOD's FMCONS (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for callers outside the
! model and for callers not using the module. It is kept apart from the module
! so that no file uses a module it defines.
subroutine FMCONS(FMOIS,BTYPE,PLAREA,IYR,ICALL,PSMOKE,PSBURN)
  use FMCONS_MOD, only: FMCONS_CHECKED => FMCONS
  implicit none
  integer :: FMOIS
  integer :: BTYPE
  real :: PLAREA
  integer :: IYR
  integer :: ICALL
  real :: PSMOKE
  real :: PSBURN
  call FMCONS_CHECKED(FMOIS,BTYPE,PLAREA,IYR,ICALL,PSMOKE,PSBURN)
  return
end subroutine FMCONS
