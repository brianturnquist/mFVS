!==========================!
!   dispatch : bfvol_ext   !
!==========================!
! DISPATCH $Id$
! External compatibility wrapper for BFVOL_MOD's BFVOL (MOD12 + SP10). It
! keeps the legacy external symbol and argument types for callers outside the
! model and for callers not using the module. It is kept apart from the module
! so that no file uses a module it defines.
subroutine BFVOL(ISPC,D,H,D2H,BBFV,TKILL,LCONE,BARK,VMAX,ITHT,BTKFLG)
  use BFVOL_MOD, only: BFVOL_CHECKED => BFVOL
  implicit none
  integer :: ISPC
  real :: D
  real :: H
  real :: D2H
  real :: BBFV
  logical :: TKILL
  logical :: LCONE
  real :: BARK
  real :: VMAX
  integer :: ITHT
  logical :: BTKFLG
  call BFVOL_CHECKED(ISPC,D,H,D2H,BBFV,TKILL,LCONE,BARK,VMAX,ITHT,BTKFLG)
  return
end subroutine BFVOL
