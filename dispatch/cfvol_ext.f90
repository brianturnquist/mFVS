!==========================!
!   dispatch : cfvol_ext   !
!==========================!
! DISPATCH $Id$
! External compatibility wrapper for CFVOL_MOD's CFVOL (MOD12 + SP10). It
! keeps the legacy external symbol and argument types for callers outside the
! model and for callers not using the module. It is kept apart from the module
! so that no file uses a module it defines.
subroutine CFVOL(ISPC,D,H,D2H,VN,VM,VMAX,TKILL,LCONE,BARK,ITHT,CTKFLG)
  use CFVOL_MOD, only: CFVOL_CHECKED => CFVOL
  implicit none
  integer :: ISPC
  real :: D
  real :: H
  real :: D2H
  real :: VN
  real :: VM
  real :: VMAX
  logical :: TKILL
  logical :: LCONE
  real :: BARK
  integer :: ITHT
  logical :: CTKFLG
  call CFVOL_CHECKED(ISPC,D,H,D2H,VN,VM,VMAX,TKILL,LCONE,BARK,ITHT,CTKFLG)
  return
end subroutine CFVOL
