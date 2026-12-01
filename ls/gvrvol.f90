!=================!
!   ls : gvrvol   !
!=================!
! LS $Id$
! External compatibility wrapper for GVRVOL_MOD's GVRVOL (MOD12f). It keeps
! the legacy external symbol and argument types for any caller not using the
! module.
subroutine GVRVOL(VN,VM,BBFV,ISPC,D,H,TKILL,BARK,ITRNC,VMAX,CTKFLG,BTKFLG,IT)
  use GVRVOL_MOD, only: GVRVOL_CHECKED => GVRVOL
  implicit none
  real :: VN
  real :: VM
  real :: BBFV
  integer :: ISPC
  real :: D
  real :: H
  logical :: TKILL
  real :: BARK
  integer :: ITRNC
  real :: VMAX
  logical :: CTKFLG
  logical :: BTKFLG
  integer :: IT
  call GVRVOL_CHECKED(VN,VM,BBFV,ISPC,D,H,TKILL,BARK,ITRNC,VMAX,CTKFLG,BTKFLG,IT)
  return
end subroutine GVRVOL
