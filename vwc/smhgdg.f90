!==================!
!   vwc : smhgdg   !
!==================!
! VWC $Id$
! External compatibility wrapper for SMHGDG_MOD's SMHGDG (MOD12f). It keeps
! the legacy external symbol and argument types for any caller not using the
! module.
subroutine SMHGDG(IT,ISPC,H,D,HG5,DG5,JCYC,JSTND2,DEBUG,MODE)
  use SMHGDG_MOD, only: SMHGDG_CHECKED => SMHGDG
  implicit none
  integer :: IT
  integer :: ISPC
  real :: H
  real :: D
  real :: HG5
  real :: DG5
  integer :: JCYC
  integer :: JSTND2
  logical :: DEBUG
  integer :: MODE
  call SMHGDG_CHECKED(IT,ISPC,H,D,HG5,DG5,JCYC,JSTND2,DEBUG,MODE)
  return
end subroutine SMHGDG
