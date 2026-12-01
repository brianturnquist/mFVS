!================!
!   nc : htgr5   !
!================!
! NC $Id$
! External compatibility wrapper for HTGR5_MOD's HTGR5 (MOD12f). It keeps the
! legacy external symbol and argument types for any caller not using the
! module.
subroutine HTGR5(ISP,SSITE,BAA,YHTG,RELHT,CR,H,DEBUG)
  use HTGR5_MOD, only: HTGR5_CHECKED => HTGR5
  implicit none
  integer :: ISP
  real :: SSITE
  real :: BAA
  real :: YHTG
  real :: RELHT
  real :: CR
  real :: H
  logical :: DEBUG
  call HTGR5_CHECKED(ISP,SSITE,BAA,YHTG,RELHT,CR,H,DEBUG)
  return
end subroutine HTGR5
