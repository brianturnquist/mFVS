!======================================!
!   Look up Scribner scaling factors   !
!======================================!
! BASE $Id$
! External compatibility wrappers for SCALEF_MOD's SCALEF (MOD13e). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine SCALEF(SMD,XLOG,FACTOR,JOSTND)
  use SCALEF_MOD, only: SCALEF_CHECKED => SCALEF
  implicit none
  real :: SMD
  real :: XLOG
  real :: FACTOR
  integer :: JOSTND
  call SCALEF_CHECKED(SMD,XLOG,FACTOR,JOSTND)
  return
end subroutine SCALEF
