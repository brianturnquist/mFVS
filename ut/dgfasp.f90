!=================!
!   ut : dgfasp   !
!=================!
! UT $Id$
! External compatibility wrapper for DGFASP_MOD's DGFASP (MOD12f). It keeps
! the legacy external symbol and argument types for any caller not using the
! module.
subroutine DGFASP(D,ASPDG,CR,BARK,SI,DEBUG)
  use DGFASP_MOD, only: DGFASP_CHECKED => DGFASP
  implicit none
  real :: D
  real :: ASPDG
  real :: CR
  real :: BARK
  real :: SI
  logical :: DEBUG
  call DGFASP_CHECKED(D,ASPDG,CR,BARK,SI,DEBUG)
  return
end subroutine DGFASP
