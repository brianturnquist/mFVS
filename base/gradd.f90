!===========================================!
!   Update tree descriptions after growth   !
!===========================================!
! BASE $Id$
! External compatibility wrappers for GRADD_MOD's GRADD (MOD13f). It keeps the
! legacy external symbol and argument types for API clients and any caller not
! yet using the module.

subroutine GRADD(DEBUG,IPMODI,LTMGO,LMPBGO,LDFBGO,LBWEGO,LCVATV)
  use GRADD_MOD, only: GRADD_CHECKED => GRADD
  implicit none
  logical :: DEBUG
  integer :: IPMODI
  logical :: LTMGO
  logical :: LMPBGO
  logical :: LDFBGO
  logical :: LBWEGO
  logical :: LCVATV
  call GRADD_CHECKED(DEBUG,IPMODI,LTMGO,LMPBGO,LDFBGO,LBWEGO,LCVATV)
  return
end subroutine GRADD
