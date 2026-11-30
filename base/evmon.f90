!==================================!
!   Evaluate and schedule events   !
!==================================!
! BASE $Id$
! External compatibility wrapper for EVMON_MOD's EVMON (MOD11b). It keeps the
! legacy external symbol and argument types for API clients and any caller not
! yet using the module.
subroutine EVMON(IPH,IPPCL)
  use EVMON_MOD, only: EVMON_CHECKED => EVMON
  implicit none
  integer :: IPH,IPPCL
  call EVMON_CHECKED(IPH,IPPCL)
  return
end subroutine EVMON
