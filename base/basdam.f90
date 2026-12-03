!==========================================!
!   Process basal area and defect damage   !
!==========================================!
! BASE $Id$
! External compatibility wrappers for BASDAM_MOD's BASDAM (MOD13c). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine BASDAM(ITREE,ICODES)
  use BASDAM_MOD, only: BASDAM_CHECKED => BASDAM
  implicit none
  integer :: ITREE
  integer :: ICODES(6)
  call BASDAM_CHECKED(ITREE,ICODES)
  return
end subroutine BASDAM
