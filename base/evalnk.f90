!==================================!
!   Find linked event activities   !
!==================================!
! BASE $Id$
! External compatibility wrapper for EVALNK_MOD's EVALNK (MOD11b). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.
subroutine EVALNK(JOSTND,IEN,IALNK)
  use EVALNK_MOD, only: EVALNK_CHECKED => EVALNK
  implicit none
  integer :: JOSTND,IEN,IALNK
  call EVALNK_CHECKED(JOSTND,IEN,IALNK)
  return
end subroutine EVALNK
