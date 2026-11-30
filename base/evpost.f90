!=================================!
!   Post event monitor messages   !
!=================================!
! BASE $Id$
! External compatibility wrapper for EVPOST_MOD's EVPOST (MOD11b). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.
subroutine EVPOST(JOSTND,IEN,IDTE,NGRPS,IALNK)
  use EVPOST_MOD, only: EVPOST_CHECKED => EVPOST
  implicit none
  integer :: JOSTND,IEN,IDTE,NGRPS,IALNK
  call EVPOST_CHECKED(JOSTND,IEN,IDTE,NGRPS,IALNK)
  return
end subroutine EVPOST
