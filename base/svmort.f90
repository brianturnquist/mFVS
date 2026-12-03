!=================================!
!   Stand visualization: SVMORT   !
!=================================!
! BASE $Id$
! External compatibility wrappers for SVMORT_MOD's SVMORT (MOD13d). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine SVMORT(ICALLER,CUMMORT,ICURYEAR)
  use SVMORT_MOD, only: SVMORT_CHECKED => SVMORT
  implicit none
  integer :: ICALLER
  real :: CUMMORT(*)
  integer :: ICURYEAR
  call SVMORT_CHECKED(ICALLER,CUMMORT,ICURYEAR)
  return
end subroutine SVMORT
