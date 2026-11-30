!=====================================!
!   Sort scheduled activity indices   !
!=====================================!
! BASE $Id$
! External compatibility wrapper for OPSORT_MOD's OPSORT (MOD10b). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.
subroutine OPSORT(N,A,A2,INDEX,LSEQ)
  use OPSORT_MOD, only: OPSORT_CHECKED => OPSORT
  implicit none
  integer :: N,A(*),A2(*),INDEX(*)
  logical :: LSEQ
  call OPSORT_CHECKED(N,A,A2,INDEX,LSEQ)
  return
end subroutine OPSORT
