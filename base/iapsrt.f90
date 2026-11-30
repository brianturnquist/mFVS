!=============================================!
!   Sort integer indices in ascending order   !
!=============================================!
! BASE $Id$
! External compatibility wrapper for IAPSRT_MOD's IAPSRT (MOD10b). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.
subroutine IAPSRT(N,A,INDEX,LSEQ)
  use IAPSRT_MOD, only: IAPSRT_CHECKED => IAPSRT
  implicit none
  integer :: N,A(*),INDEX(*)
  logical :: LSEQ
  call IAPSRT_CHECKED(N,A,INDEX,LSEQ)
  return
end subroutine IAPSRT
