!================================!
!   Sort indexed vector values   !
!================================!
! BASE $Id$
! External compatibility wrapper for RDPSRT_MOD's RDPSRT (MOD10b). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.
subroutine RDPSRT(N,A,INDEX,LSEQ)
  use RDPSRT_MOD, only: RDPSRT_CHECKED => RDPSRT
  implicit none
  integer :: N,INDEX(N)
  real    :: A(*)
  logical :: LSEQ
  call RDPSRT_CHECKED(N,A,INDEX,LSEQ)
  return
end subroutine RDPSRT
