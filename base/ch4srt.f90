!==============================!
!   Sort four character keys   !
!==============================!
! BASE $Id$
! External compatibility wrapper for CH4SRT_MOD's CH4SRT (MOD10b). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.
subroutine CH4SRT(N,A,INDEX,LSEQ)
  use CH4SRT_MOD, only: CH4SRT_CHECKED => CH4SRT
  implicit none
  integer :: N,INDEX(N)
  character(len=4) :: A(*)
  logical :: LSEQ
  call CH4SRT_CHECKED(N,A,INDEX,LSEQ)
  return
end subroutine CH4SRT
