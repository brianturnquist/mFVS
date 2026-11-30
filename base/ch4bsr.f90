!================================!
!   Search four character keys   !
!================================!
! BASE $Id$
! External compatibility wrapper for CH4BSR_MOD's CH4BSR (MOD10b). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.
subroutine CH4BSR(N,A,IORD,F,IP)
  use CH4BSR_MOD, only: CH4BSR_CHECKED => CH4BSR
  implicit none
  integer :: N,IORD(*),IP
  character(len=4) :: A(*),F
  call CH4BSR_CHECKED(N,A,IORD,F,IP)
  return
end subroutine CH4BSR
