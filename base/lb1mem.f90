!=====================================!
!   Read the first label set member   !
!=====================================!
! BASE $Id$
! External compatibility wrapper for LB1MEM_MOD's LB1MEM (MOD10a). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.
subroutine LB1MEM(IP1,IP2,SETIN,LENONE,ONEMEM)
  use LB1MEM_MOD, only: LB1MEM_CHECKED => LB1MEM
  implicit none
  integer :: IP1,IP2,LENONE
  character(len=250) :: SETIN,ONEMEM
  call LB1MEM_CHECKED(IP1,IP2,SETIN,LENONE,ONEMEM)
  return
end subroutine LB1MEM
