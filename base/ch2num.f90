!===============================!
!   Format two digit integers   !
!===============================!
! BASE $Id$
! External compatibility wrapper for CH2NUM_MOD's CH2NUM (MOD10a). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.
subroutine CH2NUM(C2,ICYC)
  use CH2NUM_MOD, only: CH2NUM_CHECKED => CH2NUM
  implicit none
  character(len=2) :: C2
  integer :: ICYC
  call CH2NUM_CHECKED(C2,ICYC)
  return
end subroutine CH2NUM
