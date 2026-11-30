!=======================================!
!   Search scheduled activity indices   !
!=======================================!
! BASE $Id$
! External compatibility wrapper for OPBISR_MOD's OPBISR (MOD10b). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.
subroutine OPBISR(N,IA,IF,IP)
  use OPBISR_MOD, only: OPBISR_CHECKED => OPBISR
  implicit none
  integer :: N,IA(*),IF,IP
  call OPBISR_CHECKED(N,IA,IF,IP)
  return
end subroutine OPBISR
