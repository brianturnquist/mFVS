!================================================!
!   Compute species and tree class composition   !
!================================================!
! BASE $Id$
! External compatibility wrappers for COMP_MOD's COMP (MOD13e). It keeps the
! legacy external symbol and argument types for API clients and any caller not
! yet using the module.

subroutine COMP(CMP,ICMP,ATTR)
  use COMP_MOD, only: COMP_CHECKED => COMP
  implicit none
  include 'PRGPRM.f90'
  include 'CONTRL.f90'
  include 'PLOT.f90'
  real :: CMP(4)
  character(len=3) :: ICMP(4)
  real :: ATTR(MAXSP,3)
  call COMP_CHECKED(CMP,ICMP,ATTR)
  return
end subroutine COMP
