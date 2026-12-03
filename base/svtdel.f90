!=================================!
!   Stand visualization: SVTDEL   !
!=================================!
! BASE $Id$
! External compatibility wrappers for SVTDEL_MOD's SVTDEL (MOD13d). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine SVTDEL(INDEX,IVACT)
  use SVTDEL_MOD, only: SVTDEL_CHECKED => SVTDEL
  implicit none
  include 'PRGPRM.f90'
  include 'SVDATA.f90'
  include 'CONTRL.f90'
  include 'WORKCM.f90'
  integer :: INDEX(MAXTRE)
  integer :: IVACT
  call SVTDEL_CHECKED(INDEX,IVACT)
  return
end subroutine SVTDEL
