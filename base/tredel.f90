!=========================!
!   Delete tree records   !
!=========================!
! BASE $Id$
! External compatibility wrappers for TREDEL_MOD's TREDEL (MOD13e). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine TREDEL(IVACT,INDEX)
  use TREDEL_MOD, only: TREDEL_CHECKED => TREDEL
  implicit none
  include 'PRGPRM.f90'
  include 'ARRAYS.f90'
  include 'CONTRL.f90'
  include 'ESTREE.f90'
  integer :: IVACT
  integer :: INDEX(MAXTRE)
  call TREDEL_CHECKED(IVACT,INDEX)
  return
end subroutine TREDEL
