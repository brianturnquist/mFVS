!===========================!
!   Write keyword records   !
!===========================!
! BASE $Id$
! External compatibility wrapper for KEYDMP_MOD's KEYDMP (MOD11c). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.
subroutine KEYDMP(IOUT,IRECNT,KEYWRD,ARRAY,KARD)
  use KEYDMP_MOD, only: KEYDMP_CHECKED => KEYDMP
  implicit none
  integer :: IOUT,IRECNT
  character(len=8) :: KEYWRD
  real    :: ARRAY(12)
  character(len=10) :: KARD(12)
  call KEYDMP_CHECKED(IOUT,IRECNT,KEYWRD,ARRAY,KARD)
  return
end subroutine KEYDMP
