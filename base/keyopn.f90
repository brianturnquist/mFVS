!===================================!
!   Process file opening keywords   !
!===================================!
! BASE $Id$
! External compatibility wrapper for KEYOPN_MOD's KEYOPN (MOD11c). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.
subroutine KEYOPN(IREAD,RECORD,JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
  use KEYOPN_MOD, only: KEYOPN_CHECKED => KEYOPN
  implicit none
  integer :: IREAD,JOSTND,IRECNT
  character(len=*) :: RECORD
  character(len=8) :: KEYWRD
  real    :: ARRAY(12)
  character(len=10) :: KARD(12)
  call KEYOPN_CHECKED(IREAD,RECORD,JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
  return
end subroutine KEYOPN
