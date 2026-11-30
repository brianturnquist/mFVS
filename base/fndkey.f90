!==============================!
!   Find keywords in a table   !
!==============================!
! BASE $Id$
! External compatibility wrapper for FNDKEY_MOD's FNDKEY (MOD10a). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.
subroutine FNDKEY(NUMBER,KEYWRD,TABLE,ISIZE,KODE,DEBUG,IOUT)
  use FNDKEY_MOD, only: FNDKEY_CHECKED => FNDKEY
  implicit none
  integer :: NUMBER,ISIZE,KODE,IOUT
  character(len=8) :: KEYWRD,TABLE(ISIZE)
  logical :: DEBUG
  call FNDKEY_CHECKED(NUMBER,KEYWRD,TABLE,ISIZE,KODE,DEBUG,IOUT)
  return
end subroutine FNDKEY
