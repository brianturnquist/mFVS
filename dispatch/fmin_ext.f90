!=========================!
!   dispatch : fmin_ext   !
!=========================!
! DISPATCH $Id$
! External compatibility wrappers for FMIN_MOD's FMIN, FMKEY, FMKEYDMP,
! FMKEYRDR (SP11 + MOD14). They keep the legacy external symbol and argument
! types for callers outside the model and for callers not using the module.
! They are kept apart from the module so that no file uses a module it defines.
subroutine FMIN(ICALL,NSP,LKECHO)
  use FMIN_MOD, only: FMIN_CHECKED => FMIN
  implicit none
  include 'PRGPRM.f90'
  integer :: ICALL
  character(len=4) :: NSP(MAXSP,3)
  logical :: LKECHO
  call FMIN_CHECKED(ICALL,NSP,LKECHO)
  return
end subroutine FMIN

subroutine FMKEY(KEY,PASKEY)
  use FMIN_MOD, only: FMKEY_CHECKED => FMKEY
  implicit none
  integer :: KEY
  character(len=8) :: PASKEY
  call FMKEY_CHECKED(KEY,PASKEY)
  return
end subroutine FMKEY

subroutine FMKEYDMP(IOUT,IRECNT,KEYWRD,ARRAY,KARD,NVALS)
  use FMIN_MOD, only: FMKEYDMP_CHECKED => FMKEYDMP
  implicit none
  integer :: IOUT
  integer :: IRECNT
  character(len=8) :: KEYWRD
  real :: ARRAY(NVALS)
  character(len=10) :: KARD(*)
  integer :: NVALS
  call FMKEYDMP_CHECKED(IOUT,IRECNT,KEYWRD,ARRAY,KARD,NVALS)
  return
end subroutine FMKEYDMP

subroutine FMKEYRDR(INUNIT,IOUT,LDEBUG,KEYWRD,LNOTBK,ARRAY,IRECNT,KODE,KARD,LFLAG,NVALS)
  use FMIN_MOD, only: FMKEYRDR_CHECKED => FMKEYRDR
  implicit none
  integer :: INUNIT
  integer :: IOUT
  logical :: LDEBUG
  character(len=8) :: KEYWRD
  logical :: LNOTBK(NVALS)
  real :: ARRAY(NVALS)
  integer :: IRECNT
  integer :: KODE
  character(len=10) :: KARD(NVALS)
  logical :: LFLAG
  integer :: NVALS
  call FMKEYRDR_CHECKED(INUNIT,IOUT,LDEBUG,KEYWRD,LNOTBK,ARRAY,IRECNT,KODE,KARD,LFLAG,NVALS)
  return
end subroutine FMKEYRDR
