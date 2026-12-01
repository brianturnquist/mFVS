!=========================!
!   dispatch : exrd_ext   !
!=========================!
! DISPATCH $Id$
! External compatibility wrappers for EXRD_MOD's RDATV, RDCMPR, RDDAM, RDESCP,
! RDESIN, RDESTB, RDIN, RDINIT, RDKEY, RDMN1, RDMN2, RDPPGT, RDPPPT, RDPR,
! RDPRIN, RDSTR, RDTDEL, RDTREG, RDTRES, RDTRIP, RDTRP (SP08 + MOD14). They
! keep the legacy external symbol and argument types for callers outside the
! model and for callers not using the module. They are kept apart from the
! module so that no file uses a module it defines.
subroutine RDATV(L,LTREE)
  use EXRD_MOD, only: RDATV_CHECKED => RDATV
  implicit none
  logical :: L
  logical :: LTREE
  call RDATV_CHECKED(L,LTREE)
  return
end subroutine RDATV

subroutine RDCMPR(NCLAS,PROB,IND,IND1)
  use EXRD_MOD, only: RDCMPR_CHECKED => RDCMPR
  implicit none
  include 'PRGPRM.f90'
  integer :: NCLAS
  real :: PROB(MAXTRE)
  integer :: IND(MAXTRE)
  integer :: IND1(MAXTRE)
  call RDCMPR_CHECKED(NCLAS,PROB,IND,IND1)
  return
end subroutine RDCMPR

subroutine RDDAM(II,ICODES)
  use EXRD_MOD, only: RDDAM_CHECKED => RDDAM
  implicit none
  integer :: II
  integer :: ICODES(6)
  call RDDAM_CHECKED(II,ICODES)
  return
end subroutine RDDAM

subroutine RDESCP(LMAXTR,MXRR)
  use EXRD_MOD, only: RDESCP_CHECKED => RDESCP
  implicit none
  integer :: LMAXTR
  integer :: MXRR
  call RDESCP_CHECKED(LMAXTR,MXRR)
  return
end subroutine RDESCP

subroutine RDESIN()
  use EXRD_MOD, only: RDESIN_CHECKED => RDESIN
  implicit none
  call RDESIN_CHECKED()
  return
end subroutine RDESIN

subroutine RDESTB(N,ANS)
  use EXRD_MOD, only: RDESTB_CHECKED => RDESTB
  implicit none
  integer :: N
  real :: ANS
  call RDESTB_CHECKED(N,ANS)
  return
end subroutine RDESTB

subroutine RDIN(PASKEY,ARRAY,LNOTBK,LKECHO)
  use EXRD_MOD, only: RDIN_CHECKED => RDIN
  implicit none
  character(len=8) :: PASKEY
  real :: ARRAY(12)
  logical :: LNOTBK(12)
  logical :: LKECHO
  call RDIN_CHECKED(PASKEY,ARRAY,LNOTBK,LKECHO)
  return
end subroutine RDIN

subroutine RDINIT()
  use EXRD_MOD, only: RDINIT_CHECKED => RDINIT
  implicit none
  call RDINIT_CHECKED()
  return
end subroutine RDINIT

subroutine RDKEY(KEY,PASKEY)
  use EXRD_MOD, only: RDKEY_CHECKED => RDKEY
  implicit none
  integer :: KEY
  character(len=8) :: PASKEY
  call RDKEY_CHECKED(KEY,PASKEY)
  return
end subroutine RDKEY

subroutine RDMN1(INUM)
  use EXRD_MOD, only: RDMN1_CHECKED => RDMN1
  implicit none
  integer :: INUM
  call RDMN1_CHECKED(INUM)
  return
end subroutine RDMN1

subroutine RDMN2(XFINT)
  use EXRD_MOD, only: RDMN2_CHECKED => RDMN2
  implicit none
  real :: XFINT
  call RDMN2_CHECKED(XFINT)
  return
end subroutine RDMN2

subroutine RDPPGT(WK3,IPNT,ILIMIT)
  use EXRD_MOD, only: RDPPGT_CHECKED => RDPPGT
  implicit none
  real :: WK3(*)
  integer :: IPNT
  integer :: ILIMIT
  call RDPPGT_CHECKED(WK3,IPNT,ILIMIT)
  return
end subroutine RDPPGT

subroutine RDPPPT(WK3,IPNT,ILIMIT)
  use EXRD_MOD, only: RDPPPT_CHECKED => RDPPPT
  implicit none
  real :: WK3(*)
  integer :: IPNT
  integer :: ILIMIT
  call RDPPPT_CHECKED(WK3,IPNT,ILIMIT)
  return
end subroutine RDPPPT

subroutine RDPR()
  use EXRD_MOD, only: RDPR_CHECKED => RDPR
  implicit none
  call RDPR_CHECKED()
  return
end subroutine RDPR

subroutine RDPRIN(IRRTR)
  use EXRD_MOD, only: RDPRIN_CHECKED => RDPRIN
  implicit none
  integer :: IRRTR
  call RDPRIN_CHECKED(IRRTR)
  return
end subroutine RDPRIN

subroutine RDSTR(IT,PREM,PREPRB)
  use EXRD_MOD, only: RDSTR_CHECKED => RDSTR
  implicit none
  integer :: IT
  real :: PREM
  real :: PREPRB
  call RDSTR_CHECKED(IT,PREM,PREPRB)
  return
end subroutine RDSTR

subroutine RDTDEL(IVAC,IREC)
  use EXRD_MOD, only: RDTDEL_CHECKED => RDTDEL
  implicit none
  integer :: IVAC
  integer :: IREC
  call RDTDEL_CHECKED(IVAC,IREC)
  return
end subroutine RDTDEL

subroutine RDTREG()
  use EXRD_MOD, only: RDTREG_CHECKED => RDTREG
  implicit none
  call RDTREG_CHECKED()
  return
end subroutine RDTREG

subroutine RDTRES(IRNTRE,IRTP1)
  use EXRD_MOD, only: RDTRES_CHECKED => RDTRES
  implicit none
  integer :: IRNTRE
  integer :: IRTP1
  call RDTRES_CHECKED(IRNTRE,IRTP1)
  return
end subroutine RDTRES

subroutine RDTRIP(ITFN,I,WEIGHT)
  use EXRD_MOD, only: RDTRIP_CHECKED => RDTRIP
  implicit none
  integer :: ITFN
  integer :: I
  real :: WEIGHT
  call RDTRIP_CHECKED(ITFN,I,WEIGHT)
  return
end subroutine RDTRIP

subroutine RDTRP(LTRP)
  use EXRD_MOD, only: RDTRP_CHECKED => RDTRP
  implicit none
  logical :: LTRP
  call RDTRP_CHECKED(LTRP)
  return
end subroutine RDTRP
