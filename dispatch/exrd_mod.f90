!=====================!
!   dispatch : exrd   !
!=====================!
! DISPATCH $Id$
! Per-variant dispatcher for the root disease extension's entry points RDATV,
! RDCMPR, RDDAM, RDESCP, RDESIN, RDESTB, RDIN, RDINIT, RDKEY, RDMN1, RDMN2,
! RDPPGT, RDPPPT, RDPR, RDPRIN, RDSTR, RDTDEL, RDTREG, RDTRES, RDTRIP and RDTRP
! (SP08 + MOD14). Callers import the names from this module, so the compiler
! checks their arguments. Each call goes to the implementation that the variant table binds at selection: a variant that links the
! extension binds its real routines, and one that does not binds the stubs that
! reproduce the former stub library. Implementations by suffix: _RD (BC, BM,
! CI, CR, EC, EM, IE, KT, NC, PN, SO, TT, UT, WC, WS); the stubs (AK, CA, CS,
! LS, NE, OC, ON, OP, SN). dispatch/exrd_ext.f90 keeps the legacy external
! symbols for callers outside the model.
module EXRD_MOD
  implicit none
  private

  include 'PRGPRM.f90'

  public :: RDATV, RDATV_BIND, RDCMPR, RDCMPR_BIND, RDDAM, RDDAM_BIND, RDESCP
  public :: RDESCP_BIND, RDESIN, RDESIN_BIND, RDESTB, RDESTB_BIND, RDIN
  public :: RDIN_BIND, RDINIT, RDINIT_BIND, RDKEY, RDKEY_BIND, RDMN1
  public :: RDMN1_BIND, RDMN2, RDMN2_BIND, RDPPGT, RDPPGT_BIND, RDPPPT
  public :: RDPPPT_BIND, RDPR, RDPR_BIND, RDPRIN, RDPRIN_BIND, RDSTR
  public :: RDSTR_BIND, RDTDEL, RDTDEL_BIND, RDTREG, RDTREG_BIND, RDTRES
  public :: RDTRES_BIND, RDTRIP, RDTRIP_BIND, RDTRP, RDTRP_BIND

  public :: RDATV_IFACE
  public :: RDCMPR_IFACE
  public :: RDDAM_IFACE
  public :: RDESCP_IFACE
  public :: RDESIN_IFACE
  public :: RDESTB_IFACE
  public :: RDIN_IFACE
  public :: RDINIT_IFACE
  public :: RDKEY_IFACE
  public :: RDMN1_IFACE
  public :: RDMN2_IFACE
  public :: RDPPGT_IFACE
  public :: RDPPPT_IFACE
  public :: RDPR_IFACE
  public :: RDPRIN_IFACE
  public :: RDSTR_IFACE
  public :: RDTDEL_IFACE
  public :: RDTREG_IFACE
  public :: RDTRES_IFACE
  public :: RDTRIP_IFACE
  public :: RDTRP_IFACE

  abstract interface
    subroutine RDATV_IFACE(L,LTREE)
      implicit none
      logical :: L
      logical :: LTREE
    end subroutine RDATV_IFACE
    subroutine RDCMPR_IFACE(NCLAS,PROB,IND,IND1)
      import :: MAXTRE
      implicit none
      integer :: NCLAS
      real :: PROB(MAXTRE)
      integer :: IND(MAXTRE)
      integer :: IND1(MAXTRE)
    end subroutine RDCMPR_IFACE
    subroutine RDDAM_IFACE(II,ICODES)
      implicit none
      integer :: II
      integer :: ICODES(6)
    end subroutine RDDAM_IFACE
    subroutine RDESCP_IFACE(LMAXTR,MXRR)
      implicit none
      integer :: LMAXTR
      integer :: MXRR
    end subroutine RDESCP_IFACE
    subroutine RDESIN_IFACE()
      implicit none
    end subroutine RDESIN_IFACE
    subroutine RDESTB_IFACE(N,ANS)
      implicit none
      integer :: N
      real :: ANS
    end subroutine RDESTB_IFACE
    subroutine RDIN_IFACE(PASKEY,ARRAY,LNOTBK,LKECHO)
      implicit none
      character(len=8) :: PASKEY
      real :: ARRAY(12)
      logical :: LNOTBK(12)
      logical :: LKECHO
    end subroutine RDIN_IFACE
    subroutine RDINIT_IFACE()
      implicit none
    end subroutine RDINIT_IFACE
    subroutine RDKEY_IFACE(KEY,PASKEY)
      implicit none
      integer :: KEY
      character(len=8) :: PASKEY
    end subroutine RDKEY_IFACE
    subroutine RDMN1_IFACE(INUM)
      implicit none
      integer :: INUM
    end subroutine RDMN1_IFACE
    subroutine RDMN2_IFACE(XFINT)
      implicit none
      real :: XFINT
    end subroutine RDMN2_IFACE
    subroutine RDPPGT_IFACE(WK3,IPNT,ILIMIT)
      implicit none
      real :: WK3(*)
      integer :: IPNT
      integer :: ILIMIT
    end subroutine RDPPGT_IFACE
    subroutine RDPPPT_IFACE(WK3,IPNT,ILIMIT)
      implicit none
      real :: WK3(*)
      integer :: IPNT
      integer :: ILIMIT
    end subroutine RDPPPT_IFACE
    subroutine RDPR_IFACE()
      implicit none
    end subroutine RDPR_IFACE
    subroutine RDPRIN_IFACE(IRRTR)
      implicit none
      integer :: IRRTR
    end subroutine RDPRIN_IFACE
    subroutine RDSTR_IFACE(IT,PREM,PREPRB)
      implicit none
      integer :: IT
      real :: PREM
      real :: PREPRB
    end subroutine RDSTR_IFACE
    subroutine RDTDEL_IFACE(IVAC,IREC)
      implicit none
      integer :: IVAC
      integer :: IREC
    end subroutine RDTDEL_IFACE
    subroutine RDTREG_IFACE()
      implicit none
    end subroutine RDTREG_IFACE
    subroutine RDTRES_IFACE(IRNTRE,IRTP1)
      implicit none
      integer :: IRNTRE
      integer :: IRTP1
    end subroutine RDTRES_IFACE
    subroutine RDTRIP_IFACE(ITFN,I,WEIGHT)
      implicit none
      integer :: ITFN
      integer :: I
      real :: WEIGHT
    end subroutine RDTRIP_IFACE
    subroutine RDTRP_IFACE(LTRP)
      implicit none
      logical :: LTRP
    end subroutine RDTRP_IFACE
  end interface

  procedure(RDATV_IFACE), pointer :: RDATV_IMPL => null()
  procedure(RDCMPR_IFACE), pointer :: RDCMPR_IMPL => null()
  procedure(RDDAM_IFACE), pointer :: RDDAM_IMPL => null()
  procedure(RDESCP_IFACE), pointer :: RDESCP_IMPL => null()
  procedure(RDESIN_IFACE), pointer :: RDESIN_IMPL => null()
  procedure(RDESTB_IFACE), pointer :: RDESTB_IMPL => null()
  procedure(RDIN_IFACE), pointer :: RDIN_IMPL => null()
  procedure(RDINIT_IFACE), pointer :: RDINIT_IMPL => null()
  procedure(RDKEY_IFACE), pointer :: RDKEY_IMPL => null()
  procedure(RDMN1_IFACE), pointer :: RDMN1_IMPL => null()
  procedure(RDMN2_IFACE), pointer :: RDMN2_IMPL => null()
  procedure(RDPPGT_IFACE), pointer :: RDPPGT_IMPL => null()
  procedure(RDPPPT_IFACE), pointer :: RDPPPT_IMPL => null()
  procedure(RDPR_IFACE), pointer :: RDPR_IMPL => null()
  procedure(RDPRIN_IFACE), pointer :: RDPRIN_IMPL => null()
  procedure(RDSTR_IFACE), pointer :: RDSTR_IMPL => null()
  procedure(RDTDEL_IFACE), pointer :: RDTDEL_IMPL => null()
  procedure(RDTREG_IFACE), pointer :: RDTREG_IMPL => null()
  procedure(RDTRES_IFACE), pointer :: RDTRES_IMPL => null()
  procedure(RDTRIP_IFACE), pointer :: RDTRIP_IMPL => null()
  procedure(RDTRP_IFACE), pointer :: RDTRP_IMPL => null()

contains

  subroutine RDATV_BIND(IMPL)
    procedure(RDATV_IFACE) :: IMPL
    RDATV_IMPL => IMPL
  end subroutine RDATV_BIND

  subroutine RDATV(L,LTREE)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    logical :: L
    logical :: LTREE
    if (.not.associated(RDATV_IMPL)) call DISPATCH_UNBOUND('RDATV')
    call RDATV_IMPL(L,LTREE)
  end subroutine RDATV

  subroutine RDCMPR_BIND(IMPL)
    procedure(RDCMPR_IFACE) :: IMPL
    RDCMPR_IMPL => IMPL
  end subroutine RDCMPR_BIND

  subroutine RDCMPR(NCLAS,PROB,IND,IND1)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: NCLAS
    real :: PROB(MAXTRE)
    integer :: IND(MAXTRE)
    integer :: IND1(MAXTRE)
    if (.not.associated(RDCMPR_IMPL)) call DISPATCH_UNBOUND('RDCMPR')
    call RDCMPR_IMPL(NCLAS,PROB,IND,IND1)
  end subroutine RDCMPR

  subroutine RDDAM_BIND(IMPL)
    procedure(RDDAM_IFACE) :: IMPL
    RDDAM_IMPL => IMPL
  end subroutine RDDAM_BIND

  subroutine RDDAM(II,ICODES)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: II
    integer :: ICODES(6)
    if (.not.associated(RDDAM_IMPL)) call DISPATCH_UNBOUND('RDDAM')
    call RDDAM_IMPL(II,ICODES)
  end subroutine RDDAM

  subroutine RDESCP_BIND(IMPL)
    procedure(RDESCP_IFACE) :: IMPL
    RDESCP_IMPL => IMPL
  end subroutine RDESCP_BIND

  subroutine RDESCP(LMAXTR,MXRR)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: LMAXTR
    integer :: MXRR
    if (.not.associated(RDESCP_IMPL)) call DISPATCH_UNBOUND('RDESCP')
    call RDESCP_IMPL(LMAXTR,MXRR)
  end subroutine RDESCP

  subroutine RDESIN_BIND(IMPL)
    procedure(RDESIN_IFACE) :: IMPL
    RDESIN_IMPL => IMPL
  end subroutine RDESIN_BIND

  subroutine RDESIN()
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    if (.not.associated(RDESIN_IMPL)) call DISPATCH_UNBOUND('RDESIN')
    call RDESIN_IMPL()
  end subroutine RDESIN

  subroutine RDESTB_BIND(IMPL)
    procedure(RDESTB_IFACE) :: IMPL
    RDESTB_IMPL => IMPL
  end subroutine RDESTB_BIND

  subroutine RDESTB(N,ANS)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: N
    real :: ANS
    if (.not.associated(RDESTB_IMPL)) call DISPATCH_UNBOUND('RDESTB')
    call RDESTB_IMPL(N,ANS)
  end subroutine RDESTB

  subroutine RDIN_BIND(IMPL)
    procedure(RDIN_IFACE) :: IMPL
    RDIN_IMPL => IMPL
  end subroutine RDIN_BIND

  subroutine RDIN(PASKEY,ARRAY,LNOTBK,LKECHO)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    character(len=8) :: PASKEY
    real :: ARRAY(12)
    logical :: LNOTBK(12)
    logical :: LKECHO
    if (.not.associated(RDIN_IMPL)) call DISPATCH_UNBOUND('RDIN')
    call RDIN_IMPL(PASKEY,ARRAY,LNOTBK,LKECHO)
  end subroutine RDIN

  subroutine RDINIT_BIND(IMPL)
    procedure(RDINIT_IFACE) :: IMPL
    RDINIT_IMPL => IMPL
  end subroutine RDINIT_BIND

  subroutine RDINIT()
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    if (.not.associated(RDINIT_IMPL)) call DISPATCH_UNBOUND('RDINIT')
    call RDINIT_IMPL()
  end subroutine RDINIT

  subroutine RDKEY_BIND(IMPL)
    procedure(RDKEY_IFACE) :: IMPL
    RDKEY_IMPL => IMPL
  end subroutine RDKEY_BIND

  subroutine RDKEY(KEY,PASKEY)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: KEY
    character(len=8) :: PASKEY
    if (.not.associated(RDKEY_IMPL)) call DISPATCH_UNBOUND('RDKEY')
    call RDKEY_IMPL(KEY,PASKEY)
  end subroutine RDKEY

  subroutine RDMN1_BIND(IMPL)
    procedure(RDMN1_IFACE) :: IMPL
    RDMN1_IMPL => IMPL
  end subroutine RDMN1_BIND

  subroutine RDMN1(INUM)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: INUM
    if (.not.associated(RDMN1_IMPL)) call DISPATCH_UNBOUND('RDMN1')
    call RDMN1_IMPL(INUM)
  end subroutine RDMN1

  subroutine RDMN2_BIND(IMPL)
    procedure(RDMN2_IFACE) :: IMPL
    RDMN2_IMPL => IMPL
  end subroutine RDMN2_BIND

  subroutine RDMN2(XFINT)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    real :: XFINT
    if (.not.associated(RDMN2_IMPL)) call DISPATCH_UNBOUND('RDMN2')
    call RDMN2_IMPL(XFINT)
  end subroutine RDMN2

  subroutine RDPPGT_BIND(IMPL)
    procedure(RDPPGT_IFACE) :: IMPL
    RDPPGT_IMPL => IMPL
  end subroutine RDPPGT_BIND

  subroutine RDPPGT(WK3,IPNT,ILIMIT)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    real :: WK3(*)
    integer :: IPNT
    integer :: ILIMIT
    if (.not.associated(RDPPGT_IMPL)) call DISPATCH_UNBOUND('RDPPGT')
    call RDPPGT_IMPL(WK3,IPNT,ILIMIT)
  end subroutine RDPPGT

  subroutine RDPPPT_BIND(IMPL)
    procedure(RDPPPT_IFACE) :: IMPL
    RDPPPT_IMPL => IMPL
  end subroutine RDPPPT_BIND

  subroutine RDPPPT(WK3,IPNT,ILIMIT)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    real :: WK3(*)
    integer :: IPNT
    integer :: ILIMIT
    if (.not.associated(RDPPPT_IMPL)) call DISPATCH_UNBOUND('RDPPPT')
    call RDPPPT_IMPL(WK3,IPNT,ILIMIT)
  end subroutine RDPPPT

  subroutine RDPR_BIND(IMPL)
    procedure(RDPR_IFACE) :: IMPL
    RDPR_IMPL => IMPL
  end subroutine RDPR_BIND

  subroutine RDPR()
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    if (.not.associated(RDPR_IMPL)) call DISPATCH_UNBOUND('RDPR')
    call RDPR_IMPL()
  end subroutine RDPR

  subroutine RDPRIN_BIND(IMPL)
    procedure(RDPRIN_IFACE) :: IMPL
    RDPRIN_IMPL => IMPL
  end subroutine RDPRIN_BIND

  subroutine RDPRIN(IRRTR)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: IRRTR
    if (.not.associated(RDPRIN_IMPL)) call DISPATCH_UNBOUND('RDPRIN')
    call RDPRIN_IMPL(IRRTR)
  end subroutine RDPRIN

  subroutine RDSTR_BIND(IMPL)
    procedure(RDSTR_IFACE) :: IMPL
    RDSTR_IMPL => IMPL
  end subroutine RDSTR_BIND

  subroutine RDSTR(IT,PREM,PREPRB)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: IT
    real :: PREM
    real :: PREPRB
    if (.not.associated(RDSTR_IMPL)) call DISPATCH_UNBOUND('RDSTR')
    call RDSTR_IMPL(IT,PREM,PREPRB)
  end subroutine RDSTR

  subroutine RDTDEL_BIND(IMPL)
    procedure(RDTDEL_IFACE) :: IMPL
    RDTDEL_IMPL => IMPL
  end subroutine RDTDEL_BIND

  subroutine RDTDEL(IVAC,IREC)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: IVAC
    integer :: IREC
    if (.not.associated(RDTDEL_IMPL)) call DISPATCH_UNBOUND('RDTDEL')
    call RDTDEL_IMPL(IVAC,IREC)
  end subroutine RDTDEL

  subroutine RDTREG_BIND(IMPL)
    procedure(RDTREG_IFACE) :: IMPL
    RDTREG_IMPL => IMPL
  end subroutine RDTREG_BIND

  subroutine RDTREG()
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    if (.not.associated(RDTREG_IMPL)) call DISPATCH_UNBOUND('RDTREG')
    call RDTREG_IMPL()
  end subroutine RDTREG

  subroutine RDTRES_BIND(IMPL)
    procedure(RDTRES_IFACE) :: IMPL
    RDTRES_IMPL => IMPL
  end subroutine RDTRES_BIND

  subroutine RDTRES(IRNTRE,IRTP1)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: IRNTRE
    integer :: IRTP1
    if (.not.associated(RDTRES_IMPL)) call DISPATCH_UNBOUND('RDTRES')
    call RDTRES_IMPL(IRNTRE,IRTP1)
  end subroutine RDTRES

  subroutine RDTRIP_BIND(IMPL)
    procedure(RDTRIP_IFACE) :: IMPL
    RDTRIP_IMPL => IMPL
  end subroutine RDTRIP_BIND

  subroutine RDTRIP(ITFN,I,WEIGHT)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: ITFN
    integer :: I
    real :: WEIGHT
    if (.not.associated(RDTRIP_IMPL)) call DISPATCH_UNBOUND('RDTRIP')
    call RDTRIP_IMPL(ITFN,I,WEIGHT)
  end subroutine RDTRIP

  subroutine RDTRP_BIND(IMPL)
    procedure(RDTRP_IFACE) :: IMPL
    RDTRP_IMPL => IMPL
  end subroutine RDTRP_BIND

  subroutine RDTRP(LTRP)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    logical :: LTRP
    if (.not.associated(RDTRP_IMPL)) call DISPATCH_UNBOUND('RDTRP')
    call RDTRP_IMPL(LTRP)
  end subroutine RDTRP

end module EXRD_MOD
