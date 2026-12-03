!=======================!
!   dispatch : exmist   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for the mistletoe extension's entry points MISACT,
! MISCNT, MISCPF, MISDAM, MISDGF, MISGET, MISHGF, MISIN, MISIN0, MISINF,
! MISINT, MISKEY, MISMRT, MISPRT, MISPUT, MISPUTZ, MISRAN, MISTOE, MSCHGET,
! MSCHPUT, MSPPGT and MSPPPT (SP08 + MOD14). Callers import the names from this
! module, so the compiler checks their arguments. Each call goes to the
! implementation that the variant table binds at selection: a variant
! that links the extension binds its real routines, and one that does not binds
! the stubs that reproduce the former stub library. Implementations by suffix:
! _BC (BC); _MISTOE (AK, BC, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN,
! SO, TT, UT, WC, WS); _AK (AK); _BM (BM); _CA (CA, OC); _CI (CI); _CR (CR);
! _EC (EC); _EM (EM); _IE (IE); _KT (KT); _NC (NC); _PN (OP, PN); _SO (SO); _TT
! (TT); _UT (UT); _WC (WC); _WS (WS); the stubs (CS, LS, NE, ON, SN).
! dispatch/exmist_ext.f90 keeps the legacy external symbols for callers outside
! the model.
module EXMIST_MOD
  implicit none
  private

  include 'PRGPRM.f90'

  public :: MISACT, MISACT_BIND, MISCNT, MISCNT_BIND, MISCPF, MISCPF_BIND
  public :: MISDAM, MISDAM_BIND, MISDGF, MISDGF_BIND, MISGET, MISGET_BIND
  public :: MISHGF, MISHGF_BIND, MISIN, MISIN_BIND, MISIN0, MISIN0_BIND, MISINF
  public :: MISINF_BIND, MISINT, MISINT_BIND, MISKEY, MISKEY_BIND, MISMRT
  public :: MISMRT_BIND, MISPRT, MISPRT_BIND, MISPUT, MISPUT_BIND, MISPUTZ
  public :: MISPUTZ_BIND, MISRAN, MISRAN_BIND, MISTOE, MISTOE_BIND, MSCHGET
  public :: MSCHGET_BIND, MSCHPUT, MSCHPUT_BIND, MSPPGT, MSPPGT_BIND, MSPPPT
  public :: MSPPPT_BIND

  public :: MISACT_IFACE
  public :: MISCNT_IFACE
  public :: MISCPF_IFACE
  public :: MISDAM_IFACE
  public :: MISDGF_IFACE
  public :: MISGET_IFACE
  public :: MISHGF_IFACE
  public :: MISIN_IFACE
  public :: MISIN0_IFACE
  public :: MISINF_IFACE
  public :: MISINT_IFACE
  public :: MISKEY_IFACE
  public :: MISMRT_IFACE
  public :: MISPRT_IFACE
  public :: MISPUT_IFACE
  public :: MISPUTZ_IFACE
  public :: MISRAN_IFACE
  public :: MISTOE_IFACE
  public :: MSCHGET_IFACE
  public :: MSCHPUT_IFACE
  public :: MSPPGT_IFACE
  public :: MSPPPT_IFACE

  abstract interface
    subroutine MISACT_IFACE(LACTV)
      implicit none
      logical :: LACTV
    end subroutine MISACT_IFACE
    subroutine MISCNT_IFACE(MSPCNT)
      import :: MAXSP
      implicit none
      integer :: MSPCNT(MAXSP)
    end subroutine MISCNT_IFACE
    subroutine MISCPF_IFACE(PRFCUT)
      import :: MAXSP
      implicit none
      real :: PRFCUT(MAXSP,6)
    end subroutine MISCPF_IFACE
    subroutine MISDAM_IFACE(ITREE,ICODES)
      implicit none
      integer :: ITREE
      integer :: ICODES(6)
    end subroutine MISDAM_IFACE
    function MISDGF_IFACE(ITREE,ISPC)
      implicit none
      integer :: ITREE
      integer :: ISPC
      real :: MISDGF_IFACE
    end function MISDGF_IFACE
    subroutine MISGET_IFACE(ITREE,IDMR)
      implicit none
      integer :: ITREE
      integer :: IDMR
    end subroutine MISGET_IFACE
    function MISHGF_IFACE(ITREE,ISPC)
      implicit none
      integer :: ITREE
      integer :: ISPC
      real :: MISHGF_IFACE
    end function MISHGF_IFACE
    subroutine MISIN_IFACE(PASKEY,ARRAY,LNOTBK,LKECHO)
      implicit none
      character(len=8) :: PASKEY
      real :: ARRAY(12)
      logical :: LNOTBK(12)
      logical :: LKECHO
    end subroutine MISIN_IFACE
    subroutine MISIN0_IFACE()
      implicit none
    end subroutine MISIN0_IFACE
    subroutine MISINF_IFACE()
      implicit none
    end subroutine MISINF_IFACE
    subroutine MISINT_IFACE()
      implicit none
    end subroutine MISINT_IFACE
    subroutine MISKEY_IFACE(KEY,PASKEY)
      implicit none
      integer :: KEY
      character(len=8) :: PASKEY
    end subroutine MISKEY_IFACE
    subroutine MISMRT_IFACE(MFLAG)
      implicit none
      logical :: MFLAG
    end subroutine MISMRT_IFACE
    subroutine MISPRT_IFACE()
      implicit none
    end subroutine MISPRT_IFACE
    subroutine MISPUT_IFACE(ITREE,IDMR)
      implicit none
      integer :: ITREE
      integer :: IDMR
    end subroutine MISPUT_IFACE
    subroutine MISPUTZ_IFACE(ITREE,IDMR)
      implicit none
      integer :: ITREE
      integer :: IDMR
    end subroutine MISPUTZ_IFACE
    subroutine MISRAN_IFACE(IARRAY,ISIZE)
      import :: MAXTRE
      implicit none
      integer :: IARRAY(MAXTRE)
      integer :: ISIZE
    end subroutine MISRAN_IFACE
    subroutine MISTOE_IFACE()
      implicit none
    end subroutine MISTOE_IFACE
    subroutine MSCHGET_IFACE(CBUFF,IPNT,LNCBUF)
      implicit none
      character(len=1) :: CBUFF(LNCBUF)
      integer :: IPNT
      integer :: LNCBUF
    end subroutine MSCHGET_IFACE
    subroutine MSCHPUT_IFACE(CBUFF,IPNT,LNCBUF)
      implicit none
      character(len=1) :: CBUFF(LNCBUF)
      integer :: IPNT
      integer :: LNCBUF
    end subroutine MSCHPUT_IFACE
    subroutine MSPPGT_IFACE(WK3,IPNT,ILIMIT)
      import :: MAXTRE
      implicit none
      real :: WK3(MAXTRE)
      integer :: IPNT
      integer :: ILIMIT
    end subroutine MSPPGT_IFACE
    subroutine MSPPPT_IFACE(WK3,IPNT,ILIMIT)
      import :: MAXTRE
      implicit none
      real :: WK3(MAXTRE)
      integer :: IPNT
      integer :: ILIMIT
    end subroutine MSPPPT_IFACE
  end interface

  procedure(MISACT_IFACE), pointer :: MISACT_IMPL => null()
  procedure(MISCNT_IFACE), pointer :: MISCNT_IMPL => null()
  procedure(MISCPF_IFACE), pointer :: MISCPF_IMPL => null()
  procedure(MISDAM_IFACE), pointer :: MISDAM_IMPL => null()
  procedure(MISDGF_IFACE), pointer :: MISDGF_IMPL => null()
  procedure(MISGET_IFACE), pointer :: MISGET_IMPL => null()
  procedure(MISHGF_IFACE), pointer :: MISHGF_IMPL => null()
  procedure(MISIN_IFACE), pointer :: MISIN_IMPL => null()
  procedure(MISIN0_IFACE), pointer :: MISIN0_IMPL => null()
  procedure(MISINF_IFACE), pointer :: MISINF_IMPL => null()
  procedure(MISINT_IFACE), pointer :: MISINT_IMPL => null()
  procedure(MISKEY_IFACE), pointer :: MISKEY_IMPL => null()
  procedure(MISMRT_IFACE), pointer :: MISMRT_IMPL => null()
  procedure(MISPRT_IFACE), pointer :: MISPRT_IMPL => null()
  procedure(MISPUT_IFACE), pointer :: MISPUT_IMPL => null()
  procedure(MISPUTZ_IFACE), pointer :: MISPUTZ_IMPL => null()
  procedure(MISRAN_IFACE), pointer :: MISRAN_IMPL => null()
  procedure(MISTOE_IFACE), pointer :: MISTOE_IMPL => null()
  procedure(MSCHGET_IFACE), pointer :: MSCHGET_IMPL => null()
  procedure(MSCHPUT_IFACE), pointer :: MSCHPUT_IMPL => null()
  procedure(MSPPGT_IFACE), pointer :: MSPPGT_IMPL => null()
  procedure(MSPPPT_IFACE), pointer :: MSPPPT_IMPL => null()

contains

  subroutine MISACT_BIND(IMPL)
    procedure(MISACT_IFACE) :: IMPL
    MISACT_IMPL => IMPL
  end subroutine MISACT_BIND

  subroutine MISACT(LACTV)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    logical :: LACTV
    if (.not.associated(MISACT_IMPL)) call DISPATCH_UNBOUND('MISACT')
    call MISACT_IMPL(LACTV)
  end subroutine MISACT

  subroutine MISCNT_BIND(IMPL)
    procedure(MISCNT_IFACE) :: IMPL
    MISCNT_IMPL => IMPL
  end subroutine MISCNT_BIND

  subroutine MISCNT(MSPCNT)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: MSPCNT(MAXSP)
    if (.not.associated(MISCNT_IMPL)) call DISPATCH_UNBOUND('MISCNT')
    call MISCNT_IMPL(MSPCNT)
  end subroutine MISCNT

  subroutine MISCPF_BIND(IMPL)
    procedure(MISCPF_IFACE) :: IMPL
    MISCPF_IMPL => IMPL
  end subroutine MISCPF_BIND

  subroutine MISCPF(PRFCUT)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    real :: PRFCUT(MAXSP,6)
    if (.not.associated(MISCPF_IMPL)) call DISPATCH_UNBOUND('MISCPF')
    call MISCPF_IMPL(PRFCUT)
  end subroutine MISCPF

  subroutine MISDAM_BIND(IMPL)
    procedure(MISDAM_IFACE) :: IMPL
    MISDAM_IMPL => IMPL
  end subroutine MISDAM_BIND

  subroutine MISDAM(ITREE,ICODES)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: ITREE
    integer :: ICODES(6)
    if (.not.associated(MISDAM_IMPL)) call DISPATCH_UNBOUND('MISDAM')
    call MISDAM_IMPL(ITREE,ICODES)
  end subroutine MISDAM

  subroutine MISDGF_BIND(IMPL)
    procedure(MISDGF_IFACE) :: IMPL
    MISDGF_IMPL => IMPL
  end subroutine MISDGF_BIND

  function MISDGF(ITREE,ISPC)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: ITREE
    integer :: ISPC
    real :: MISDGF
    if (.not.associated(MISDGF_IMPL)) call DISPATCH_UNBOUND('MISDGF')
    MISDGF = MISDGF_IMPL(ITREE,ISPC)
  end function MISDGF

  subroutine MISGET_BIND(IMPL)
    procedure(MISGET_IFACE) :: IMPL
    MISGET_IMPL => IMPL
  end subroutine MISGET_BIND

  subroutine MISGET(ITREE,IDMR)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: ITREE
    integer :: IDMR
    if (.not.associated(MISGET_IMPL)) call DISPATCH_UNBOUND('MISGET')
    call MISGET_IMPL(ITREE,IDMR)
  end subroutine MISGET

  subroutine MISHGF_BIND(IMPL)
    procedure(MISHGF_IFACE) :: IMPL
    MISHGF_IMPL => IMPL
  end subroutine MISHGF_BIND

  function MISHGF(ITREE,ISPC)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: ITREE
    integer :: ISPC
    real :: MISHGF
    if (.not.associated(MISHGF_IMPL)) call DISPATCH_UNBOUND('MISHGF')
    MISHGF = MISHGF_IMPL(ITREE,ISPC)
  end function MISHGF

  subroutine MISIN_BIND(IMPL)
    procedure(MISIN_IFACE) :: IMPL
    MISIN_IMPL => IMPL
  end subroutine MISIN_BIND

  subroutine MISIN(PASKEY,ARRAY,LNOTBK,LKECHO)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    character(len=8) :: PASKEY
    real :: ARRAY(12)
    logical :: LNOTBK(12)
    logical :: LKECHO
    if (.not.associated(MISIN_IMPL)) call DISPATCH_UNBOUND('MISIN')
    call MISIN_IMPL(PASKEY,ARRAY,LNOTBK,LKECHO)
  end subroutine MISIN

  subroutine MISIN0_BIND(IMPL)
    procedure(MISIN0_IFACE) :: IMPL
    MISIN0_IMPL => IMPL
  end subroutine MISIN0_BIND

  subroutine MISIN0()
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    if (.not.associated(MISIN0_IMPL)) call DISPATCH_UNBOUND('MISIN0')
    call MISIN0_IMPL()
  end subroutine MISIN0

  subroutine MISINF_BIND(IMPL)
    procedure(MISINF_IFACE) :: IMPL
    MISINF_IMPL => IMPL
  end subroutine MISINF_BIND

  subroutine MISINF()
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    if (.not.associated(MISINF_IMPL)) call DISPATCH_UNBOUND('MISINF')
    call MISINF_IMPL()
  end subroutine MISINF

  subroutine MISINT_BIND(IMPL)
    procedure(MISINT_IFACE) :: IMPL
    MISINT_IMPL => IMPL
  end subroutine MISINT_BIND

  subroutine MISINT()
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    if (.not.associated(MISINT_IMPL)) call DISPATCH_UNBOUND('MISINT')
    call MISINT_IMPL()
  end subroutine MISINT

  subroutine MISKEY_BIND(IMPL)
    procedure(MISKEY_IFACE) :: IMPL
    MISKEY_IMPL => IMPL
  end subroutine MISKEY_BIND

  subroutine MISKEY(KEY,PASKEY)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: KEY
    character(len=8) :: PASKEY
    if (.not.associated(MISKEY_IMPL)) call DISPATCH_UNBOUND('MISKEY')
    call MISKEY_IMPL(KEY,PASKEY)
  end subroutine MISKEY

  subroutine MISMRT_BIND(IMPL)
    procedure(MISMRT_IFACE) :: IMPL
    MISMRT_IMPL => IMPL
  end subroutine MISMRT_BIND

  subroutine MISMRT(MFLAG)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    logical :: MFLAG
    if (.not.associated(MISMRT_IMPL)) call DISPATCH_UNBOUND('MISMRT')
    call MISMRT_IMPL(MFLAG)
  end subroutine MISMRT

  subroutine MISPRT_BIND(IMPL)
    procedure(MISPRT_IFACE) :: IMPL
    MISPRT_IMPL => IMPL
  end subroutine MISPRT_BIND

  subroutine MISPRT()
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    if (.not.associated(MISPRT_IMPL)) call DISPATCH_UNBOUND('MISPRT')
    call MISPRT_IMPL()
  end subroutine MISPRT

  subroutine MISPUT_BIND(IMPL)
    procedure(MISPUT_IFACE) :: IMPL
    MISPUT_IMPL => IMPL
  end subroutine MISPUT_BIND

  subroutine MISPUT(ITREE,IDMR)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: ITREE
    integer :: IDMR
    if (.not.associated(MISPUT_IMPL)) call DISPATCH_UNBOUND('MISPUT')
    call MISPUT_IMPL(ITREE,IDMR)
  end subroutine MISPUT

  subroutine MISPUTZ_BIND(IMPL)
    procedure(MISPUTZ_IFACE) :: IMPL
    MISPUTZ_IMPL => IMPL
  end subroutine MISPUTZ_BIND

  subroutine MISPUTZ(ITREE,IDMR)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: ITREE
    integer :: IDMR
    if (.not.associated(MISPUTZ_IMPL)) call DISPATCH_UNBOUND('MISPUTZ')
    call MISPUTZ_IMPL(ITREE,IDMR)
  end subroutine MISPUTZ

  subroutine MISRAN_BIND(IMPL)
    procedure(MISRAN_IFACE) :: IMPL
    MISRAN_IMPL => IMPL
  end subroutine MISRAN_BIND

  subroutine MISRAN(IARRAY,ISIZE)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: IARRAY(MAXTRE)
    integer :: ISIZE
    if (.not.associated(MISRAN_IMPL)) call DISPATCH_UNBOUND('MISRAN')
    call MISRAN_IMPL(IARRAY,ISIZE)
  end subroutine MISRAN

  subroutine MISTOE_BIND(IMPL)
    procedure(MISTOE_IFACE) :: IMPL
    MISTOE_IMPL => IMPL
  end subroutine MISTOE_BIND

  subroutine MISTOE()
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    if (.not.associated(MISTOE_IMPL)) call DISPATCH_UNBOUND('MISTOE')
    call MISTOE_IMPL()
  end subroutine MISTOE

  subroutine MSCHGET_BIND(IMPL)
    procedure(MSCHGET_IFACE) :: IMPL
    MSCHGET_IMPL => IMPL
  end subroutine MSCHGET_BIND

  subroutine MSCHGET(CBUFF,IPNT,LNCBUF)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    character(len=1) :: CBUFF(LNCBUF)
    integer :: IPNT
    integer :: LNCBUF
    if (.not.associated(MSCHGET_IMPL)) call DISPATCH_UNBOUND('MSCHGET')
    call MSCHGET_IMPL(CBUFF,IPNT,LNCBUF)
  end subroutine MSCHGET

  subroutine MSCHPUT_BIND(IMPL)
    procedure(MSCHPUT_IFACE) :: IMPL
    MSCHPUT_IMPL => IMPL
  end subroutine MSCHPUT_BIND

  subroutine MSCHPUT(CBUFF,IPNT,LNCBUF)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    character(len=1) :: CBUFF(LNCBUF)
    integer :: IPNT
    integer :: LNCBUF
    if (.not.associated(MSCHPUT_IMPL)) call DISPATCH_UNBOUND('MSCHPUT')
    call MSCHPUT_IMPL(CBUFF,IPNT,LNCBUF)
  end subroutine MSCHPUT

  subroutine MSPPGT_BIND(IMPL)
    procedure(MSPPGT_IFACE) :: IMPL
    MSPPGT_IMPL => IMPL
  end subroutine MSPPGT_BIND

  subroutine MSPPGT(WK3,IPNT,ILIMIT)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    real :: WK3(MAXTRE)
    integer :: IPNT
    integer :: ILIMIT
    if (.not.associated(MSPPGT_IMPL)) call DISPATCH_UNBOUND('MSPPGT')
    call MSPPGT_IMPL(WK3,IPNT,ILIMIT)
  end subroutine MSPPGT

  subroutine MSPPPT_BIND(IMPL)
    procedure(MSPPPT_IFACE) :: IMPL
    MSPPPT_IMPL => IMPL
  end subroutine MSPPPT_BIND

  subroutine MSPPPT(WK3,IPNT,ILIMIT)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    real :: WK3(MAXTRE)
    integer :: IPNT
    integer :: ILIMIT
    if (.not.associated(MSPPPT_IMPL)) call DISPATCH_UNBOUND('MSPPPT')
    call MSPPPT_IMPL(WK3,IPNT,ILIMIT)
  end subroutine MSPPPT

end module EXMIST_MOD
