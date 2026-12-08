!======================!
!   dispatch : excov   !
!======================!
! DISPATCH $Id$
! Per-variant dispatcher for the cover extension's entry points CVINIT, CVIN,
! CVGO, CVCNOP, CVBROW, CVOUT, CVKEY, CVGET and CVPUT (SP08 + MOD14). Callers
! import the names from this module, so the compiler checks their arguments.
! Each call goes to the implementation that the variant table binds at selection: a variant that links the extension binds its real routines,
! and one that does not binds the stubs that reproduce the former stub library.
! Implementations by suffix: _COVR (AK, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC,
! OP, PN, SO, TT, UT, WC, WS); _PG (AK, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC,
! OP, PN, SO, TT, UT, WC, WS); _VCOVR (AK, BM, CA, CI, CR, EC, EM, IE, KT, NC,
! OC, OP, PN, SO, TT, UT, WC, WS); the stubs (BC, CS, LS, NE, ON, SN).
! dispatch/excov_ext.f90 keeps the legacy external symbols for callers outside
! the model.
module EXCOV_MOD
  implicit none
  private

  include 'PRGPRM.f90'

  public :: CVINIT, CVINIT_BIND, CVIN, CVIN_BIND, CVGO, CVGO_BIND, CVCNOP
  public :: CVCNOP_BIND, CVBROW, CVBROW_BIND, CVOUT, CVOUT_BIND, CVKEY
  public :: CVKEY_BIND, CVGET, CVGET_BIND, CVPUT, CVPUT_BIND

  public :: CVINIT_IFACE
  public :: CVIN_IFACE
  public :: CVGO_IFACE
  public :: CVCNOP_IFACE
  public :: CVBROW_IFACE
  public :: CVOUT_IFACE
  public :: CVKEY_IFACE
  public :: CVGET_IFACE
  public :: CVPUT_IFACE

  abstract interface
    subroutine CVINIT_IFACE()
      implicit none
    end subroutine CVINIT_IFACE
    subroutine CVIN_IFACE(PASKEY,ARRAY,LNOTBK,LKECHO)
      implicit none
      character(len=8) :: PASKEY
      real :: ARRAY(12)
      logical :: LNOTBK(12)
      logical :: LKECHO
    end subroutine CVIN_IFACE
    subroutine CVGO_IFACE(LCVATV)
      implicit none
      logical :: LCVATV
    end subroutine CVGO_IFACE
    subroutine CVCNOP_IFACE(LTHIN)
      implicit none
      logical :: LTHIN
    end subroutine CVCNOP_IFACE
    subroutine CVBROW_IFACE(LTHIN)
      implicit none
      logical :: LTHIN
    end subroutine CVBROW_IFACE
    subroutine CVOUT_IFACE()
      implicit none
    end subroutine CVOUT_IFACE
    subroutine CVKEY_IFACE(KEY,PASKEY)
      implicit none
      integer :: KEY
      character(len=8) :: PASKEY
    end subroutine CVKEY_IFACE
    subroutine CVGET_IFACE(WK3,IPNT,ILIMIT)
      import :: MAXTRE
      implicit none
      real :: WK3(MAXTRE)
      integer :: IPNT
      integer :: ILIMIT
    end subroutine CVGET_IFACE
    subroutine CVPUT_IFACE(WK3,IPNT,ILIMIT,ICYC,ITRN)
      import :: MAXTRE
      implicit none
      real :: WK3(MAXTRE)
      integer :: IPNT
      integer :: ILIMIT
      integer :: ICYC
      integer :: ITRN
    end subroutine CVPUT_IFACE
  end interface

  procedure(CVINIT_IFACE), pointer :: CVINIT_IMPL => null()
  procedure(CVIN_IFACE), pointer :: CVIN_IMPL => null()
  procedure(CVGO_IFACE), pointer :: CVGO_IMPL => null()
  procedure(CVCNOP_IFACE), pointer :: CVCNOP_IMPL => null()
  procedure(CVBROW_IFACE), pointer :: CVBROW_IMPL => null()
  procedure(CVOUT_IFACE), pointer :: CVOUT_IMPL => null()
  procedure(CVKEY_IFACE), pointer :: CVKEY_IMPL => null()
  procedure(CVGET_IFACE), pointer :: CVGET_IMPL => null()
  procedure(CVPUT_IFACE), pointer :: CVPUT_IMPL => null()

contains

  subroutine CVINIT_BIND(IMPL)
    procedure(CVINIT_IFACE) :: IMPL
    CVINIT_IMPL => IMPL
  end subroutine CVINIT_BIND

  subroutine CVINIT()
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    if (.not.associated(CVINIT_IMPL)) call DISPATCH_UNBOUND('CVINIT')
    call CVINIT_IMPL()
  end subroutine CVINIT

  subroutine CVIN_BIND(IMPL)
    procedure(CVIN_IFACE) :: IMPL
    CVIN_IMPL => IMPL
  end subroutine CVIN_BIND

  subroutine CVIN(PASKEY,ARRAY,LNOTBK,LKECHO)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    character(len=8) :: PASKEY
    real :: ARRAY(12)
    logical :: LNOTBK(12)
    logical :: LKECHO
    if (.not.associated(CVIN_IMPL)) call DISPATCH_UNBOUND('CVIN')
    call CVIN_IMPL(PASKEY,ARRAY,LNOTBK,LKECHO)
  end subroutine CVIN

  subroutine CVGO_BIND(IMPL)
    procedure(CVGO_IFACE) :: IMPL
    CVGO_IMPL => IMPL
  end subroutine CVGO_BIND

  subroutine CVGO(LCVATV)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    logical :: LCVATV
    if (.not.associated(CVGO_IMPL)) call DISPATCH_UNBOUND('CVGO')
    call CVGO_IMPL(LCVATV)
  end subroutine CVGO

  subroutine CVCNOP_BIND(IMPL)
    procedure(CVCNOP_IFACE) :: IMPL
    CVCNOP_IMPL => IMPL
  end subroutine CVCNOP_BIND

  subroutine CVCNOP(LTHIN)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    logical :: LTHIN
    if (.not.associated(CVCNOP_IMPL)) call DISPATCH_UNBOUND('CVCNOP')
    call CVCNOP_IMPL(LTHIN)
  end subroutine CVCNOP

  subroutine CVBROW_BIND(IMPL)
    procedure(CVBROW_IFACE) :: IMPL
    CVBROW_IMPL => IMPL
  end subroutine CVBROW_BIND

  subroutine CVBROW(LTHIN)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    logical :: LTHIN
    if (.not.associated(CVBROW_IMPL)) call DISPATCH_UNBOUND('CVBROW')
    call CVBROW_IMPL(LTHIN)
  end subroutine CVBROW

  subroutine CVOUT_BIND(IMPL)
    procedure(CVOUT_IFACE) :: IMPL
    CVOUT_IMPL => IMPL
  end subroutine CVOUT_BIND

  subroutine CVOUT()
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    if (.not.associated(CVOUT_IMPL)) call DISPATCH_UNBOUND('CVOUT')
    call CVOUT_IMPL()
  end subroutine CVOUT

  subroutine CVKEY_BIND(IMPL)
    procedure(CVKEY_IFACE) :: IMPL
    CVKEY_IMPL => IMPL
  end subroutine CVKEY_BIND

  subroutine CVKEY(KEY,PASKEY)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: KEY
    character(len=8) :: PASKEY
    if (.not.associated(CVKEY_IMPL)) call DISPATCH_UNBOUND('CVKEY')
    call CVKEY_IMPL(KEY,PASKEY)
  end subroutine CVKEY

  subroutine CVGET_BIND(IMPL)
    procedure(CVGET_IFACE) :: IMPL
    CVGET_IMPL => IMPL
  end subroutine CVGET_BIND

  subroutine CVGET(WK3,IPNT,ILIMIT)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    real :: WK3(MAXTRE)
    integer :: IPNT
    integer :: ILIMIT
    if (.not.associated(CVGET_IMPL)) call DISPATCH_UNBOUND('CVGET')
    call CVGET_IMPL(WK3,IPNT,ILIMIT)
  end subroutine CVGET

  subroutine CVPUT_BIND(IMPL)
    procedure(CVPUT_IFACE) :: IMPL
    CVPUT_IMPL => IMPL
  end subroutine CVPUT_BIND

  subroutine CVPUT(WK3,IPNT,ILIMIT,ICYC,ITRN)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    real :: WK3(MAXTRE)
    integer :: IPNT
    integer :: ILIMIT
    integer :: ICYC
    integer :: ITRN
    if (.not.associated(CVPUT_IMPL)) call DISPATCH_UNBOUND('CVPUT')
    call CVPUT_IMPL(WK3,IPNT,ILIMIT,ICYC,ITRN)
  end subroutine CVPUT

end module EXCOV_MOD
