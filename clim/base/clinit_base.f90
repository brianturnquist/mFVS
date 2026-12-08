!========================!
!   clim/base : clinit   !
!========================!
! CLIM-BASE $Id$
! BC, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS
! implementation of CLINIT (SP08 + MOD14), renamed CLINIT_BASE. Each of these
! variants' BINDIMPL routine binds it to the dispatcher in
! dispatch/exclim_mod.f90 when the program is loaded; callers use the
! dispatcher. The bodies are unchanged.
module CLINIT_BASE_MOD
  implicit none
  private
  public :: CLINIT_BASE

contains

  subroutine CLINIT_BASE
    use CLIMATE_MOD, only: LAESTB, LCLIMATE, CLHABINDX, INDXSPECIES, IXD100, IXDD0, IXDD5, &
         &IDEDD0, IDEDD5, IDEMAPDD5, IDEMTCM, IDEMTWM, IDESDI, IXGSDD5, IXGSP, IXMAT, IXMMIN, &
         &IXMTCM, IXMTWM, IXPSITE, JCLREF, NATTRS, NESPECIES, NYEARS, AESNTREES, AESTOCK, &
         &CLGROWMULT, CLMRTMLT1, CLMRTMLT2, CLMXDENMULT, SPCALIB
    implicit none

    !     CLIMATE EXTENSION

    ! Common blocks
    include 'PRGPRM.f90'

    LCLIMATE = .false.
    CLMRTMLT1 = 1.
    CLMRTMLT2 = 1.
    CLGROWMULT = 1.
    CLMXDENMULT = 1.
    NATTRS = 0
    NYEARS = 0
    INDXSPECIES = 0
    IXDD5 = 0
    IXMTCM = 0
    IXMTWM = 0
    IXMAT = 0
    IXGSP = 0
    IXGSDD5 = 0
    IXD100 = 0
    IXMMIN = 0
    IXDD0 = 0
    IDEmtwm = 0
    IDEmtcm = 0
    IDEdd5 = 0
    IDEsdi = 0
    IDEdd0 = 0
    IDEmapdd5 = 0
    IXPSITE = 0
    AESNTREES = 500.
    NESPECIES = 4
    AESTOCK = 40.
    LAESTB = .false.
    JCLREF = -1
    CLHABINDX = 0
    SPCALIB = 0.
    return
  end subroutine CLINIT_BASE

end module CLINIT_BASE_MOD
