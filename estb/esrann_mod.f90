!===================!
!   estb : esrann   !
!===================!
! ESTB $Id$
! Checked home of ESRANN and its ENTRY point ESRNSD (MOD08a). The group moves
! intact; both share the module state. Internal callers import these names, so
! the compiler checks their arguments and, through BACHLO_MOD's UNIFORM_DRAW,
! every use of ESRANN as a procedure argument; estb/esrann.f90 keeps the
! legacy external symbols.
module ESRANN_MOD
  implicit none
  private
  public :: ESRANN, ESRNSD
  public :: ESS0, ESSS, ESSEED

  ! ESBLKD supplies the default seed. ESRNSD changes ESS0 when reseeding,
  ! so a later stand reset still uses ESSS. ESSEED is the restart word view.
  double precision :: ESS0,ESS1
  real    :: ESSS,ESSEED(2)
  equivalence (ESSEED,ESS0)

contains

  subroutine ESRANN (SEL)
    implicit none

    !     THIS RANDOM NUMBER GENERATED WAS MODIFIED FROM THE ALGORTHM
    !     FOUND IN IN THE IMSL LIBRARY VOL 1 EDITION 4 TO 5,
    !     DEC. 1, 1975, AND CAN BE FOUND IN THE FOLLOWING REFERENCES:

    !     LEWIS, P.A.W., GOODMAN, A.S., AND MILLER, J.M. PSUEDO-RANDOM
    !     NUMBER GENERATOR FOR THE SYSTEM/360, IBM SYSTEMS JOURNAL, NO. 2,
    !     1969.

    !     LEARMONTH, G.P. AND LEWIS, P.A.W., NAVAL POSTGRADUATE SCHOOL
    !     RANDOM NUMBER GENERATOR PACKAGE LLRANDOM, NPS55LW73061A, NAVAL
    !     POSTGRADUATE SCHOOL, MONTEREY, CALIFORNIA, JUNE, 1973.

    !     LEARMONTH, G.P., AND LEWIS, P.A.W., STATISTICAL TESTS OF SOME
    !     WIDELY USED AND RECENTLY PROPOSED UNIFORM RANDOM NUMBER
    !     GENERATORS. NPS55LW73111A, NAVAL POSTGRADUATE SCHOOL, MONTEREY
    !     CALIFORNIA, NOV. 1973.

    !     THE CODE WAS WRITTEN BY N.L. CROOKSTON, FORESTRY SCIENCES LAB,
    !     OCT 1982, FROM THE ALGORITHM PUBLISHED IN THE IMSL MANUAL AND
    !     TESTED BY COMPAIRING THE FIRST 10000 DRAWS FORM THIS VERSION AND
    !     AND THE GENERATOR 'GGUBS' IN THE 1981 EDITION OF IMSL.

    ! Variables
    real, intent(out) :: SEL
    real, intent(inout) :: SEED
    logical, intent(in) :: LSET
    ESS1 = DMOD(16807D0*ESS0,2147483647D0)
    SEL = real(ESS1/2147483648D0)
    ESS0 = ESS1
    return

    !     YOU MAY RESEED THE GENERATOR BY SUPPLYING AN ODD NUMBER OF TYPE
    !     REAL WITH LSET=TRUE; IF LSET=FALSE, A CALL TO ESRNSD WILL
    !     CAUSE THE RANDOM NUMBER GENERATOR TO START OVER.

    entry ESRNSD (LSET,SEED)
    if (LSET) goto 10
    SEED = ESSS
    ESS0 = SEED
    return
    10 continue
    if (AMOD(SEED,2.0).eq.0.) SEED = SEED+1
    ESS0 = SEED
    return
  end subroutine ESRANN

end module ESRANN_MOD
