!==========================================!
!   Generate reproducible random numbers   !
!==========================================!
! BASE $Id$
! Checked home of RANN and its ENTRY points (MOD08a). The group moves intact:
! RANSED, RANNGET and RANNPUT stay ENTRY points of RANN and share its module
! state. Internal callers import these names, so the compiler checks their
! arguments and, through BACHLO_MOD's UNIFORM_DRAW, every use of RANN as a
! procedure argument; base/rann.f90 keeps the legacy external symbols.
module RANN_MOD
  implicit none
  private
  public :: RANN, RANSED, RANNGET, RANNPUT
  public :: S0, SS, RSEED

  ! Variant BLKDAT supplies the starting state. RANSED uses SS to restart
  ! the stream, and the stand serializers read and write S0 as two real words.
  double precision :: S0,S1
  real    :: SS,RSEED(2)
  equivalence (RSEED,S0)

contains

  subroutine RANN(SEL)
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
    ! RANNGET writes PASSS0 and RANNPUT reads it, so it has no single intent.
    double precision :: PASSS0
    logical, intent(in) :: LSET
    S1 = DMOD(16807D0*S0,2147483647D0)
    SEL = real(S1/2147483648D0)
    S0 = S1
    return

    !     YOU MAY RESEED THE GENERATOR BY SUPPLYING AN ODD NUMBER OF TYPE
    !     REAL WITH LSET=TRUE; IF LSET=FALSE, A CALL TO RANSED WILL
    !     CAUSE THE RANDOM NUMBER GENERATOR TO START OVER.

    entry RANSED (LSET,SEED)
    if (LSET) goto 10
    SEED = SS
    S0 = SEED
    return
    10 continue
    if (AMOD(SEED,2.0).eq.0.) SEED = SEED+1
    SS = SEED
    S0 = SEED
    return

    entry RANNGET (PASSS0)
    PASSS0 = S0
    return

    entry RANNPUT (PASSS0)
    S0 = PASSS0
    return
  end subroutine RANN

end module RANN_MOD
