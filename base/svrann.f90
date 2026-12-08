!=================================!
!   Stand visualization: SVRANN   !
!=================================!
! BASE $Id$
! Checked home of SVRANN and its ENTRY points (MOD08a). The group moves intact:
! SVRANNGET and SVRANNPUT stay ENTRY points of SVRANN and share its
! SVRCOM state. Internal callers import these names, so the compiler checks
! their arguments and, through BACHLO_MOD's UNIFORM_DRAW, every use of SVRANN
! as a procedure argument; base/svrann.f90 keeps the legacy external symbols.
module SVRANN_MOD
  implicit none
  private
  public :: SVRANN, SVRANNGET, SVRANNPUT

contains

  subroutine SVRANN(SEL)
    use SVS_STATE_MOD, only: SVS0, SVS1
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

    ! Common blocks

    ! SVRANNGET writes PASSS0 and SVRANNPUT reads it, so it has no single intent.
    double precision :: PASSS0
    ! Variables
    real, intent(out) :: SEL
    SVS1 = DMOD(16807D0*SVS0,2147483647D0)
    SEL = real(SVS1/2147483648D0)
    SVS0 = SVS1
    return

    entry SVRANNGET (PASSS0)
    PASSS0 = SVS0
    return

    entry SVRANNPUT (PASSS0)
    SVS0 = PASSS0
    return
  end subroutine SVRANN

end module SVRANN_MOD
