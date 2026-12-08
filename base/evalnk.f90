!==================================!
!   Find linked event activities   !
!==================================!
! BASE $Id$
! Checked home of EVALNK (MOD11b). Internal callers import it from this
! module, so the compiler checks their arguments; base/evalnk.f90 keeps the
! legacy external procedure.
module EVALNK_MOD
  implicit none
  private
  public :: EVALNK

contains

  subroutine EVALNK (JOSTND,IEN,IALNK)
    use ERRGRO_MOD, only: ERRGRO
    use OPCOM_MOD, only: IEVA, IEVACT
    implicit none

    !     CALLED FROM EVMON:  FOR A GIVEN EVENT, IEN, FINDS A
    !     POINTER, IALNK, TO THE FIRST ACTIVITY GROUP (ROW IN IEVACT)
    !     THAT CORRESPONDS TO THE EVENT.

    !     EVENT MONITOR ROUTINE - NL CROOKSTON - JAN 1987 - MOSCOW, ID

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    integer :: IALNK,IEN,JOSTND,N,I

    !     FIND THE EVENT IN THE EVENT/ACTIVITY LINKAGE ARRAY.

    N = IEVA-1
    do I = IEN,N
       IALNK = I
       if (IEVACT(IALNK,1).eq.IEN) goto 20
       10 continue
    end do

    !     IF THE LOOP EXITS, THE PROGRAM CAN'T LINK THE EVENT TO AN
    !     ACTIVITY GROUP.

    write (JOSTND,11) IEVA,IEN,(IEVACT(I,1),I = 1,N)
    11 format (/' IEVA,IEN,IEVACT(1 TO IEVA-1,1)='/10(1X,15I6))
    call ERRGRO (.true.,18)
    IALNK = 0
    20 continue
    return
  end subroutine EVALNK

end module EVALNK_MOD
