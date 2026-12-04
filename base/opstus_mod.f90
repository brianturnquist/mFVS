!=====================================!
!   Check scheduled activity status   !
!=====================================!
! BASE $Id$
! Checked home of OPSTUS and OPEVAC (MOD13b). Internal callers import them from
! this module, so the compiler checks their arguments; base/opstus.f90 keeps
! the legacy external procedures.
module OPSTUS_MOD
  implicit none
  private
  public :: OPSTUS, OPEVAC

contains

  subroutine OPSTUS(IACTK,IYR1,IYR2,ISQNUM, &
       & NTIMES,IDT,NPRMS,ISTAT,KODE)
    use OPCOM_MOD, only: MAXACT, IEPT, IMGL, IACT, IDATE, IOPSRT
    implicit none

    !     OPSTUS IS USED TO CHECK THE STATUS OF AN ACTIVITY.  THE
    !     USEFULNESS OF THE ROUTINE LIES IN ITS ABILITY TO FIND OUT IF
    !     AS ACTIVITY HAS BEEN ACCOMPLISHED, DELETED, OR AWAITS
    !     ACCOMPLISHMENT WITHOUT TAKING ANY ACTION TO CHANGE ITS
    !     STATUS.  NOTE THAT THE SEARCHING LOGIC USED BY THIS ROUTINE
    !     IS THE SAME AS THAT USED IN OPGET2 EXCEPT THAT DELETED AND
    !     ACCOMPLISHED ACTIVITIES COUNT AS "FINDS"; ACTIVITIES WITH
    !     THESE STATUS CODES ARE IGNORED BY OPGET2 AND THEREFORE THE
    !     VALUE OF ISQNUM CAN HAVE A DIFFERENT EFFECT WHEN USED WITH
    !     THE TWO DIFFERENT ROUTINES.  THE ARGUMENTS:

    !     IACTK, IYR1, IYR2, ISQNUM, IDT, AND KODE ARE THE SAME
    !     AS UNDER OPGET2.
    !     NTIMES= THE NUMBER OF TIMES THE ACTIVITY EXISTS WITHIN THE
    !             THE RANGE OF DATES.
    !     NPRMS = THE NUMBER OF PARAMETERS FOR THE ACTIVITY MEETING THE
    !             SEARCH RESTRICTIONS (IYR1,IYR2, & ISQNUM).
    !     ISTAT = THE STATUS OF THE ACTIVITY MEETING THE SEARCH
    !             RESTRICTIONS; WHERE:
    !             0  IMPLIES THAT THE ACTIVITY IS AWAITING ACCOMPLISHMENT
    !             -1 IMPLIES THAT THE ACTIVITY HAS BEEN DELETED, AND
    !             >0 IMPLIES THAT THE ACTIVITY WAS ACCOMPLISHED ON
    !                ON DATE ISTAT.

    !     ***** AND ENTRY POINT IN OPSTUS *****

    !     ENTRY OPEVAC (IACTK,NTIMES)

    !     COUNTS UP THE NUMBER OF TIMES (NTIMES) THAT AN ACTIVITY (IACTK)
    !     HAS BEEN SET UP TO OCCUR AFTER AN EVENT.

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    integer :: KODE,ISTAT,NPRMS,IDT,NTIMES,ISQNUM,IYR1,IACTK
    integer :: IFIND,I2,II,I,ID,J1,J2,NACT,IYR2

    !     PREFORM THE SEARCH FOR THE ACTIVITY IN ASSENDING DATE ORDER.

    KODE = 0
    IFIND = 0
    NTIMES = 0
    I2 = IMGL-1
    do II = 1,I2
       I = IOPSRT(II)
       ID = IDATE(I)
       if (ID.lt.IYR1 .or. ID.gt.IYR2 .or. IACTK.ne.IACT(I,1)) goto 40
       NTIMES = NTIMES+1
       if (ISQNUM.gt.0) goto 30
       IFIND = I
       goto 40
       30 continue
       if (ISQNUM.ne.NTIMES) goto 40
       IFIND = I
       40 continue
    end do
    if (IFIND.gt.0) goto 60
    KODE = 1
    return

    !     THE SEARCH IS COMPLETE. LOAD THE REST OF THE OPTION INFORMATION.

    60 continue
    IDT = IDATE(IFIND)
    NPRMS = 0
    J1 = IACT(IFIND,2)
    if (J1.gt.0) goto 75
    goto 76
    75 continue
    J2 = IACT(IFIND,3)
    NPRMS = J2-J1+1
    76 continue
    ISTAT = IACT(IFIND,4)
    return

    entry OPEVAC (IACTK,NTIMES)

    NTIMES = 0

    !     IEPT POINTS TO THE NEXT AVAILABLE PLACE TO STORE ACTIVITIES THAT
    !     FOLLOW AN EVENT.  IF IEPT IS GE MAXACT, NO ACTIVITIES HAVE BEEN
    !     STORED THAT FOLLOW AN EVENT.

    if (IEPT.ge.MAXACT) return
    NACT = IEPT+1
    do I = NACT,MAXACT
       if (IACTK.eq.IACT(I,1)) NTIMES = NTIMES+1
       90 continue
    end do
    return
  end subroutine OPSTUS

end module OPSTUS_MOD
