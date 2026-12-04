!========================!
!   Add new activities   !
!========================!
! BASE $Id$
! Checked home of OPNEW and OPMODE (MOD13b). Internal callers import them from
! this module, so the compiler checks their arguments; base/opnew.f90 keeps the
! legacy external procedures.
module OPNEW_MOD
  implicit none
  private
  public :: OPNEW, OPMODE

contains

  subroutine OPNEW (KODE,IDT,IACTK,NPRMS,PRMS)
    use DBCHK_MOD, only: DBCHK
    use ERRGRO_MOD, only: ERRGRO
    use OPCOM_MOD, only: LOPEVN, IEPT, IMGL, IMPL, ITOPRM, IACT, IDATE, IOPSRT, PARMS
    use CONTRL_MOD, only: ICYC, JOSTND
    implicit none

    !     OPTION PROCESSING ROUTINE - NL CROOKSTON - JAN 1981 - MOSCOW
    !     MODIFIED AUG 1982 TO STORE ACTIVITIES FOR FUTURE SCHEDULING.

    !     OPNEW IS USED TO ADD USER-SPCEIFED OPTIONS TO THE
    !     ACTIVITY LIST.  IT IS DESIGNED TO BE CALLED DURING
    !     THE INITIAL PROCESSING (FROM INITRE, OR A SIMILAR
    !     ROUTINE) OF THE OPTIONS.  THE ARGUMENTS:

    !     KODE = THE RETURN CODE WHERE:
    !            0   ALL WENT OK,
    !            1   OPTION COULD NOT BE ADDED BECAUSE OPTION ARRAYS
    !                ARE FULL.  A WARNING MESSAGE IS ISSUED VIA ERRGRO.
    !     IDT  = THE DATE, CYCLE, OR A ZERO (ALL CYCLES) CODE TO
    !            INDECATE WHEN THE ACTIVITY IS TO BE IMPLIMENTED.
    !     IACTK= THE ACTIVITY CODE.
    !     NPRMS= THE NUMBER OF PARAMETERS ASSOCIATED WITH THE ACTIVITY.
    !     PRMS = THE PARAMETER LIST.

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    integer :: NPRMS,IACTK,IDT,KODE,IPEND,I,J
    real    :: PRMS(*)
    logical :: LMODE,LDEB

    !     SEE IF WE NEED WRITE DEBUG.

    call DBCHK (LDEB,'OPNEW',5,ICYC)

    !     MAKE SURE THERE IS ROOM IN THE ACTIVITY STORAGE AREAS
    !     TO STORE THE ACTIVITY AND ITS PARAMETERS.

    IPEND = IMPL+NPRMS-1

    if (LDEB) then
       write(JOSTND,*) 'OPNEW: IPEND, IMPL, NPRMS=',IPEND,IMPL,NPRMS
       write(JOSTND,*) 'OPNEW: IMGL, IEPT, ITOPRM=',IMGL,IEPT,ITOPRM
    end if

    if (IMGL .le. IEPT+1 .and. IPEND .le. ITOPRM) goto 10
    KODE = 1
    I = 0
    call ERRGRO (.true.,10)
    goto 50
    10 continue
    KODE = 0

    !     STORE THE ACTIVITY AND THE PARAMETERS; INSURE THAT THE
    !     ACTIVITY IS LISTED AS 'NOT ACCOMPLISHED'.
    !     IF THE ACTIVITY IS TO BE STORED UNTIL AN EVENT OCCURS, THEN:
    !     STORE THE POINTERS IN THE BOTTOM OF IACT.

    I = IMGL
    if (LOPEVN) I = IEPT
    IACT(I,1) = IACTK
    IACT(I,4) = 0
    IACT(I,5) = 0

    !     IF THERE ARE NO PARAMETERS;
    !     THEN: SET PARAMETER POINTERS TO ZERO.

    if (NPRMS .gt. 0) goto 15
    IACT(I,2) = 0
    IACT(I,3) = 0
    IDATE(I) = IDT
    goto 30
    15 continue

    !     ELSE:  STORE THE PARAMETERS, POINTERS, AND DATE.

    IACT(I,2) = IMPL
    IACT(I,3) = IPEND
    IDATE(I) = IDT
    do J = IMPL,IPEND
       PARMS(J) = PRMS(J-IMPL+1)
       20 continue
    end do
    IMPL = IPEND+1
    30 continue

    !     IF THE ACTIVITY IS BEING STORED FOR SCHEDULING AFTER AN EVENT,
    !     THEN: UPDATE THE VALUE OF IEPT AND RETURN.

    if (.not.LOPEVN) goto 40
    IEPT = IEPT-1
    goto 50
    40 continue

    !     ELSE: STORE THE POINTER IN IOPSRT AND UPDATE IMGL.

    IOPSRT(IMGL) = IMGL
    IMGL = IMGL+1

    !     BRANCH HERE TO EXIT: WRITE DEBUG IF REQUESTED.

    50 continue
    if (LDEB) write (JOSTND,60) IACTK,NPRMS,LOPEVN,IDT,IMPL,IMGL, &
         & I,IPEND,KODE
    60 format (' IN OPNEW: IACTK=',I4,' NPRMS=',I3,' LOPEVN=',L2, &
         & ' IDT=',I4,' IMPL=',I5,' IMGL=',I5,' I=',I5, &
         & ' IPEND=',I5,' KODE=',I2)
    return

    entry OPMODE (LMODE)

    !     RETURNS THE MODE THAT OPTIONS ARE BEING STORED.

    !     LMODE = TRUE IF OPTIONS FOLLOW AN EVENT AND FALSE
    !             IF OPTIONS ARE BEING PROCESSED NORMALLY.

    LMODE = LOPEVN
    return
  end subroutine OPNEW

end module OPNEW_MOD
