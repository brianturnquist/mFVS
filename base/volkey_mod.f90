!================================================!
!   Read volume standards and equation options   !
!================================================!
! BASE $Id$
! Checked home of VOLKEY (MOD13c). Internal callers import it from this module,
! so the compiler checks its arguments; base/volkey.f90 keeps the legacy
! external procedure.
module VOLKEY_MOD
  implicit none
  private
  public :: VOLKEY

contains

  subroutine VOLKEY(DEBUG)
    use VARCFG_MOD, only: CFG_MAXSP
    use OPFIND_MOD, only: OPFIND, OPGET, OPDEL1, OPDONE
    use COEFFS_MOD, only: BFDEFT, CFDEFT
    use VOLSTD_MOD, only: BFMIND, BFSTMP, BFTOPD
    use CONTRL_MOD, only: LFIANVB, ICYC, JOSTND, ISPGRP, IY
    implicit none

    !  THIS SUBROUTINE PROCESSES THE KEYWORDS USED TO MODIFY VOLUME
    !  STANDARDS AND EQUATIONS.

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    logical :: DEBUG
    integer :: MYACTS(2)
    real    :: PRMS(10)
    integer :: NTODO,I,NP,IACTK,KDT,INUM,ISPC,IGRP,IULIM,IG,IGSP,J

    !  INITIALIZE ACTIVITY VECTORS.
    !    215 = MCDEFECT
    !    216 = BFDEFECT
    !  VOLUME AND BFVOLUME ARE NOT SCHEDULED; INITRE APPLIES THEM WHEN
    !  THE KEYWORDS ARE READ.

    data MYACTS/215,216/

    !  IF CYCLE EQUAL ZERO, THEN THIS STUFF "CAN NOT" BE DONE.

    if (ICYC.eq.0) go to 9960

    !  DETERMINE IF VOLUME STANDARDS CHANGE THIS CYCLE.

    call OPFIND(2,MYACTS,NTODO)
    if (NTODO.le.0) go to 9960
    do I = 1,NTODO
       call OPGET(I,12,KDT,IACTK,NP,PRMS)

       !  IF THE PARAMETER COUNT IS TOO LOW, DELETE THE ACTIVITY.

       if (NP.lt.6) then
          call OPDEL1 (I)
          goto 7
       end if
       INUM = 217-IACTK
       go to (9925,9935),INUM

       !  CHANGE DEFECT STANDARDS FOR BOARD FOOT VOLUME. ADJUSTMENTS ARE
       !  BASED ON LINE SEGMENT DATA.
       !  BFDEFECT KEYWORD.

       9925 continue
       call OPDONE(I,IY(ICYC))
       ISPC = IFIX(PRMS(1))
       if (ISPC .lt. 0) then
          IGRP = -ISPC
          IULIM = ISPGRP(IGRP,1)+1
          do IG = 2,IULIM
             IGSP = ISPGRP(IGRP,IG)
             BFDEFT(2,IGSP) = PRMS(2)
             BFDEFT(3,IGSP) = PRMS(3)
             BFDEFT(4,IGSP) = PRMS(4)
             BFDEFT(5,IGSP) = PRMS(5)
             BFDEFT(6,IGSP) = PRMS(6)
             BFDEFT(7,IGSP) = PRMS(6)
             BFDEFT(8,IGSP) = PRMS(6)
             BFDEFT(9,IGSP) = PRMS(6)
             9926 continue
          end do
       else if (ISPC .eq. 0) then
          do J = 1,CFG_MAXSP
             BFDEFT(2,J) = PRMS(2)
             BFDEFT(3,J) = PRMS(3)
             BFDEFT(4,J) = PRMS(4)
             BFDEFT(5,J) = PRMS(5)
             BFDEFT(6,J) = PRMS(6)
             BFDEFT(7,J) = PRMS(6)
             BFDEFT(8,J) = PRMS(6)
             BFDEFT(9,J) = PRMS(6)
             9927 continue
          end do
       else
          BFDEFT(2,ISPC) = PRMS(2)
          BFDEFT(3,ISPC) = PRMS(3)
          BFDEFT(4,ISPC) = PRMS(4)
          BFDEFT(5,ISPC) = PRMS(5)
          BFDEFT(6,ISPC) = PRMS(6)
          BFDEFT(7,ISPC) = PRMS(6)
          BFDEFT(8,ISPC) = PRMS(6)
          BFDEFT(9,ISPC) = PRMS(6)
       end if
       go to 7

       !  CHANGE DEFECT STANDARDS FOR CUBIC FOOT VOLUME. ADJUSTMENTS ARE
       !  BASED ON SEGMENTED LINED DATA.
       !  MCDEFECT KEYWORD.

       9935 continue
       if (LFIANVB) go to 7
       call OPDONE(I,IY(ICYC))
       ISPC = IFIX(PRMS(1))
       if (ISPC .lt. 0) then
          IGRP = -ISPC
          IULIM = ISPGRP(IGRP,1)+1
          do IG = 2,IULIM
             IGSP = ISPGRP(IGRP,IG)
             CFDEFT(2,IGSP) = PRMS(2)
             CFDEFT(3,IGSP) = PRMS(3)
             CFDEFT(4,IGSP) = PRMS(4)
             CFDEFT(5,IGSP) = PRMS(5)
             CFDEFT(6,IGSP) = PRMS(6)
             CFDEFT(7,IGSP) = PRMS(6)
             CFDEFT(8,IGSP) = PRMS(6)
             CFDEFT(9,IGSP) = PRMS(6)
             9936 continue
          end do
       else if (ISPC .eq. 0) then
          do J = 1,CFG_MAXSP
             CFDEFT(2,J) = PRMS(2)
             CFDEFT(3,J) = PRMS(3)
             CFDEFT(4,J) = PRMS(4)
             CFDEFT(5,J) = PRMS(5)
             CFDEFT(6,J) = PRMS(6)
             CFDEFT(7,J) = PRMS(6)
             CFDEFT(8,J) = PRMS(6)
             CFDEFT(9,J) = PRMS(6)
             9937 continue
          end do
       else
          CFDEFT(2,ISPC) = PRMS(2)
          CFDEFT(3,ISPC) = PRMS(3)
          CFDEFT(4,ISPC) = PRMS(4)
          CFDEFT(5,ISPC) = PRMS(5)
          CFDEFT(6,ISPC) = PRMS(6)
          CFDEFT(7,ISPC) = PRMS(6)
          CFDEFT(8,ISPC) = PRMS(6)
          CFDEFT(9,ISPC) = PRMS(6)
       end if
       7 continue
    end do

    9960 continue
    if (DEBUG) write(JOSTND,9970) (BFMIND(I),BFTOPD(I),BFSTMP(I), &
         & I,I = 1,CFG_MAXSP)
    9970 format(' BFMIND=',F10.2,' BFTOPD=',F10.2,' BFSTMP=', &
         & F10.2,' SPECIES=',I3)

    return
  end subroutine VOLKEY

end module VOLKEY_MOD
