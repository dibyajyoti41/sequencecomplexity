c        IMPLICIT REAL*8(A-H,O-Z)

        INTEGER::SITE(100,100),C(0:30),STEP,I1,J1,cc(10),b,a1,dd
        INTEGER::dd1,dd2,as1(20),as2(20)
        INTEGER::bs1(20),bs2(20)
        INTEGER::os1(20),os2(20)
        INTEGER::cs1(20),cs2(20)
        INTEGER::ds1(20),ds2(20)
        DOUBLE PRECISION::CF2(0:32,0:32,0:20,0:20,0:24)
        DOUBLE PRECISION::CF5(0:32,0:32,0:20,0:20,0:24)
        DOUBLE PRECISION::CF3(0:32,0:32,0:20,0:20,0:24)
        DOUBLE PRECISION::CF6(0:32,0:32,0:20,0:20,0:24)
        DOUBLE PRECISION::CF7(0:32,0:32,0:20,0:20,0:24)
        DOUBLE PRECISION::CF8(0:32,0:32,0:20,0:20,0:24)
        DOUBLE PRECISION::CF9(0:32,0:32,0:20,0:20,0:24)
        DOUBLE PRECISION::CF10(0:32,0:32,0:20,0:20,0:24)
        DOUBLE PRECISION::CF1(0:32,0:32,0:20,0:20,0:24)
        DOUBLE PRECISION::CF0(0:32,0:32,0:20,0:20,0:24)
        DIMENSION::IX(100),IY(100)
        integer iii,k1,k2,u
        character(40)::file

        LENG=17
        dd=0
c--------------------------------------------------------------
        STEP=0
        COUNT=0.0D+00
        cf5=0
        cf2=0
        cf3=0
        cf6=0
        cf7=0
        cf8=0
        cf9=0
        cf10=0
        cf0=0
        cf1=0
c------------------------------------------------------------------
        OPEN(57,FILE='p205a2b2l17p5951n144np.dat',STATUS='UNKNOWN')
        OPEN(58,FILE='p205a2b2l17p5951n144cm.dat',STATUS='UNKNOWN')
        OPEN(59,FILE='p205a3b3l17p5951n144np.dat',STATUS='UNKNOWN')
        OPEN(60,FILE='p205a3b3l17p5951n144cm.dat',STATUS='UNKNOWN')
        OPEN(61,FILE='p205a6b6l17p5951n144np.dat',STATUS='UNKNOWN')
        OPEN(62,FILE='p205a6b6l17p5951n144cm.dat',STATUS='UNKNOWN')
        OPEN(63,FILE='p205a9b9l17p5951n144np.dat',STATUS='UNKNOWN')
        OPEN(64,FILE='p205a9b9l17p5951n144cm.dat',STATUS='UNKNOWN')
        OPEN(65,FILE='p205a1b1l17p5951n144np.dat',STATUS='UNKNOWN')
        OPEN(66,FILE='p205a1b1l17p5951n144cm.dat',STATUS='UNKNOWN')

        DO 5 II1=36,80
        DO 5 JJ1=36,80
5       SITE(II1,JJ1)=0

!!@@@@@@@@@@@@@@@@@AABB@@@@@@@@@@@@@@@@@@@@@@@
!polymer 1 is of ababab and polymer 2 is of bababa #H_{2}=1.0, this sequence is
!not included in publication as it has intrinsic limitation in lattice (can not
!make intra-specific contacts)
        os1(1)=11
        os1(2)=12
        os1(3)=11
        os1(4)=12
        os1(5)=11
        os1(6)=12
        os1(7)=11
        os1(8)=12
        os1(9)=11
        os1(10)=12
        os1(11)=11
        os1(12)=12
        os1(13)=11
        os1(14)=12
        os1(15)=11
        os1(16)=12
        os1(17)=11
        os1(18)=12
        os1(19)=11
        os1(20)=12

        os2(1)=12
        os2(2)=11
        os2(3)=12
        os2(4)=11
        os2(5)=12
        os2(6)=11
        os2(7)=12
        os2(8)=11
        os2(9)=12
        os2(10)=11
        os2(11)=12
        os2(12)=11
        os2(13)=12
        os2(14)=11
        os2(15)=12
        os2(16)=11
        os2(17)=12
        os2(18)=11
        os2(19)=12
        os2(20)=11
!-------------------------------------------

!polymer 1 is of aabbaa and polymer 2 is of bbaabb!H_{2}=1.99, unbalanced
!sequence
        as1(1)=11
        as1(2)=11
        as1(3)=12
        as1(4)=12
        as1(5)=11
        as1(6)=11
        as1(7)=12
        as1(8)=12
        as1(9)=11
        as1(10)=11
        as1(11)=12
        as1(12)=12
        as1(13)=11
        as1(14)=11
        as1(15)=12
        as1(16)=12
        as1(17)=11
        as1(18)=11
        as1(19)=12
        as1(20)=12

        as2(1)=12
        as2(2)=12
        as2(3)=11
        as2(4)=11
        as2(5)=12
        as2(6)=12
        as2(7)=11
        as2(8)=11
        as2(9)=12
        as2(10)=12
        as2(11)=11
        as2(12)=11
        as2(13)=12
        as2(14)=12
        as2(15)=11
        as2(16)=11
        as2(17)=12
        as2(18)=12
        as2(19)=11
        as2(20)=11
!-------------------------------------------
!!@@@@@@@@@@@@@@@@@AABB@@@@@@@@@@@@@@@@@@@@@@@
!polymer 1 is of aaabbb and polymer 2 is of bbbaaa%H_{2}=1.86
        bs1(1)=11
        bs1(2)=11
        bs1(3)=11
        bs1(4)=12
        bs1(5)=12
        bs1(6)=12
        bs1(7)=11
        bs1(8)=11
        bs1(9)=11
        bs1(10)=12
        bs1(11)=12
        bs1(12)=12
        bs1(13)=11
        bs1(14)=11
        bs1(15)=11
        bs1(16)=12
        bs1(17)=12
        bs1(18)=12
        bs1(19)=11
        bs1(20)=11

        bs2(1)=12
        bs2(2)=12
        bs2(3)=12
        bs2(4)=11
        bs2(5)=11
        bs2(6)=11
        bs2(7)=12
        bs2(8)=12
        bs2(9)=12
        bs2(10)=11
        bs2(11)=11
        bs2(12)=11
        bs2(13)=12
        bs2(14)=12
        bs2(15)=12
        bs2(16)=11
        bs2(17)=11
        bs2(18)=11
        bs2(19)=12
        bs2(20)=12
!-------------------------------------------
!polymer 1 is of a6b6 and polymer 2 is of b6a6%%H_{2}=1.45
        cs1(1)=11
        cs1(2)=11
        cs1(3)=11
        cs1(4)=11
        cs1(5)=11
        cs1(6)=11
        cs1(7)=12
        cs1(8)=12
        cs1(9)=12
        cs1(10)=12
        cs1(11)=12
        cs1(12)=12
        cs1(13)=11
        cs1(14)=11
        cs1(15)=11
        cs1(16)=11
        cs1(17)=11
        cs1(18)=11
        cs1(19)=11
        cs1(20)=11

        cs2(1)=12
        cs2(2)=12
        cs2(3)=12
        cs2(4)=12
        cs2(5)=12
        cs2(6)=12
        cs2(7)=11
        cs2(8)=11
        cs2(9)=11
        cs2(10)=11
        cs2(11)=11
        cs2(12)=11
        cs2(13)=12
        cs2(14)=12
        cs2(15)=12
        cs2(16)=12
        cs2(17)=12
        cs2(18)=12
        cs2(19)=12
        cs2(20)=12
!-------------------------------------------
!polymer 1 is of a9b9 and polymer 2 is of b9a9%%H_{2}=1.26
        ds1(1)=11
        ds1(2)=11
        ds1(3)=11
        ds1(4)=11
        ds1(5)=11
        ds1(6)=11
        ds1(7)=11
        ds1(8)=11
        ds1(9)=11
        ds1(10)=12
        ds1(11)=12
        ds1(12)=12
        ds1(13)=12
        ds1(14)=12
        ds1(15)=12
        ds1(16)=12
        ds1(17)=12
        ds1(18)=12
        ds1(19)=11
        ds1(20)=11

        ds2(1)=12
        ds2(2)=12
        ds2(3)=12
        ds2(4)=12
        ds2(5)=12
        ds2(6)=12
        ds2(7)=12
        ds2(8)=12
        ds2(9)=12
        ds2(10)=11
        ds2(11)=11
        ds2(12)=11
        ds2(13)=11
        ds2(14)=11
        ds2(15)=11
        ds2(16)=11
        ds2(17)=11
        ds2(18)=11
        ds2(19)=12
        ds2(20)=12
!-------------------------------------------
!%%%%%%%%%%%confinement S_{B}%%%%%%%%%%%%%%%%%%%%%%%%%%%%
        wl1=49            
        wl2=70
        lg1=21
        do i=0,lg1
        site(wl1+i,wl1)=1
        site(wl1+i,55)=1
        end do

        wl3=49
        wl4=70
        lg2=6
        do i=0,lg2
        site(wl3,wl3+i)=1
        site(wl4,wl3+i)=1
        end do

!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
!one of the origin-pair within S_{B}
        a21=51
        a22=52

        a11=59
        a12=52
!pastehere1
        IX(1)=a11
        IY(1)=a12
        site(IX(1),IY(1))=1
        STEP=0
        dd1=IX(1)
        dd2=IY(1)
        I=dd1
        J=dd2
        SITE(I,J)=1

c%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

 10       M=I+1
        IF(SITE(M,J).EQ.1)GO TO 20
        I=I+1
        SITE(I,J)=1
        STEP=STEP+1
        lll=step+1
        IX(lll)=I
        IY(lll)=J
        C(STEP)=1
        IF(STEP.EQ.LENG)GO TO 100
        GO TO 10

 20       M=J+1
        IF(SITE(I,M).EQ.1)GO TO 30
        J=J+1
        SITE(I,J)=1
        STEP=STEP+1
        lll=STEP+1
        IX(lll)=I
        IY(lll)=J
        C(STEP)=2
        IF(STEP.EQ.LENG)GO TO 100
        GO TO 10

 30       M=I-1
        IF(SITE(M,J).EQ.1)GO TO 40
        I=I-1
        SITE(I,J)=1
        STEP=STEP+1
        lll=STEP+1
        IX(lll)=I
        IY(lll)=J
        C(STEP)=3
        IF(STEP.EQ.LENG)GO TO 100
        GO TO 10

 40       M=J-1
        IF(SITE(I,M).EQ.1)GO TO 200
        J=J-1
        SITE(I,J)=1
        STEP=STEP+1
        lll=STEP+1
        IX(lll)=I
        IY(lll)=J
        C(STEP)=4
        IF(STEP.EQ.LENG)GO TO 100
        GO TO 10
c-v ----------------------------------------------------------------
100     IX(1)=IX(1)
        IF(IX(3).NE.dd1)GO TO 500
!        IF(IY(1).NE.dd2)GO TO 500
c--------------------------------------------------------
       COUNT=COUNT+1.0D+00
        cc(1:10)=c(1:10)
        b=step
       CALL CONE(SITE,IX,IY,STEP,IP,CF2,CF5,CF3,CF6,CF7,CF8,
     &CF9,CF10,CF0,CF1,dd,leng,as1,as2,bs1,bs2,cs1,cs2,ds1,ds2,os1,os2)
c%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
        c(1:10)=cc(1:10)
        step=b


        DO 3500 IP=1,LENG
        IF(C(IP).NE.4)GO TO 200
3500    CONTINUE

c%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
        go to 500
c---------------------------------------------------------------------
200     if(STEP.LE.0)goto 500
        GO TO(1,2,3,4),C(STEP)
 1      SITE(I,J)=0
        I=I-1
        STEP=STEP-1
        GO TO 20
 2      SITE(I,J)=0
        J=J-1
        STEP=STEP-1
        GO TO 30
 3      SITE(I,J)=0
        I=I+1
        STEP=STEP-1
        GO TO 40
 4      SITE(I,J)=0
        J=J+1
        STEP=STEP-1
        GO TO 200
 500    CONTINUE
c%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
35      continue
        WRITE(*,*)'Total count = ',COUNT, LENG,dd

c%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
c---------------------------------------------
         DO 785 IRR0=0,32
         DO 785 IRR1=0,32
         DO 785 IRR2=0,20
         DO 785 IRR3=0,20
         DO 785 IRR4=0,24
         IF(CF2(IRR0,IRR1,IRR2,IRR3,IRR4).EQ.0)GO TO 785
         WRITE(57,889)IRR0,IRR1,IRR2,IRR3,IRR4,CF2(IRR0,IRR1,IRR2,
     &IRR3,IRR4)
785      CONTINUE

         DO 786 IRR0=0,32
         DO 786 IRR1=0,32
         DO 786 IRR2=0,20
         DO 786 IRR3=0,20
         DO 786 IRR4=0,24
         IF(CF5(IRR0,IRR1,IRR2,IRR3,IRR4).EQ.0)GO TO 786
         WRITE(58,890)IRR0,IRR1,IRR2,IRR3,IRR4,CF5(IRR0,IRR1,IRR2,IRR3
     &,IRR4)
786      CONTINUE

c---------------------------------------------
         DO 787 IRR0=0,32
         DO 787 IRR1=0,32
         DO 787 IRR2=0,20
         DO 787 IRR3=0,20
         DO 787 IRR4=0,24
         IF(CF3(IRR0,IRR1,IRR2,IRR3,IRR4).EQ.0)GO TO 787
         WRITE(59,891)IRR0,IRR1,IRR2,IRR3,IRR4,CF3(IRR0,IRR1,IRR2,
     &IRR3,IRR4)
787      CONTINUE

         DO 788 IRR0=0,32
         DO 788 IRR1=0,32
         DO 788 IRR2=0,20
         DO 788 IRR3=0,20
         DO 788 IRR4=0,24
         IF(CF6(IRR0,IRR1,IRR2,IRR3,IRR4).EQ.0)GO TO 788
         WRITE(60,892)IRR0,IRR1,IRR2,IRR3,IRR4,CF6(IRR0,IRR1,IRR2,IRR3
     &,IRR4)
788      CONTINUE
c---------------------------------------------
         DO 789 IRR0=0,32
         DO 789 IRR1=0,32
         DO 789 IRR2=0,20
         DO 789 IRR3=0,20
         DO 789 IRR4=0,24
         IF(CF7(IRR0,IRR1,IRR2,IRR3,IRR4).EQ.0)GO TO 789
         WRITE(61,893)IRR0,IRR1,IRR2,IRR3,IRR4,CF7(IRR0,IRR1,IRR2,
     &IRR3,IRR4)
789      CONTINUE

         DO 790 IRR0=0,32
         DO 790 IRR1=0,32
         DO 790 IRR2=0,20
         DO 790 IRR3=0,20
         DO 790 IRR4=0,24
         IF(CF8(IRR0,IRR1,IRR2,IRR3,IRR4).EQ.0)GO TO 790
         WRITE(62,894)IRR0,IRR1,IRR2,IRR3,IRR4,CF8(IRR0,IRR1,IRR2,IRR3
     &,IRR4)
790      CONTINUE
c---------------------------------------------
         DO 791 IRR0=0,32
         DO 791 IRR1=0,32
         DO 791 IRR2=0,20
         DO 791 IRR3=0,20
         DO 791 IRR4=0,24
         IF(CF9(IRR0,IRR1,IRR2,IRR3,IRR4).EQ.0)GO TO 791
         WRITE(63,895)IRR0,IRR1,IRR2,IRR3,IRR4,CF9(IRR0,IRR1,IRR2,
     &IRR3,IRR4)
791      CONTINUE

         DO 792 IRR0=0,32
         DO 792 IRR1=0,32
         DO 792 IRR2=0,20
         DO 792 IRR3=0,20
         DO 792 IRR4=0,24
         IF(CF10(IRR0,IRR1,IRR2,IRR3,IRR4).EQ.0)GO TO 792
         WRITE(64,896)IRR0,IRR1,IRR2,IRR3,IRR4,CF10(IRR0,IRR1,IRR2,IRR3
     &,IRR4)
792      CONTINUE
c-----------------------------------------------
         DO 793 IRR0=0,32
         DO 793 IRR1=0,32
         DO 793 IRR2=0,20
         DO 793 IRR3=0,20
         DO 793 IRR4=0,24
         IF(CF0(IRR0,IRR1,IRR2,IRR3,IRR4).EQ.0)GO TO 793
         WRITE(65,897)IRR0,IRR1,IRR2,IRR3,IRR4,CF0(IRR0,IRR1,IRR2,
     &IRR3,IRR4)
793      CONTINUE

         DO 794 IRR0=0,32
         DO 794 IRR1=0,32
         DO 794 IRR2=0,20
         DO 794 IRR3=0,20
         DO 794 IRR4=0,24
         IF(CF1(IRR0,IRR1,IRR2,IRR3,IRR4).EQ.0)GO TO 794
         WRITE(66,898)IRR0,IRR1,IRR2,IRR3,IRR4,CF1(IRR0,IRR1,IRR2,IRR3
     &,IRR4)
794      CONTINUE


890     FORMAT(I5,2x,I5,2x,I5,2x,I5,2x,I5,2x,f20.4)
889     FORMAT(I5,2x,I5,2x,I5,2x,I5,2x,I5,2x,f20.4)
892     FORMAT(I5,2x,I5,2x,I5,2x,I5,2x,I5,2x,f20.4)
891     FORMAT(I5,2x,I5,2x,I5,2x,I5,2x,I5,2x,f20.4)
894     FORMAT(I5,2x,I5,2x,I5,2x,I5,2x,I5,2x,f20.4)
893     FORMAT(I5,2x,I5,2x,I5,2x,I5,2x,I5,2x,f20.4)
896     FORMAT(I5,2x,I5,2x,I5,2x,I5,2x,I5,2x,f20.4)
895     FORMAT(I5,2x,I5,2x,I5,2x,I5,2x,I5,2x,f20.4)
898     FORMAT(I5,2x,I5,2x,I5,2x,I5,2x,I5,2x,f20.4)
897     FORMAT(I5,2x,I5,2x,I5,2x,I5,2x,I5,2x,f20.4)

111     a11=a11
c%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
!        CLOSE(91)

c%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
        STOP

        END



      SUBROUTINE CONE(SITE1,IXX,IYY,STEP1,IP1,FC2,FC5,FC3,FC6,FC7,FC8,
     &FC9,FC10,FC0,FC1,COUNT1,leng1,sa1,sa2,sb1,sb2,sc1,sc2,sd1,sd2,
     &so1,so2)
        INTEGER SITE1(100,100),C1(0:30),STEP1,L,IP1,LENG1,a
        INTEGER sa1(20),sa2(20)
        INTEGER sb1(20),sb2(20)
        INTEGER sc1(20),sc2(20)
        INTEGER sd1(20),sd2(20)
        INTEGER so1(20),so2(20)
        INTEGER jst,d1,d2
        DIMENSION IXX(100),IYY(100)
        DIMENSION IX1(100),IY1(100)
        DOUBLE PRECISION::FC2(0:32,0:32,0:20,0:20,0:24)
        DOUBLE PRECISION::FC5(0:32,0:32,0:20,0:20,0:24)
        DOUBLE PRECISION::FC3(0:32,0:32,0:20,0:20,0:24)
        DOUBLE PRECISION::FC6(0:32,0:32,0:20,0:20,0:24)
        DOUBLE PRECISION::FC7(0:32,0:32,0:20,0:20,0:24)
        DOUBLE PRECISION::FC8(0:32,0:32,0:20,0:20,0:24)
        DOUBLE PRECISION::FC9(0:32,0:32,0:20,0:20,0:24)
        DOUBLE PRECISION::FC10(0:32,0:32,0:20,0:20,0:24)
        DOUBLE PRECISION::FC0(0:32,0:32,0:20,0:20,0:24)
        DOUBLE PRECISION::FC1(0:32,0:32,0:20,0:20,0:24)
        INTEGER count1,IDIST1,IDIST2
!!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@generation of
!polymer 2
        a21=51
        a22=52
!pastehere2
	IX1(1)=a21
	IY1(1)=a22
	site1(IX1(1),IY1(1))=1
	STEP1=0

        d1=IX1(1)
        d2=IY1(1)
 
        I=d1
        J=d2
c%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

11      M=I+1
        IF(SITE1(M,J).EQ.1)GO TO 21
        I=I+1
        SITE1(I,J)=1
        STEP1=STEP1+1
        lll=step1+1
        IX1(lll)=I
        IY1(lll)=J
        C1(STEP1)=1
        IF(STEP1.EQ.LENG1)GO TO 101
       GO TO 11

21       M=J+1
        IF(SITE1(I,M).EQ.1)GO TO 31
        J=J+1
        SITE1(I,J)=1
        STEP1=STEP1+1
        lll=STEP1+1
        IX1(lll)=I
        IY1(lll)=J
        C1(STEP1)=2
        IF(STEP1.EQ.LENG1)GO TO 101
        GO TO 11

 31       M=I-1
        IF(SITE1(M,J).EQ.1)GO TO 41
        I=I-1
        SITE1(I,J)=1
        STEP1=STEP1+1
        lll=STEP1+1
        IX1(lll)=I
        IY1(lll)=J
        C1(STEP1)=3
        IF(STEP1.EQ.LENG1)GO TO 101
        GO TO 11
 41     M=J-1
        IF(SITE1(I,M).EQ.1)GO TO 201
        J=J-1
        SITE1(I,J)=1
        STEP1=STEP1+1
        lll=STEP1+1
        IX1(lll)=I
        IY1(lll)=J
        C1(STEP1)=4
        IF(STEP1.EQ.LENG1)GO TO 101
        GO TO 11
101     CONTINUE
c-v ----------------------------------------------------------------
!        IF(IX1(1).NE.d1)GO TO 501
        IF(IY1(3).NE.d2)GO TO 501
c%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
        COUNT1=COUNT1+1.d0
            
c%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
        IEND=int((((IXX(LENG1+1)-IX1(LENG1+1))**2)+((IYY(LENG1+1)-
     &IY1(LENG1+1))**2))**0.5)
        IEND1=int(((IXX(LENG1+1)-IXX(1))**2+(IYY(LENG1+1)-IYY(1)
     &)**2)**0.5)
!        IEND2=int(((IX1(LENG1+1)-IX1(1))**2+(IY1(LENG1+1)-IY1(1)
!     &)**2)**0.5)
c--------------------------------------------------------
        xcm1=0
        xcm2=0
        ycm1=0
        ycm2=0


        IP2=0
        IP1SA1=0
        IP2SA1=0
        IP3SA1=0
        IP6SA1=0
        IP9SA1=0
        DO N=1,LENG1+1
        DO M1=1,LENG1+1
        IDIST=IABS(IXX(N)-IX1(M1))+IABS(IYY(N)-IY1(M1))
        IF(IDIST .EQ.1 )THEN
        IP2=IP2+1
        if (so1(n) .eq. so2(m1)) IP1SA1=IP1SA1+1
        if (sa1(n) .eq. sa2(m1)) IP2SA1=IP2SA1+1 !Mutual contacts for H2=1.99
        if (sb1(n) .eq. sb2(m1)) IP3SA1=IP3SA1+1 !for H2=1.86
        if (sc1(n) .eq. sc2(m1)) IP6SA1=IP6SA1+1 !
        if (sd1(n) .eq. sd2(m1)) IP9SA1=IP9SA1+1 !
        END IF
        END DO

        xcm1=xcm1+(ixx(n)-50)
        xcm2=xcm2+(ix1(n)-50)
        ycm1=ycm1+(iyy(n)-50)
        ycm2=ycm2+(iy1(n)-50)

        END DO

        IP1SAB1=IP2-IP1SA1
        IP2SAB1=IP2-IP2SA1
        IP3SAB1=IP2-IP3SA1
        IP6SAB1=IP2-IP6SA1
        IP9SAB1=IP2-IP9SA1
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
        IQ1=0
        IQ2=0
        I1SA1=0
        I2SA1=0
        I3SA1=0
        I6SA1=0
        I9SA1=0
        DO 116 N=1,LENG1-2
        DO 116 M1=N+3,LENG1+1,2
        ID2=IABS(IXX(N)-IXX(M1))+IABS(IYY(N)-IYY(M1))
        ID3=IABS(IX1(N)-IX1(M1))+IABS(IY1(N)-IY1(M1))
        if(ID2 .EQ.1)then
        IQ1=IQ1+1
        if (so1(n) .eq. so1(m1)) I1SA1=I1SA1+1!self contacts within polymer 1
        if (sa1(n) .eq. sa1(m1)) I2SA1=I2SA1+1
        if (sb1(n) .eq. sb1(m1)) I3SA1=I3SA1+1
        if (sc1(n) .eq. sc1(m1)) I6SA1=I6SA1+1
        if (sd1(n) .eq. sd1(m1)) I9SA1=I9SA1+1
        endif
        if(ID3.EQ.1)then
        IQ2=IQ2+1
        if (so2(n) .eq. so2(m1)) I1SA1=I1SA1+1!self contacts within polymer 2
        if (sa2(n) .eq. sa2(m1)) I2SA1=I2SA1+1
        if (sb2(n) .eq. sb2(m1)) I3SA1=I3SA1+1
        if (sc2(n) .eq. sc2(m1)) I6SA1=I6SA1+1
        if (sd2(n) .eq. sd2(m1)) I9SA1=I9SA1+1
        endif

116     continue
        I1SAB1=IQ1+IQ2-I1SA1 
        I2SAB1=IQ1+IQ2-I2SA1 
        I3SAB1=IQ1+IQ2-I3SA1 
        I6SAB1=IQ1+IQ2-I6SA1 
        I9SAB1=IQ1+IQ2-I9SA1 



        dxcm=abs(xcm1-xcm2)
        dxcm=int(dxcm/(leng1+1))
        dycm=abs(ycm1-ycm2)
        dycm=int(dycm/(leng1+1))

!%%%%%%%%%%%%%%%%configuration generation
        
       FC5(IP2SA1,IP2SAB1,I2SA1,I2SAB1,dxcm)=FC5(IP2SA1,IP2SAB1,
     &I2SA1,I2SAB1,dxcm)+1.0

       FC2(IP2SA1,IP2SAB1,I2SA1,I2SAB1,IEND1)=FC2(IP2SA1,
     &IP2SAB1,I2SA1,I2SAB1,IEND1)+1.0

       FC6(IP3SA1,IP3SAB1,I3SA1,I3SAB1,dxcm)=FC6(IP3SA1,
     &IP3SAB1,I3SA1,I3SAB1,dxcm)+1.0

       FC3(IP3SA1,IP3SAB1,I3SA1,I3SAB1,IEND1)=FC3(IP3SA1,
     &IP3SAB1,I3SA1,I3SAB1,IEND1)+1.0


      FC8(IP6SA1,IP6SAB1,I6SA1,I6SAB1,dxcm)=FC8(IP6SA1,
     &IP6SAB1,I6SA1,I6SAB1,dxcm)+1.0

       FC7(IP6SA1,IP6SAB1,I6SA1,I6SAB1,IEND1)=FC7(IP6SA1,
     &IP6SAB1,I6SA1,I6SAB1,IEND1)+1.0

       FC10(IP9SA1,IP9SAB1,I9SA1,I9SAB1,dxcm)=FC10(IP9SA1,
     &IP9SAB1,I9SA1,I9SAB1,dxcm)+1.0

       FC9(IP9SA1,IP9SAB1,I9SA1,I9SAB1,IEND1)=FC9(IP9SA1,
     &IP9SAB1,I9SA1,I9SAB1,IEND1)+1.0

       FC1(IP1SA1,IP1SAB1,I1SA1,I1SAB1,dxcm)=FC1(IP1SA1,
     &IP1SAB1,I1SA1,I1SAB1,dxcm)+1.0

       FC0(IP1SA1,IP1SAB1,I1SA1,I1SAB1,IEND1)=FC0(IP1SA1,
     &IP1SAB1,I1SA1,I1SAB1,IEND1)+1.0

      
        DO 3501 IP1=1,LENG1

        IF(C1(IP1).NE.4)GO TO 201
3501    CONTINUE

201     if(STEP1.LE. 0)goto 501
        GO TO(1,2,3,4),C1(STEP1)

 1      SITE1(I,J)=0
        I=I-1
        STEP1=STEP1-1

        GO TO 21
 2      SITE1(I,J)=0
        J=J-1
        STEP1=STEP1-1
        GO TO 31
 3      SITE1(I,J)=0
        I=I+1
         STEP1=STEP1-1
        GO TO 41
 4      SITE1(I,J)=0
        J=J+1
        STEP1=STEP1-1
        GO TO 201
 501    CONTINUE
c%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
35      continue


c%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
        RETURN


        END SUBROUTINE CONE

