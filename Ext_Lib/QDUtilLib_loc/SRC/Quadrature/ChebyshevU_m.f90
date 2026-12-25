!===============================================================================
!===============================================================================
!This file is part of QDUtil.
!
!===============================================================================
! MIT License
!
! Copyright (c) 2022 David Lauvergnat
!
! Permission is hereby granted, free of charge, to any person obtaining a copy
! of this software and associated documentation files (the "Software"), to deal
! in the Software without restriction, including without limitation the rights
! to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
! copies of the Software, and to permit persons to whom the Software is
! furnished to do so, subject to the following conditions:
!
! The above copyright notice and this permission notice shall be included in all
! copies or substantial portions of the Software.
!
! THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
! IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
! FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
! AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
! LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
! OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
! SOFTWARE.
!===============================================================================
!===============================================================================
MODULE QDUtil_ChebyshevU_m
  USE QDUtil_NumParameters_m
  IMPLICIT NONE

  PRIVATE

  TYPE ChebyshevU_t
    logical          :: WithWeight = .TRUE. ! when true, the weight is added to the polynomial
    logical          :: ReNorm     = .TRUE. ! renormalization of the basis functions
    logical          :: th         = .TRUE.
  END TYPE ChebyshevU_t
  PUBLIC :: ChebyshevU_t,TabGB_ChebyshevU, ChebyshevU_Quadrature

  INTERFACE TabGB_ChebyshevU
    MODULE PROCEDURE TabGB_ChebyshevU_QDUtil
  END INTERFACE
  INTERFACE TabB_ChebyshevU
    MODULE PROCEDURE TabB_ChebyshevU_QDUtil
  END INTERFACE
  INTERFACE TabB_ChebyshevU_costh
    MODULE PROCEDURE TabB_ChebyshevU_costh_QDUtil
  END INTERFACE
  INTERFACE ChebyshevU_Quadrature
    MODULE PROCEDURE ChebyshevU_Quadrature_QDutil
  END INTERFACE 

CONTAINS

  SUBROUTINE TabGB_ChebyshevU_QDUtil(d0GB,x,WithWeight,th,ReNorm)
    IMPLICIT NONE

    real (kind=Rkind),   intent(inout)        :: d0GB(:,:)
    real (kind=Rkind),   intent(in)           :: x(:)
    logical,             intent(in)           :: WithWeight
    logical,             intent(in)           :: ReNorm
    logical,             intent(in)           :: th

    integer           :: nb,nq
    integer           :: iq
    real (kind=Rkind),   allocatable          :: Rnorm(:)

    nq = size(d0GB,dim=1)
    nb = size(d0GB,dim=2)

    IF (nb < 1) THEN
      write(out_unit,*) 'ERROR in TabGB_ChebyshevU_QDUtil:'
      write(out_unit,*) 'nb < 1',nb
      STOP 'ERROR in TabGB_ChebyshevU_QDUtil: nb<1'
    END IF
    IF (nq /= size(x)) THEN
      write(out_unit,*) 'ERROR in TabGB_ChebyshevU_QDUtil:'
      write(out_unit,*) 'size(x) and nq differ',size(x),nq
      STOP 'ERROR in TabGB_ChebyshevU_QDUtil: size(x) and nq differ'
    END IF

    DO iq=1,nq
      IF (th) THEN
        CALL TabB_ChebyshevU_costh(d0gb(iq,:),x(iq),ReNorm)
      ELSE
        CALL TabB_ChebyshevU(d0gb(iq,:),x(iq),WithWeight,ReNorm)
      END IF
    END DO
    
  END SUBROUTINE TabGB_ChebyshevU_QDUtil

  SUBROUTINE TabB_ChebyshevU_costh_QDUtil(P0n,th,ReNorm)
    IMPLICIT NONE

    real (kind=Rkind),   intent(inout)        :: P0n(:)
    real (kind=Rkind),   intent(in)           :: th
    logical,             intent(in)           :: ReNorm

    integer           :: degree
    integer           :: ib,nb

    nb = size(P0n)
    IF ( degree < 0 ) RETURN

    DO ib=1,nb
      P0n(ib)   = sin(ib*th)
    END DO

    IF (ReNorm) THEN
      P0n = P0n /  sqrt(pi*HALF)
    END IF

  END SUBROUTINE TabB_ChebyshevU_costh_QDUtil
  SUBROUTINE TabB_ChebyshevU_QDUtil(P0n,x,WithWeight,ReNorm)
    IMPLICIT NONE

    real (kind=Rkind),   intent(inout)        :: P0n(:)
    real (kind=Rkind),   intent(in)           :: x
    logical,             intent(in)           :: ReNorm,WithWeight

    integer           :: degree
    integer           :: ib,id,nb

    nb = size(P0n)
    degree = nb-1
    IF ( degree < 0 ) RETURN

    IF (degree == 0) THEN
      P0n(1)   = ONE
    ELSE
      P0n(1:2)   = [ONE,TWO*x]

      DO id=2,degree
        ib = id + 1
        P0n(ib)   = TWO * x * P0n(ib-1) - P0n(ib-2)
      END DO
    END IF

    IF (ReNorm) THEN
      P0n = P0n /  sqrt(pi*HALF)
    END IF
    IF (WithWeight) THEN
      P0n = P0n *  sqrt(sqrt(ONE-x*x))
    END IF

  END SUBROUTINE TabB_ChebyshevU_QDUtil

  SUBROUTINE ChebyshevU_Quadrature_QDutil(x,w,nq,ChebyshevU,err)
    IMPLICIT NONE

    real (kind=Rkind), allocatable,  intent(inout) :: x(:),w(:)
    integer,                         intent(in)    :: nq
    TYPE(ChebyshevU_t),              intent(in)    :: ChebyshevU
    integer,                         intent(inout) :: err

    integer           :: i
    real (kind=Rkind) :: dth
    real (kind=Rkind), allocatable :: th(:)

    err = 0

    IF (err == 0) THEN
      dth  = pi/(nq+1)
      th   = [(i*dth,i=1,nq)]
      IF (ChebyshevU%th) THEN
        !here x is theta
        x   = th
        w   = [(dth,i=1,nq)]
        !w   = dth * sin(th)/sin(th) 
          ! the 1st sin because the sqrt of weight function is in the basis functions
          ! the 2d sin (1/sin) because the volume element is sin_th dth
              
      ELSE
        x   = cos(th)
        IF (ChebyshevU%WithWeight) THEN
          w   = dth * sin(th)
        ELSE
          w   = dth * sin(th)**2
        END IF
      END IF
    END IF

  END SUBROUTINE ChebyshevU_Quadrature_QDutil

END MODULE QDUtil_ChebyshevU_m
