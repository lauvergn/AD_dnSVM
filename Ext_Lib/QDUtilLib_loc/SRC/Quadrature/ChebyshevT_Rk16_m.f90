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
MODULE QDUtil_ChebyshevT_Rk16_m
#ifndef __WITHRK16
#define __WITHRK16 1
#endif
#if __WITHRK16 == 1
  USE QDUtil_NumParameters_m, ONLY : out_unit, Rk16, pi => pi_Rk16
  IMPLICIT NONE

  PRIVATE

  real(kind=Rk16), parameter :: ONE       = 1._Rk16
  real(kind=Rk16), parameter :: TWO       = 2._Rk16
  real(kind=Rk16), parameter :: HALF      = 0.5_Rk16

  TYPE ChebyshevT_Rk16_t
    logical          :: WithWeight = .TRUE. ! when true, the weight is added to the polynomial
    logical          :: ReNorm     = .TRUE. ! renormalization of the basis functions
    logical          :: th         = .FALSE.
  END TYPE ChebyshevT_Rk16_t
  PUBLIC :: ChebyshevT_Rk16_t,TabGB_ChebyshevT, ChebyshevT_Quadrature

  INTERFACE TabGB_ChebyshevT
    MODULE PROCEDURE TabGB_ChebyshevT_Rk16_QDUtil
  END INTERFACE
  INTERFACE TabB_ChebyshevT
    MODULE PROCEDURE TabB_ChebyshevT_Rk16_QDUtil
  END INTERFACE
  INTERFACE TabB_ChebyshevT_costh
    MODULE PROCEDURE TabB_ChebyshevT_costh_Rk16_QDUtil
  END INTERFACE
  INTERFACE ChebyshevT_Quadrature
    MODULE PROCEDURE ChebyshevT_Quadrature_Rk16_QDutil
  END INTERFACE 

CONTAINS

  SUBROUTINE TabGB_ChebyshevT_Rk16_QDUtil(d0GB,x,WithWeight,th,ReNorm)
    IMPLICIT NONE

    real (kind=Rk16),    intent(inout)        :: d0GB(:,:)
    real (kind=Rk16),    intent(in)           :: x(:)
    logical,             intent(in)           :: WithWeight
    logical,             intent(in)           :: ReNorm
    logical,             intent(in)           :: th

    integer           :: nb,nq
    integer           :: iq

    nq = size(d0GB,dim=1)
    nb = size(d0GB,dim=2)

    IF (nb < 1) THEN
      write(out_unit,*) 'ERROR in TabGB_ChebyshevT_Rk16_QDUtil:'
      write(out_unit,*) 'nb < 1',nb
      STOP 'ERROR in TabGB_ChebyshevT_Rk16_QDUtil: nb<1'
    END IF
    IF (nq /= size(x)) THEN
      write(out_unit,*) 'ERROR in TabGB_ChebyshevT_Rk16_QDUtil:'
      write(out_unit,*) 'size(x) and nq differ',size(x),nq
      STOP 'ERROR in TabGB_ChebyshevT_Rk16_QDUtil: size(x) and nq differ'
    END IF

    DO iq=1,nq
      IF (th) THEN
        CALL TabB_ChebyshevT_costh(d0gb(iq,:),x(iq),ReNorm)
      ELSE
        CALL TabB_ChebyshevT(d0gb(iq,:),x(iq),WithWeight,ReNorm)
      END IF
    END DO
    
  END SUBROUTINE TabGB_ChebyshevT_Rk16_QDUtil

  SUBROUTINE TabB_ChebyshevT_costh_Rk16_QDUtil(P0n,th,ReNorm)
    IMPLICIT NONE

    real (kind=Rk16),    intent(inout)        :: P0n(:)
    real (kind=Rk16),    intent(in)           :: th
    logical,             intent(in)           :: ReNorm

    integer           :: degree
    integer           :: ib,id,nb
    real (kind=Rk16),   allocatable          :: Rnorm(:)


    nb = size(P0n)
    degree = nb-1
    IF ( degree < 0 ) RETURN

    allocate(Rnorm(nb))
    Rnorm(:) = pi*HALF

    DO id=0,degree
      ib = id + 1
      P0n(ib)   = cos(id*th)
    END DO
    Rnorm(1) = pi

    IF (ReNorm) THEN
      P0n = P0n /  sqrt(Rnorm)
    END IF

  END SUBROUTINE TabB_ChebyshevT_costh_Rk16_QDUtil
  SUBROUTINE TabB_ChebyshevT_Rk16_QDUtil(P0n,x,WithWeight,ReNorm)
    IMPLICIT NONE

    real (kind=Rk16),   intent(inout)        :: P0n(:)
    real (kind=Rk16),   intent(in)           :: x
    logical,            intent(in)           :: ReNorm,WithWeight

    integer           :: degree
    integer           :: ib,id,nb
    real (kind=Rk16),   allocatable          :: Rnorm(:)

    nb = size(P0n)
    degree = nb-1
    IF ( degree < 0 ) RETURN

    allocate(Rnorm(nb))

    IF (degree == 0) THEN
      P0n(1)   = ONE
      Rnorm(1) = pi
    ELSE
      P0n(1:2)   = [ONE,x]
      Rnorm(1:2) = pi*[ONE,HALF]

      DO id=2,degree
        ib = id + 1
        Rnorm(ib) = pi*HALF
        P0n(ib)   = TWO * x * P0n(ib-1) - P0n(ib-2)
      END DO
    END IF

    IF (ReNorm) THEN
      P0n = P0n /  sqrt(Rnorm)
    END IF
    IF (WithWeight) THEN
      P0n = P0n /  sqrt(sqrt(ONE-x*x))
    END IF

  END SUBROUTINE TabB_ChebyshevT_Rk16_QDUtil

  SUBROUTINE ChebyshevT_Quadrature_Rk16_QDutil(x,w,nq,ChebyshevT_Rk16,err)
    IMPLICIT NONE

    real (kind=Rk16), allocatable,  intent(inout) :: x(:),w(:)
    integer,                        intent(in)    :: nq
    TYPE(ChebyshevT_Rk16_t),        intent(in)    :: ChebyshevT_Rk16
    integer,                        intent(inout) :: err

    integer           :: i
    real (kind=Rk16) :: dx

    err = 0

    IF (err == 0) THEN
      dx  = pi/nq
      IF (ChebyshevT_Rk16%th) THEN
        x   = [((i-HALF)*dx,i=1,nq)]
      ELSE
        x   = [(cos((i-HALF)*dx),i=1,nq)]
      END IF
      IF (ChebyshevT_Rk16%WithWeight) THEN
        w   = dx * sqrt(ONE-x*x)
      ELSE
        w   = [(dx,i=1,nq)]
      END IF
    END IF

  END SUBROUTINE ChebyshevT_Quadrature_Rk16_QDutil
#endif
END MODULE QDUtil_ChebyshevT_Rk16_m
