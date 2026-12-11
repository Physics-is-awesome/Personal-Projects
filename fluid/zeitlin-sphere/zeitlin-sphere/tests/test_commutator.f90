!> Tests of the matrix commutator and of its correspondence with the spherical
!> Poisson bracket:   [T1,T2] -> i hbar {Y1,Y2}   as N -> infinity.
program test_commutator
  use precision
  use constants
  use lie_algebra
  use matrix_operations
  use spherical_harmonics
  use zeitlin_basis
  use test_utils
  implicit none
  real(wp) :: prev_err

  call test_header('continuous spherical harmonics (reference)')
  call t_ylm()
  call test_header('matrix commutator: algebraic properties')
  call t_commutator_algebra(11)
  call test_header('selection rule [T_lm,T_l2m2] supported on diagonal m+m2')
  call t_selection(9)
  call test_header('convergence of matrix commutator to i*hbar*Poisson bracket')
  prev_err = huge(1.0_wp)
  call t_poisson(2,1, 2,-1, [16,32,64,128])
  call t_poisson(3,2, 2,1,  [16,32,64,128])
  call t_poisson(4,1, 5,-3, [16,32,64,128])
  call test_summary('test_commutator')

contains

  subroutine t_ylm()
    integer, parameter :: lm = 8, nq = 24
    real(wp) :: x(nq), w(nq), th, a, da, a2, da2, ap, am, dum, fd, s, errn, errd, errx
    real(wp) :: p(0:lm,0:lm), dp(0:lm,0:lm)
    integer :: l, l2, m, q
    call gauss_legendre(nq, x, w)
    call check_close('Gauss-Legendre: int x^6 dx = 2/7', sum(w*x**6), 2.0_wp/7.0_wp, 1.0e-14_wp)
    ! orthonormality  2 pi int A_lm A_l'm dx = delta
    errn = 0.0_wp
    do m = 0, lm
       do l = m, lm
          do l2 = m, lm
             s = 0.0_wp
             do q = 1, nq
                th = acos(x(q))
                call legendre_normalized(lm, th, p, dp)
                s = s + w(q)*p(l,m)*p(l2,m)
             end do
             s = two_pi*s
             if (l == l2) s = s - 1.0_wp
             errn = max(errn, abs(s))
          end do
       end do
    end do
    call check_small('orthonormality of Y_lm, l<=8', errn, 1.0e-13_wp)
    ! closed forms
    th = 0.7_wp
    call legendre_normalized(lm, th, p, dp)
    call check_close('A_10 = sqrt(3/4pi) cos', p(1,0), sqrt(3.0_wp/four_pi)*cos(th), 1.0e-14_wp)
    call check_close('A_11 = -sqrt(3/8pi) sin', p(1,1), -sqrt(3.0_wp/(2.0_wp*four_pi))*sin(th), 1.0e-14_wp)
    call check_close('A_20 = sqrt(5/16pi)(3cos^2-1)', p(2,0), &
         sqrt(5.0_wp/four_pi)*0.5_wp*(3.0_wp*cos(th)**2-1.0_wp), 1.0e-14_wp)
    ! derivative vs finite differences
    errd = 0.0_wp
    do l = 1, lm
       do m = 0, l
          a = 0.0_wp
          call ylm_amp(lm, th+1.0e-6_wp, l, m, ap, dum)
          call ylm_amp(lm, th-1.0e-6_wp, l, m, am, dum)
          call ylm_amp(lm, th, l, m, a2, da2)
          fd = (ap-am)/2.0e-6_wp
          errd = max(errd, abs(fd-da2))
       end do
    end do
    call check_small('dA_lm/dtheta vs central difference', errd, 5.0e-8_wp)
    errx = 0.0_wp
    call ylm_amp(lm, th, 5, -3, a, da); call ylm_amp(lm, th, 5, 3, a2, da2)
    call check_close('A_l,-m = (-1)^m A_lm', a, -a2, 1.0e-14_wp)
  end subroutine t_ylm

  subroutine t_commutator_algebra(n)
    integer, intent(in) :: n
    complex(wp), allocatable :: a(:,:), b(:,:), c(:,:), d(:,:), e(:,:), f(:,:), ref(:,:)
    real(wp), allocatable :: re(:,:), im(:,:)
    integer :: i
    allocate(a(n,n), b(n,n), c(n,n), d(n,n), e(n,n), f(n,n), ref(n,n), re(n,n), im(n,n))
    call random_number(re); call random_number(im); a = cmplx(re-0.5_wp, im-0.5_wp, wp); call su_project(a)
    call random_number(re); call random_number(im); b = cmplx(re-0.5_wp, im-0.5_wp, wp); call su_project(b)
    call random_number(re); call random_number(im); c = cmplx(re-0.5_wp, im-0.5_wp, wp); call su_project(c)
    call commutator(a, b, d)
    ref = matmul(a,b) - matmul(b,a)
    call check_small('zgemm commutator = AB-BA', frobenius_norm(d-ref), 1.0e-13_wp)
    call check_small('[A,B] skew-Hermitian for A,B in su(N)', skew_hermitian_error(d), 1.0e-13_wp)
    call check_small('[A,B] traceless', trace_error(d), 1.0e-13_wp)
    call commutator(b, a, e)
    call check_small('antisymmetry [A,B]+[B,A]=0', frobenius_norm(d+e), 1.0e-13_wp)
    ! Jacobi: [A,[B,C]] + [B,[C,A]] + [C,[A,B]] = 0
    call commutator(b, c, e); call commutator(a, e, f); ref = f
    call commutator(c, a, e); call commutator(b, e, f); ref = ref + f
    call commutator(a, b, e); call commutator(c, e, f); ref = ref + f
    call check_small('Jacobi identity', frobenius_norm(ref), 1.0e-12_wp)
    do i = 1, n; a(i,i) = a(i,i); end do
  end subroutine t_commutator_algebra

  subroutine t_selection(n)
    integer, intent(in) :: n
    type(zeitlin_basis_t) :: b
    complex(wp), allocatable :: t1(:,:), t2(:,:), c(:,:)
    integer :: i, j
    real(wp) :: off
    allocate(t1(n,n), t2(n,n), c(n,n))
    call basis_init(b, n)
    call basis_dense_T(b, 4, 2, t1); call basis_dense_T(b, 3, -1, t2)
    call commutator(t1, t2, c)
    off = 0.0_wp
    do j = 1, n
       do i = 1, n
          if (i - j /= 1) off = max(off, abs(c(i,j)))
       end do
    end do
    call check_small('[T_42,T_3-1] lives on diagonal m=1', off, 1.0e-14_wp)
    call check_true('[T_42,T_3-1] nonzero', frobenius_norm(c) > 1.0e-3_wp)
  end subroutine t_selection

  !> Compare f_L = (4pi/N) Tr(T_LM^dag [T1,T2]) with i*hbar*c_L, c_L = int Y_LM^* {Y1,Y2} dA.
  subroutine t_poisson(l1, m1, l2, m2, ns)
    integer, intent(in) :: l1, m1, l2, m2, ns(:)
    integer, parameter :: nq = 48
    real(wp) :: x(nq), w(nq), th, a1, d1, a2, d2, aL, dL, cL, err, errprev
    complex(wp) :: f, ref
    type(zeitlin_basis_t) :: b
    complex(wp), allocatable :: t1(:,:), t2(:,:), c(:,:), wlm(:,:)
    integer :: i, n, L, M, q, lm_cont
    character(len=100) :: nm
    M = m1 + m2
    lm_cont = l1 + l2
    call gauss_legendre(nq, x, w)
    errprev = huge(1.0_wp)
    do i = 1, size(ns)
       n = ns(i)
       call basis_init(b, n)
       allocate(t1(n,n), t2(n,n), c(n,n), wlm(0:b%lmax, -b%lmax:b%lmax))
       call basis_dense_T(b, l1, m1, t1); call basis_dense_T(b, l2, m2, t2)
       call commutator(t1, t2, c)
       call basis_matrix_to_coeffs(b, c, wlm)
       err = 0.0_wp
       do L = max(abs(M), abs(l1-l2)), min(lm_cont, n-1)
          cL = 0.0_wp
          do q = 1, nq
             th = acos(x(q))
             call ylm_amp(lm_cont+2, th, l1, m1, a1, d1)
             call ylm_amp(lm_cont+2, th, l2, m2, a2, d2)
             call ylm_amp(lm_cont+2, th, L,  M,  aL, dL)
             cL = cL + w(q)*aL*(real(m2,wp)*d1*a2 - real(m1,wp)*a1*d2)/sin(th)
          end do
          cL = two_pi*cL                       ! c_L = i * cL  (the factor i is applied below)
          ref = ci*b%hbar*(ci*cL)
          f = wlm(L,M)
          if (abs(ref) > 1.0e-6_wp*b%hbar) err = max(err, abs(f-ref)/abs(ref))
       end do
       write(nm,'(a,4i3,a,i4)') 'rel. error of [T,T] vs i*hbar*{Y,Y}: (l1,m1,l2,m2)=', l1,m1,l2,m2,'  N=', n
       write(*,'(2x,a,1x,a,es10.3)') '[info]', trim(nm)//'  err=', err
       if (i > 1) then
          write(nm,'(a,4i3,a,i4)') 'observed order p of the bracket error, (l1,m1,l2,m2)=', l1,m1,l2,m2,'  N=', n
          call check_close(trim(nm), log(errprev/err)/log(2.0_wp), 2.0_wp, 0.1_wp)
       end if
       errprev = err
       deallocate(t1, t2, c, wlm)
    end do
  end subroutine t_poisson
end program test_commutator
