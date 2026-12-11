!> Tests of the discrete Laplacian Delta_N = -sum_a [L_a,[L_a,.]] and its inverse.
program test_laplacian
  use precision
  use constants
  use lie_algebra
  use zeitlin_basis
  use discrete_laplacian
  use test_utils
  implicit none

  call test_header('tridiagonal Laplacian vs dense double commutator')
  call t_dense_ref(2); call t_dense_ref(3); call t_dense_ref(8); call t_dense_ref(17)
  call test_header('spectrum: Delta_N T_lm = -l(l+1) T_lm')
  call t_spectrum(6); call t_spectrum(13)
  call test_header('inversion')
  call t_inverse(9); call t_inverse(40); call t_inverse(128)
  call test_summary('test_laplacian')

contains

  subroutine random_complex(a)
    complex(wp), intent(out) :: a(:,:)
    real(wp), allocatable :: re(:,:), im(:,:)
    allocate(re(size(a,1),size(a,2)), im(size(a,1),size(a,2)))
    call random_number(re); call random_number(im)
    a = cmplx(re - 0.5_wp, im - 0.5_wp, wp)
  end subroutine random_complex

  subroutine t_dense_ref(n)
    integer, intent(in) :: n
    type(laplacian_t) :: lap
    complex(wp), allocatable :: lx(:,:), ly(:,:), lz(:,:), w(:,:), ref(:,:), lw(:,:)
    character(len=96) :: nm
    allocate(lx(n,n), ly(n,n), lz(n,n), w(n,n), ref(n,n), lw(n,n))
    call spin_generators(n, lx, ly, lz)
    call random_complex(w)                       ! arbitrary (not nec. traceless) matrix
    ref = -(cc(lx,cc(lx,w)) + cc(ly,cc(ly,w)) + cc(lz,cc(lz,w)))
    call lap_init(lap, n)
    call lap_apply(lap, w, lw)
    write(nm,'(a,i0)') 'Delta_N W (tridiag) = dense, N=', n
    call check_small(trim(nm), frobenius_norm(lw-ref), 1.0e-12_wp)
  end subroutine t_dense_ref

  function cc(a, b) result(c)
    complex(wp), intent(in) :: a(:,:), b(:,:)
    complex(wp) :: c(size(a,1), size(a,1))
    c = matmul(a,b) - matmul(b,a)
  end function cc

  subroutine t_spectrum(n)
    integer, intent(in) :: n
    type(zeitlin_basis_t) :: b
    type(laplacian_t) :: lap
    complex(wp), allocatable :: t(:,:), lt(:,:)
    integer :: l, m
    real(wp) :: e
    character(len=96) :: nm
    allocate(t(n,n), lt(n,n))
    call basis_init(b, n); call lap_init(lap, n)
    e = 0.0_wp
    do l = 0, n-1
       do m = -l, l
          call basis_dense_T(b, l, m, t)
          call lap_apply(lap, t, lt)
          e = max(e, frobenius_norm(lt + real(l*(l+1),wp)*t))
       end do
    end do
    write(nm,'(a,i0)') 'all N^2 modes: eigenvalue -l(l+1), N=', n
    call check_small(trim(nm), e, 1.0e-11_wp)
  end subroutine t_spectrum

  subroutine t_inverse(n)
    integer, intent(in) :: n
    type(laplacian_t) :: lap
    complex(wp), allocatable :: w(:,:), b(:,:), lb(:,:), wc(:,:)
    integer :: i
    complex(wp) :: tr
    character(len=96) :: nm
    allocate(w(n,n), b(n,n), lb(n,n), wc(n,n))
    call random_complex(w)
    call lap_init(lap, n)
    call lap_solve(lap, w, b)
    call lap_apply(lap, b, lb)
    ! Delta(Delta^{-1} W) = W minus its identity component
    tr = czero
    do i = 1, n; tr = tr + w(i,i); end do
    wc = w
    do i = 1, n; wc(i,i) = wc(i,i) - tr/real(n,wp); end do
    write(nm,'(a,i0)') 'Delta Delta^-1 W = W - tr(W)/N, N=', n
    call check_small(trim(nm), frobenius_norm(lb-wc)/frobenius_norm(wc), 1.0e-11_wp)
    call lap_apply(lap, wc, lb)
    call lap_solve(lap, lb, b)
    write(nm,'(a,i0)') 'Delta^-1 Delta W = W (traceless), N=', n
    call check_small(trim(nm), frobenius_norm(b-wc)/frobenius_norm(wc), 1.0e-11_wp)
    ! structure: Delta^{-1} maps su(N) -> su(N)
    call random_complex(w)
    call su_project(w)
    call lap_solve(lap, w, b)
    write(nm,'(a,i0)') 'Delta^-1 preserves skew-Hermitian, N=', n
    call check_small(trim(nm), skew_hermitian_error(b)/frobenius_norm(b), 1.0e-12_wp)
    write(nm,'(a,i0)') 'Delta^-1 preserves tracelessness (relative), N=', n
    call check_small(trim(nm), trace_error(b)/frobenius_norm(b), 1.0e-12_wp)
  end subroutine t_inverse
end program test_laplacian
