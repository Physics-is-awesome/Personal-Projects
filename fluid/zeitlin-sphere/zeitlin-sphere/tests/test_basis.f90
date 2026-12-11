!> Tests of the su(N) spherical-harmonic basis (zeitlin_basis, lie_algebra).
program test_basis
  use precision
  use constants
  use lie_algebra
  use zeitlin_basis
  use test_utils
  implicit none

  call test_header('su(2) generators')
  call t_su2_algebra(7)
  call test_header('N=2 closed-form basis (Pauli matrices)')
  call t_n2()
  call test_header('orthonormality of the stored basis (orthogonal Q^(m))')
  call t_orthonormal(2); call t_orthonormal(5); call t_orthonormal(16); call t_orthonormal(65); call t_orthonormal(150)
  call test_header('dense identities for N=7: pairing, Hermiticity, ad-action, ladder relations')
  call t_dense(7)
  call t_dense(10)
  call test_header('ladder relation (dense commutators) at larger N')
  call t_ladder_only(40)
  call test_header('coefficient transforms')
  call t_roundtrip(9); call t_roundtrip(32)
  call test_summary('test_basis')

contains

  function comm(a, b) result(c)
    complex(wp), intent(in) :: a(:,:), b(:,:)
    complex(wp) :: c(size(a,1), size(a,1))
    c = matmul(a,b) - matmul(b,a)
  end function comm

  subroutine t_su2_algebra(n)
    integer, intent(in) :: n
    complex(wp), allocatable :: lx(:,:), ly(:,:), lz(:,:)
    real(wp) :: e1, e2, e3, cas
    complex(wp), allocatable :: c2(:,:)
    integer :: i
    allocate(lx(n,n), ly(n,n), lz(n,n), c2(n,n))
    call spin_generators(n, lx, ly, lz)
    e1 = frobenius_norm(comm(lx,ly) - ci*lz)
    e2 = frobenius_norm(comm(ly,lz) - ci*lx)
    e3 = frobenius_norm(comm(lz,lx) - ci*ly)
    call check_small('[Lx,Ly]=i Lz', e1, 1.0e-13_wp)
    call check_small('[Ly,Lz]=i Lx', e2, 1.0e-13_wp)
    call check_small('[Lz,Lx]=i Ly', e3, 1.0e-13_wp)
    c2 = matmul(lx,lx) + matmul(ly,ly) + matmul(lz,lz)
    cas = 0.0_wp
    do i = 1, n
       c2(i,i) = c2(i,i) - spin_j(n)*(spin_j(n)+1.0_wp)
    end do
    call check_small('Casimir L^2 = j(j+1) I', frobenius_norm(c2), 1.0e-12_wp)
  end subroutine t_su2_algebra

  subroutine t_n2()
    type(zeitlin_basis_t) :: b
    complex(wp) :: t(2,2), ref(2,2)
    call basis_init(b, 2)
    call basis_dense_T(b, 1, 0, t)
    ref = czero; ref(1,1) = -1.0_wp/sqrt(four_pi); ref(2,2) = 1.0_wp/sqrt(four_pi)
    call check_small('T_10 = sigma_z/sqrt(4pi)', frobenius_norm(t-ref), 1.0e-14_wp)
    call basis_dense_T(b, 1, 1, t)
    ref = czero; ref(2,1) = -1.0_wp/sqrt(two_pi)
    call check_small('T_11 = -L+/sqrt(2pi)', frobenius_norm(t-ref), 1.0e-14_wp)
    call basis_dense_T(b, 1, -1, t)
    ref = czero; ref(1,2) = 1.0_wp/sqrt(two_pi)
    call check_small('T_1,-1 = +L-/sqrt(2pi)', frobenius_norm(t-ref), 1.0e-14_wp)
    call check_close('hbar(N=2)=2/sqrt(3)', b%hbar, 2.0_wp/sqrt(3.0_wp), 1.0e-14_wp)
  end subroutine t_n2

  subroutine t_orthonormal(n)
    integer, intent(in) :: n
    type(zeitlin_basis_t) :: b
    integer :: m, i
    real(wp) :: worst, e
    real(wp), allocatable :: g(:,:)
    character(len=40) :: nm
    call basis_init(b, n)
    worst = 0.0_wp
    do m = -(n-1), n-1
       g = matmul(b%d(m)%q, transpose(b%d(m)%q))
       do i = 1, size(g,1)
          g(i,i) = g(i,i) - 1.0_wp
       end do
       e = maxval(abs(g))
       worst = max(worst, e)
    end do
    write(nm,'(a,i0)') 'Q Q^T = I for all m, N=', n
    call check_small(trim(nm), worst, 5.0e-13_wp)
  end subroutine t_orthonormal

  subroutine t_dense(n)
    integer, intent(in) :: n
    type(zeitlin_basis_t) :: b
    complex(wp), allocatable :: lx(:,:), ly(:,:), lz(:,:), lp(:,:), lm(:,:)
    complex(wp), allocatable :: t(:,:), t2(:,:), tt(:,:), x(:,:)
    integer :: l, m, l2, m2
    real(wp) :: e_orth, e_herm, e_ad, e_low, e_up, e_tr, sgn, nrm
    character(len=48) :: nm
    allocate(lx(n,n), ly(n,n), lz(n,n), lp(n,n), lm(n,n), t(n,n), t2(n,n), tt(n,n), x(n,n))
    call spin_generators(n, lx, ly, lz)
    lp = lx + ci*ly; lm = lx - ci*ly
    call basis_init(b, n)
    e_orth = 0.0_wp; e_herm = 0.0_wp; e_ad = 0.0_wp; e_low = 0.0_wp; e_up = 0.0_wp; e_tr = 0.0_wp
    do l = 0, n-1
       do m = -l, l
          call basis_dense_T(b, l, m, t)
          if (l >= 1) e_tr = max(e_tr, abs(sum([(t(m2,m2), m2=1,n)])))
          ! pairing  (4pi/N) Tr(T_lm^dag T_l'm') = delta
          do l2 = 0, n-1
             do m2 = -l2, l2
                call basis_dense_T(b, l2, m2, t2)
                tt = matmul(conjg(transpose(t)), t2)
                nrm = four_pi/real(n, wp)*trace_real(tt)
                if (l == l2 .and. m == m2) nrm = nrm - 1.0_wp
                e_orth = max(e_orth, abs(nrm))
             end do
          end do
          ! T_lm^dagger = (-1)^m T_{l,-m}
          call basis_dense_T(b, l, -m, t2)
          sgn = 1.0_wp; if (mod(abs(m),2) == 1) sgn = -1.0_wp
          e_herm = max(e_herm, frobenius_norm(conjg(transpose(t)) - sgn*t2))
          ! [Lz,T_lm] = m T_lm
          e_ad = max(e_ad, frobenius_norm(comm(lz,t) - real(m,wp)*t))
          ! lowering: [L-,T_lm] = sqrt(l(l+1)-m(m-1)) T_{l,m-1}
          if (m > -l) then
             call basis_dense_T(b, l, m-1, t2)
             e_low = max(e_low, frobenius_norm(comm(lm,t) - sqrt(real(l*(l+1)-m*(m-1),wp))*t2))
          else
             e_low = max(e_low, frobenius_norm(comm(lm,t)))
          end if
          ! raising: [L+,T_lm] = sqrt(l(l+1)-m(m+1)) T_{l,m+1}  (independent phase check)
          if (m < l) then
             call basis_dense_T(b, l, m+1, t2)
             e_up = max(e_up, frobenius_norm(comm(lp,t) - sqrt(real(l*(l+1)-m*(m+1),wp))*t2))
          else
             e_up = max(e_up, frobenius_norm(comm(lp,t)))
          end if
       end do
    end do
    write(nm,'(a,i0)') ' (N=', n
    call check_small('trace pairing orthonormal'//trim(nm)//')', e_orth, 1.0e-12_wp)
    call check_small('T_lm^dag = (-1)^m T_l,-m'//trim(nm)//')', e_herm, 1.0e-12_wp)
    call check_small('[Lz,T_lm] = m T_lm'//trim(nm)//')', e_ad, 1.0e-12_wp)
    call check_small('lowering relation'//trim(nm)//')', e_low, 1.0e-12_wp)
    call check_small('raising relation (independent)'//trim(nm)//')', e_up, 1.0e-12_wp)
    call check_small('T_lm traceless for l>=1'//trim(nm)//')', e_tr, 1.0e-13_wp)
  end subroutine t_dense

  real(wp) function trace_real(a)
    complex(wp), intent(in) :: a(:,:)
    integer :: i
    trace_real = 0.0_wp
    do i = 1, size(a,1)
       trace_real = trace_real + real(a(i,i), wp)
    end do
  end function trace_real

  subroutine t_ladder_only(n)
    integer, intent(in) :: n
    type(zeitlin_basis_t) :: b
    complex(wp), allocatable :: lx(:,:), ly(:,:), lz(:,:), lm(:,:), t(:,:), t2(:,:)
    integer :: l, m
    real(wp) :: e
    character(len=40) :: nm
    allocate(lx(n,n), ly(n,n), lz(n,n), lm(n,n), t(n,n), t2(n,n))
    call spin_generators(n, lx, ly, lz)
    lm = lx - ci*ly
    call basis_init(b, n)
    e = 0.0_wp
    do l = 1, n-1
       do m = -l+1, l
          call basis_dense_T(b, l, m, t)
          call basis_dense_T(b, l, m-1, t2)
          e = max(e, frobenius_norm(comm(lm,t) - sqrt(real(l*(l+1)-m*(m-1),wp))*t2))
       end do
    end do
    write(nm,'(a,i0,a)') '[L-,T_lm] ladder, N=', n, ' (all l,m)'
    call check_small(trim(nm), e, 1.0e-10_wp)
  end subroutine t_ladder_only

  subroutine t_roundtrip(n)
    integer, intent(in) :: n
    type(zeitlin_basis_t) :: b
    complex(wp), allocatable :: om(:,:), om2(:,:), wlm(:,:)
    real(wp), allocatable :: re(:,:), im(:,:)
    real(wp) :: e_rt, parseval, ereal, sgn, dd
    complex(wp) :: tr0
    integer :: l, m, i, j
    character(len=40) :: nm
    allocate(om(n,n), om2(n,n), re(n,n), im(n,n))
    call random_number(re); call random_number(im)
    om = cmplx(re, im, wp)
    om = 0.5_wp*(om + conjg(transpose(om)))                 ! Hermitian
    tr0 = sum([(om(j,j), j=1,n)])/real(n,wp)
    do i = 1, n
       om(i,i) = om(i,i) - tr0
    end do
    call basis_init(b, n)
    allocate(wlm(0:b%lmax, -b%lmax:b%lmax))
    call basis_matrix_to_coeffs(b, om, wlm)
    call basis_coeffs_to_matrix(b, wlm, om2)
    e_rt = frobenius_norm(om - om2)
    write(nm,'(a,i0,a)') '(N=', n, ')'
    call check_small('matrix->coeffs->matrix round trip '//trim(nm), e_rt, 1.0e-12_wp)
    ! Parseval: (4pi/N) Tr(Omega^2) = sum |w_lm|^2   (l=0 absent: traceless)
    parseval = four_pi/real(n,wp)*frobenius_norm(om)**2 - sum(abs(wlm)**2)
    call check_small('Parseval identity '//trim(nm), parseval, 1.0e-11_wp)
    ! reality: w(l,-m) = (-1)^m conj(w(l,m))
    ereal = 0.0_wp
    do l = 1, b%lmax
       do m = -l, l
          sgn = 1.0_wp; if (mod(abs(m),2)==1) sgn = -1.0_wp
          dd = abs(wlm(l,-m) - sgn*conjg(wlm(l,m)))
          ereal = max(ereal, dd)
       end do
    end do
    call check_small('reality condition w(l,-m)=(-1)^m conj w(l,m) '//trim(nm), ereal, 1.0e-12_wp)
    call check_small('l=0 coefficient vanishes for traceless Omega '//trim(nm), abs(wlm(0,0)), 1.0e-12_wp)
  end subroutine t_roundtrip
end program test_basis
