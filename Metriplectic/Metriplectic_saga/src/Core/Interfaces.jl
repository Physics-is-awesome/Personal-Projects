"""
    AbstractBasis1D

Abstract supertype for one-dimensional polynomial bases on a reference element.
Concrete bases should define evaluation and derivative evaluation interfaces.
"""
abstract type AbstractBasis1D end

"""
    AbstractQuadratureRule1D

Abstract supertype for one-dimensional quadrature rules on a reference interval.
Concrete rules should provide nodes and weights.
"""
abstract type AbstractQuadratureRule1D end

"""
    degree(basis)

Return the polynomial degree of `basis`.
"""
function degree end

"""
    nnodes(rule)

Return the number of quadrature nodes in `rule`.
"""
function nnodes end
