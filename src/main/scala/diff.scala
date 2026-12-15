package diff

import funcdef.TwoVarFuncDef

type Vect = Array[Double]
type Matrix = Array[Array[Double]]

def gradient(f: TwoVarFuncDef, x: Vect, h: Double = 1e-6): Vect = 
    // Central differences: truncation error O(h^2) instead of O(h)
    val df1 = (f(Array(x(0) + h, x(1))) - f(Array(x(0) - h, x(1)))) / (2 * h)
    val df2 = (f(Array(x(0), x(1) + h)) - f(Array(x(0), x(1) - h))) / (2 * h)
    Array(df1, df2)

def det(a: Matrix): Double = 
    a(0)(0) * a(1)(1) - a(0)(1) * a(1)(0)

def inverse(a: Matrix): Option[Matrix] =
    val d = det(a)
    if d == 0 then None
    else Some(Array(
        Array(a(1)(1) / d, -a(0)(1) / d),
        Array(-a(1)(0) / d, a(0)(0) / d)
    ))

def matVecMul(a: Matrix, v: Vect): Vect = 
    Array(
        a(0)(0) * v(0) + a(0)(1) * v(1),
        a(1)(0) * v(0) + a(1)(1) * v(1)
    )

def vecSub(v1: Vect, v2: Vect): Vect = 
    Array(v1(0) - v2(0), v1(1) - v2(1))

def hessian(f: TwoVarFuncDef, x: Vect, h: Double = 1e-4): Matrix = 
    // h is larger than for the gradient: second differences divide by h^2,
    // so h = 1e-6 amplifies round-off error by ~1e12.
    def fx(d1: Double, d2: Double): Double = f(Array(x(0) + d1, x(1) + d2))
    val fval = f(x)
    val d2f11 = (fx(h, 0) - 2 * fval + fx(-h, 0)) / (h * h)
    val d2f22 = (fx(0, h) - 2 * fval + fx(0, -h)) / (h * h)
    val d2f12 = (fx(h, h) - fx(h, -h) - fx(-h, h) + fx(-h, -h)) / (4 * h * h)
    Array(
        Array(d2f11, d2f12),
        Array(d2f12, d2f22)
    )
