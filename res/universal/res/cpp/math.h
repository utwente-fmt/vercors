#ifndef MATH_H
#define MATH_H
// Mathematical functions on floats; their results are unknown, except as
// stated.
//@ ensures \result >= 0;
double fabs(double x);
//@ ensures \result >= 0;
float fabsf(float x);
double sqrt(double x);
//@ ensures \result >= x && \result < x + 1;
double ceil(double x);
double floor(double x);
float sqrtf(float x);
float sinf(float x);
float cosf(float x);
float expf(float x);
#endif
