#ifndef MATH_H
#define MATH_H
// Mathematical functions on floats; their results are unknown, except as
// stated.
//@ ensures \result >= 0;
double fabs(double x);
//@ ensures \result >= 0;
float fabsf(float x);
//@ ensures x > 0 ==> \result > 0;
double sqrt(double x);
//@ ensures \result >= x && \result < x + 1;
double ceil(double x);
double floor(double x);
float sqrtf(float x);
float sinf(float x);
float cosf(float x);
float expf(float x);
float logf(float x);
float rsqrtf(float x);
float fminf(float x, float y);
float fmaxf(float x, float y);
float powf(float x, float y);
double exp(double x);
double log(double x);
double pow(double x, double y);
// Fast versions of CUDA
float __fdividef(float x, float y);
float __expf(float x);
float __logf(float x);
#endif
