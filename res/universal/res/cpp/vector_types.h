#if !defined(__VECTOR_TYPES_H__)
#define __VECTOR_TYPES_H__

struct int1
{
    int x;
};
struct uint1
{
    unsigned int x;
};
struct int2
{
    int x, y;
};
struct uint2
{
    unsigned int x, y;
};
struct int3
{
    int x, y, z;
};
struct uint3
{
    unsigned int x, y, z;
};
struct int4
{
    int x, y, z, w;
};
struct uint4
{
    unsigned int x, y, z, w;
};
struct long1
{
    long int x;
};
struct ulong1
{
    unsigned long x;
};
struct long2
{
    long int x, y;
};
struct ulong2
{
    unsigned long int x, y;
};
struct long3
{
    long int x, y, z;
};
struct ulong3
{
    unsigned long int x, y, z;
};
struct long4
{
    long int x, y, z, w;
};
struct ulong4
{
    unsigned long int x, y, z, w;
};
struct float1
{
    float x;
};
struct float2
{
    float x; float y;
};
struct float3
{
    float x, y, z;
};
struct float4
{
    float x, y, z, w;
};
struct longlong1
{
    long long int x;
};
struct ulonglong1
{
    unsigned long long int x;
};
struct longlong2
{
    long long int x, y;
};
struct ulonglong2
{
    unsigned long long int x, y;
};
struct longlong3
{
    long long int x, y, z;
};
struct ulonglong3
{
    unsigned long long int x, y, z;
};
struct longlong4
{
    long long int x, y, z ,w;
};
struct ulonglong4
{
    unsigned long long int x, y, z, w;
};
struct double1
{
    double x;
};
struct double2
{
    double x, y;
};
struct double3
{
    double x, y, z;
};
struct double4
{
    double x, y, z, w;
};


// Launch configuration; unused dimensions should be 1.
struct dim3
{
    unsigned int x; unsigned int y; unsigned int z;
};

#endif /* !__VECTOR_TYPES_H__ */
