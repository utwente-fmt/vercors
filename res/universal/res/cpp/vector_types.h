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


// Launch configuration; dimensions that are not given are 1.
struct dim3
{
    unsigned int x; unsigned int y; unsigned int z;

    //@ ensures x == 1 && y == 1 && z == 1;
    dim3() : x(1), y(1), z(1) {}
    //@ ensures x == vx && y == 1 && z == 1;
    dim3(unsigned int vx) : x(vx), y(1), z(1) {}
    //@ ensures x == vx && y == vy && z == 1;
    dim3(unsigned int vx, unsigned int vy) : x(vx), y(vy), z(1) {}
    //@ ensures x == vx && y == vy && z == vz;
    dim3(unsigned int vx, unsigned int vy, unsigned int vz) : x(vx), y(vy), z(vz) {}
};

#endif /* !__VECTOR_TYPES_H__ */
