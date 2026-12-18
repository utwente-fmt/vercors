//:: cases DynamicSharedOpenCl
//:: tool silicon
//:: verdict Pass


/*@
  extract_body
  kernel_dim 1;
  context get_local_size(0) == 32;
  context get_num_groups(0) == 4;

  context in != NULL && out != NULL;
  context \pointer_length(in) == 1;
  context \pointer_length(out) == n;
  context get_local_size(0) * get_num_groups(0) >= n;
  context Perm(in[0], write \ (get_local_size(0) * get_num_groups(0)));
  context \gtid<n ==> Perm({:out[\gtid]:}, write);

  context s != NULL && \pointer_length(s) == get_num_groups(0);
  requires \ltid == 0 ==> Perm({:s[get_group_id(0)]:}, write);

  ensures \gtid<n ==> {:out[\gtid]:} == \old(out[\gtid]) + in[0];
@*/
__kernel void blur_x(/*@unique<1>*/ global int* in, /*@unique<2>*/ global int* out, int n, /*@unique<3>*/ global int* s) {
  int tid = get_group_id(0) * get_local_size(0) + get_local_id(0);
  // The value of out before the barrier (\old in a barrier contract is not
  // supported together with extract_body)
  //@ ghost int out0 = tid < n ? out[tid] : 0;
  if(get_local_id(0) == 0) {
    s[get_group_id(0)] = in[0];
  }

  /*@
    context Perm(in[0], write \ (get_local_size(0) * get_num_groups(0)));
    context \gtid<n ==> Perm({:out[\gtid]:}, write);
    context \gtid<n ==> out0 == {:out[get_group_id(0) * get_local_size(0) + get_local_id(0)]:};

    requires get_local_id(0) == 0 ==> Perm(s[get_group_id(0)], write);
    requires get_local_id(0) == 0 ==> s[get_group_id(0)] == in[0];

    ensures Perm(s[get_group_id(0)], write \ get_local_size(0));

    ensures s[get_group_id(0)] == in[0];
  @*/
  barrier(CLK_GLOBAL_MEM_FENCE);

  if(tid < n) {
    out[tid] += s[get_group_id(0)];
  }
}
