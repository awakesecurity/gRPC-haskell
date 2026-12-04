#include <grpc/grpc.h>
#include <grpc/byte_buffer.h>
#include <grpc/byte_buffer_reader.h>
#include <grpc/grpc_security.h>
#include <grpc/impl/codegen/grpc_types.h>
#include <grpc/impl/codegen/compression_types.h>
#include <grpc/slice.h>
#include <assert.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <HsFFI.h>
#include <grpc_haskell.h>

void grpc_haskell_free(char *debugMsg, void *ptr){
  #ifdef GRPC_HASKELL_DEBUG
  printf("C wrapper: %s: freeing ptr: %p\n", debugMsg, ptr);
  #endif
  free(ptr);
}

void grpc_completion_queue_next_(grpc_completion_queue *cq,
                                 gpr_timespec *deadline,
                                 void *reserved, grpc_event *out) {
  *out = grpc_completion_queue_next(cq, *deadline, reserved);
}

grpc_call *grpc_channel_create_call_(grpc_channel *channel,
                                     grpc_call *parent_call,
                                     uint32_t propagation_mask,
                                     grpc_completion_queue *completion_queue,
                                     const char *method, const char *host,
                                     gpr_timespec *deadline, void *reserved) {
  grpc_slice method_slice = grpc_slice_from_copied_string(method);
  grpc_slice host_slice = grpc_slice_from_copied_string(host);
  grpc_call *call = grpc_channel_create_call(channel, parent_call,
                                             propagation_mask,
                                             completion_queue, method_slice,
                                             &host_slice, *deadline, reserved);
  grpc_slice_unref(host_slice);
  grpc_slice_unref(method_slice);
  return call;
}

size_t grpc_slice_length_(grpc_slice *slice){
  return GRPC_SLICE_LENGTH(*slice);
}

uint8_t *grpc_slice_start_(grpc_slice *slice){
  return GRPC_SLICE_START_PTR(*slice);
}

static long byte_buffer_length(grpc_byte_buffer *bb) {
  if (bb == NULL) {
    return -1;
  } else {
    return (long)grpc_byte_buffer_length(bb);
  }
}

static int byte_buffer_copy(grpc_byte_buffer *bb, char *dest) {
  grpc_byte_buffer_reader reader;
  grpc_slice slice;

  if (bb == NULL || !grpc_byte_buffer_reader_init(&reader, bb)) {
    return 0;
  }

  while(grpc_byte_buffer_reader_next(&reader, &slice)){
    size_t len = GRPC_SLICE_LENGTH(slice);
    memcpy(dest, GRPC_SLICE_START_PTR(slice), len);
    dest += len;
    grpc_slice_unref(slice);
  }

  grpc_byte_buffer_reader_destroy(&reader);

  return 1;
}

void gpr_now_(gpr_clock_type t, gpr_timespec *out){
  *out = gpr_now(t);
}

int64_t gpr_time_to_millis_(gpr_timespec* t){
  return gpr_time_to_millis(*t);
}

void seconds_to_deadline(int64_t seconds, gpr_timespec *out){
  *out = gpr_time_add(gpr_now(GPR_CLOCK_MONOTONIC),
                      gpr_time_from_millis(seconds * 1e3, GPR_TIMESPAN));
}

void infinite_deadline(gpr_timespec *out){
  *out = gpr_inf_future(GPR_CLOCK_MONOTONIC);
}

grpc_metadata* metadata_alloc(size_t n){
  grpc_metadata *retval = calloc(n,sizeof(grpc_metadata));
  return retval;
}

static void metadata_unref(grpc_metadata* m, size_t n){
  for(size_t i = n; i > 0; i--){
    grpc_metadata *p = m + (i - 1);
    grpc_slice_unref(p->value);
    grpc_slice_unref(p->key);
  }
}

void metadata_free(grpc_metadata* m, size_t n){
  metadata_unref(m, n);
  grpc_haskell_free("metadata_free", m);
}

void set_metadata_key_val(
  char *key,
  size_t key_len,
  char *val,
  size_t val_len,
  grpc_metadata *arr,
  size_t i
) {
  grpc_metadata *p = arr + i;

  grpc_slice_unref(p->key);
  grpc_slice_unref(p->value);

  if (key_len == 0) {
    p->key = grpc_empty_slice();
  } else {
    p->key = grpc_slice_from_copied_buffer(key, key_len);
  }

  if (val_len == 0) {
    p->value = grpc_empty_slice();
  } else {
    p->value = grpc_slice_from_copied_buffer(val, val_len);
  }
}

grpc_slice* get_metadata_key(grpc_metadata *arr, size_t i){
  grpc_metadata *p = arr + i;
  return &p->key;
}

grpc_slice* get_metadata_val(grpc_metadata *arr, size_t i){
  grpc_metadata *p = arr + i;
  return &(p->value);
}

#define GRPC_HASKELL_BATCH_MAX_OPS 8

struct grpc_haskell_batch {
  grpc_op ops[GRPC_HASKELL_BATCH_MAX_OPS];
  size_t nops;
  grpc_byte_buffer *send_message;
  grpc_slice send_status_details;
  grpc_metadata_array recv_initial_metadata;
  grpc_byte_buffer *recv_message;
  grpc_metadata_array recv_trailing_metadata;
  grpc_status_code recv_status;
  grpc_slice recv_status_details;
  int recv_cancelled;
  size_t metadata_used;
  size_t metadata_capacity;
  grpc_metadata metadata[];
};

grpc_haskell_batch* batch_create(size_t n_metadata){
  grpc_haskell_batch *b = calloc(1, sizeof(grpc_haskell_batch)
                                      + n_metadata * sizeof(grpc_metadata));
  if (b != NULL) {
    b->metadata_capacity = n_metadata;
  }
  return b;
}

static grpc_op* batch_add_op(grpc_haskell_batch* b, grpc_op_type type){
  assert(b->nops < GRPC_HASKELL_BATCH_MAX_OPS);
  grpc_op *op = &b->ops[b->nops++];
  op->op = type;
  return op;
}

static grpc_metadata* batch_reserve_metadata(grpc_haskell_batch* b, size_t n){
  assert(n <= b->metadata_capacity - b->metadata_used);
  grpc_metadata *m = b->metadata + b->metadata_used;
  b->metadata_used += n;
  return m;
}

grpc_metadata* batch_send_initial_metadata(grpc_haskell_batch* b, size_t n){
  grpc_op *op = batch_add_op(b, GRPC_OP_SEND_INITIAL_METADATA);
  op->data.send_initial_metadata.count = n;
  op->data.send_initial_metadata.metadata = batch_reserve_metadata(b, n);
  return op->data.send_initial_metadata.metadata;
}

void batch_send_message(grpc_haskell_batch* b, const char *data, size_t len) {
  grpc_op *op = batch_add_op(b, GRPC_OP_SEND_MESSAGE);
  grpc_slice slice;

  if (len == 0) {
    slice = grpc_empty_slice();
  } else {
    slice = grpc_slice_from_copied_buffer(data, len);
  }

  b->send_message = grpc_raw_byte_buffer_create(&slice, 1);
  grpc_slice_unref(slice);

  op->data.send_message.send_message = b->send_message;
}

void batch_send_close_from_client(grpc_haskell_batch* b){
  batch_add_op(b, GRPC_OP_SEND_CLOSE_FROM_CLIENT);
}

grpc_metadata* batch_send_status_from_server(grpc_haskell_batch* b, size_t n,
                                             grpc_status_code status,
                                             const char *details, size_t len){
  grpc_op *op = batch_add_op(b, GRPC_OP_SEND_STATUS_FROM_SERVER);
  if (len == 0) {
    b->send_status_details = grpc_empty_slice();
  } else {
    b->send_status_details = grpc_slice_from_copied_buffer(details, len);
  }
  op->data.send_status_from_server.trailing_metadata_count = n;
  op->data.send_status_from_server.trailing_metadata =
    batch_reserve_metadata(b, n);
  op->data.send_status_from_server.status = status;
  op->data.send_status_from_server.status_details = &b->send_status_details;
  return op->data.send_status_from_server.trailing_metadata;
}

void batch_recv_initial_metadata(grpc_haskell_batch* b){
  grpc_op *op = batch_add_op(b, GRPC_OP_RECV_INITIAL_METADATA);
  grpc_metadata_array_init(&b->recv_initial_metadata);
  op->data.recv_initial_metadata.recv_initial_metadata =
    &b->recv_initial_metadata;
}

void batch_recv_message(grpc_haskell_batch* b){
  grpc_op *op = batch_add_op(b, GRPC_OP_RECV_MESSAGE);
  op->data.recv_message.recv_message = &b->recv_message;
}

void batch_recv_status_on_client(grpc_haskell_batch* b){
  grpc_op *op = batch_add_op(b, GRPC_OP_RECV_STATUS_ON_CLIENT);
  grpc_metadata_array_init(&b->recv_trailing_metadata);
  b->recv_status_details = grpc_empty_slice();
  op->data.recv_status_on_client.trailing_metadata =
    &b->recv_trailing_metadata;
  op->data.recv_status_on_client.status = &b->recv_status;
  op->data.recv_status_on_client.status_details = &b->recv_status_details;
}

void batch_recv_close_on_server(grpc_haskell_batch* b){
  grpc_op *op = batch_add_op(b, GRPC_OP_RECV_CLOSE_ON_SERVER);
  op->data.recv_close_on_server.cancelled = &b->recv_cancelled;
}

grpc_metadata_array* batch_get_recv_initial_metadata(grpc_haskell_batch* b){
  return &b->recv_initial_metadata;
}

long batch_recv_message_length(grpc_haskell_batch* b){
  return byte_buffer_length(b->recv_message);
}

int batch_recv_message_copy(grpc_haskell_batch* b, char *dest){
  return byte_buffer_copy(b->recv_message, dest);
}

grpc_metadata_array* batch_get_recv_trailing_metadata(grpc_haskell_batch* b){
  return &b->recv_trailing_metadata;
}

grpc_status_code batch_get_recv_status(grpc_haskell_batch* b){
  return b->recv_status;
}

grpc_slice* batch_get_recv_status_details(grpc_haskell_batch* b){
  return &b->recv_status_details;
}

int batch_get_recv_cancelled(grpc_haskell_batch* b){
  return b->recv_cancelled;
}

grpc_call_error batch_start(grpc_call* call, grpc_haskell_batch* b,
                            void *tag){
  return grpc_call_start_batch(call, b->ops, b->nops, tag, NULL);
}

void batch_destroy(grpc_haskell_batch* b){
  for(size_t i = b->nops; i > 0; i--){
    grpc_op *op = &b->ops[i - 1];
    switch(op->op){
      case GRPC_OP_SEND_INITIAL_METADATA:
        metadata_unref(op->data.send_initial_metadata.metadata,
                       op->data.send_initial_metadata.count);
        break;
      case GRPC_OP_SEND_MESSAGE:
        grpc_byte_buffer_destroy(b->send_message);
        break;
      case GRPC_OP_SEND_STATUS_FROM_SERVER:
        metadata_unref(op->data.send_status_from_server.trailing_metadata,
                       op->data.send_status_from_server.trailing_metadata_count);
        grpc_slice_unref(b->send_status_details);
        break;
      case GRPC_OP_RECV_INITIAL_METADATA:
        grpc_metadata_array_destroy(&b->recv_initial_metadata);
        break;
      case GRPC_OP_RECV_MESSAGE:
        grpc_byte_buffer_destroy(b->recv_message);
        break;
      case GRPC_OP_RECV_STATUS_ON_CLIENT:
        grpc_slice_unref(b->recv_status_details);
        grpc_metadata_array_destroy(&b->recv_trailing_metadata);
        break;
      case GRPC_OP_SEND_CLOSE_FROM_CLIENT:
      case GRPC_OP_RECV_CLOSE_ON_SERVER:
        break;
    }
  }
  grpc_haskell_free("batch_destroy", b);
}

struct grpc_haskell_request_call {
  grpc_call *call;
  gpr_timespec deadline;
  grpc_metadata_array metadata;
  grpc_byte_buffer *payload;
  grpc_call_details details;
};

grpc_haskell_request_call* request_call_create(void){
  grpc_haskell_request_call *rc = calloc(1, sizeof(grpc_haskell_request_call));
  if (rc == NULL) {
    return NULL;
  }
  grpc_metadata_array_init(&rc->metadata);
  grpc_call_details_init(&rc->details);
  return rc;
}

void request_call_destroy(grpc_haskell_request_call* rc){
  grpc_byte_buffer_destroy(rc->payload);
  grpc_call_details_destroy(&rc->details);
  grpc_metadata_array_destroy(&rc->metadata);
  grpc_haskell_free("request_call_destroy", rc);
}

grpc_call** request_call_get_call(grpc_haskell_request_call* rc){
  return &rc->call;
}

gpr_timespec* request_call_get_deadline(grpc_haskell_request_call* rc){
  return &rc->deadline;
}

grpc_metadata_array* request_call_get_metadata(grpc_haskell_request_call* rc){
  return &rc->metadata;
}

grpc_byte_buffer** request_call_get_payload(grpc_haskell_request_call* rc){
  return &rc->payload;
}

long request_call_payload_length(grpc_haskell_request_call* rc){
  return byte_buffer_length(rc->payload);
}

int request_call_payload_copy(grpc_haskell_request_call* rc, char *dest){
  return byte_buffer_copy(rc->payload, dest);
}

grpc_call_details* request_call_get_details(grpc_haskell_request_call* rc){
  return &rc->details;
}

grpc_metadata* metadata_array_get_metadata(grpc_metadata_array* arr){
  return arr->metadata;
}

size_t metadata_array_get_count(grpc_metadata_array* arr){
  return arr->count;
}

grpc_call* grpc_channel_create_registered_call_(
  grpc_channel *channel, grpc_call *parent_call, uint32_t propagation_mask,
  grpc_completion_queue *completion_queue, void *registered_call_handle,
  gpr_timespec *deadline, void *reserved){
    #ifdef GRPC_HASKELL_DEBUG
    printf("calling grpc_channel_create_registered_call with deadline %p\n",
           deadline);
    #endif
    return grpc_channel_create_registered_call(channel, parent_call,
             propagation_mask, completion_queue, registered_call_handle,
             *deadline, reserved);
}

grpc_slice* call_details_get_method(grpc_call_details* details){
  return &details->method;
}

grpc_slice* call_details_get_host(grpc_call_details* details){
  return &details->host;
}

gpr_timespec* call_details_get_deadline(grpc_call_details* details){
  return &(details->deadline);
}

void* grpc_server_register_method_(
  grpc_server* server, const char* method,
  const char* host, grpc_server_register_method_payload_handling payload_handling ){
  return grpc_server_register_method(server, method, host, payload_handling, 0);
}

//Converts our enum into real GRPC #defines. c2hs workaround.
char* translate_arg_key(enum supported_arg_key key){
  switch (key) {
    case compression_algorithm_key:
      return GRPC_COMPRESSION_CHANNEL_DEFAULT_ALGORITHM;
    case compression_level_key:
      return GRPC_COMPRESSION_CHANNEL_DEFAULT_LEVEL;
    case user_agent_prefix_key:
      return GRPC_ARG_PRIMARY_USER_AGENT_STRING;
    case user_agent_suffix_key:
      return GRPC_ARG_SECONDARY_USER_AGENT_STRING;
    case max_receive_message_length_key:
      return GRPC_ARG_MAX_RECEIVE_MESSAGE_LENGTH;
    case max_metadata_size_key:
      return GRPC_ARG_MAX_METADATA_SIZE;
    default:
      return "unknown_arg_key";
  }
}

void create_string_arg(
  grpc_arg* args,
  size_t i,
  enum supported_arg_key key,
  char* value
) {
  grpc_arg* arg = args+i;
  arg->type = GRPC_ARG_STRING;
  arg->key = translate_arg_key(key);
  arg->value.string = value;
}

void create_int_arg(grpc_arg* args, size_t i,
                    enum supported_arg_key key, int value){
  grpc_arg* arg = args+i;
  arg->type = GRPC_ARG_INTEGER;
  arg->key = translate_arg_key(key);
  arg->value.integer = value;
}

void grpc_auth_context_property_iterator_(
  const grpc_auth_context* ctx, grpc_auth_property_iterator* out){

  *out = grpc_auth_context_property_iterator(ctx);
}

grpc_server_credentials* ssl_server_credentials_create_internal(
  const char* pem_root_certs, const char* pem_key, const char* pem_cert,
  grpc_ssl_client_certificate_request_type force_client_auth){

  grpc_ssl_pem_key_cert_pair pair = {pem_key, pem_cert};
  grpc_server_credentials* creds = grpc_ssl_server_credentials_create_ex(
    pem_root_certs, &pair, 1, force_client_auth, NULL);
  return creds;
}

grpc_channel_credentials* grpc_ssl_credentials_create_internal(
  const char* pem_root_certs, const char* pem_key, const char* pem_cert){

  grpc_channel_credentials* creds;
  if(pem_key && pem_cert){
    grpc_ssl_pem_key_cert_pair pair = {pem_key, pem_cert};
    creds = grpc_ssl_credentials_create(pem_root_certs, &pair, NULL, NULL);
  }
  else{
    creds = grpc_ssl_credentials_create(pem_root_certs, NULL, NULL, NULL);
  }
  return creds;
}

static void haskell_fun_ptr_destroy(void *state){
  hs_free_fun_ptr((HsFunPtr)state);
}

void server_credentials_set_auth_metadata_processor(
  grpc_server_credentials* creds, haskell_auth_process* process){

  grpc_auth_metadata_processor p;
  memset(&p, 0, sizeof(p));
  p.process = process;
  p.destroy = haskell_fun_ptr_destroy;
  p.state = (void*)process;
  grpc_server_credentials_set_auth_metadata_processor(creds, p);
}

//This is a hack to work around GHC being unable to deal with raw struct params.
//This callback is registered as the get_metadata callback for the call, and its
//only job is to cast the void* state pointer to the correct function pointer
//type and call the Haskell function with it.
int metadata_dispatcher(void *state,
 grpc_auth_metadata_context context,
 grpc_credentials_plugin_metadata_cb cb,
 void *user_data,
 grpc_metadata creds_md[GRPC_METADATA_CREDENTIALS_PLUGIN_SYNC_MAX],
 size_t *num_creds_md,
 grpc_status_code *status,
 const char ** error_details) {
  ((haskell_get_metadata*)state)(&context, cb, user_data);
  return 0;
}

grpc_call_credentials* metadata_credentials_create_from_plugin(
  haskell_get_metadata* f){

  grpc_metadata_credentials_plugin p;
  memset(&p, 0, sizeof(p));
  p.get_metadata = metadata_dispatcher;
  p.destroy = haskell_fun_ptr_destroy;
  p.state = (void*)f;
  p.type = "grpc-haskell custom credentials";

  return grpc_metadata_credentials_create_from_plugin(
    p, GRPC_PRIVACY_AND_INTEGRITY, NULL);
}
