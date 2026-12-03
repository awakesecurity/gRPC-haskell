#ifndef GRPC_HASKELL
#define GRPC_HASKELL

#include <grpc/grpc.h>
#include <grpc/grpc_security.h>
#include <grpc/impl/codegen/slice.h>
#include <grpc/support/time.h>
#include <grpc/byte_buffer.h>
#include <grpc/byte_buffer_reader.h>

// Some imports have been moved to credentials.h in grpc 1.64
// See: https://github.com/grpc/grpc/pull/36216
#if defined(__has_include)
#  if __has_include(<grpc/credentials.h>)
#    include <grpc/credentials.h>
#  endif
#endif

void grpc_completion_queue_next_(grpc_completion_queue *cq,
                                 gpr_timespec *deadline,
                                 void *reserved, grpc_event *out);

grpc_call *grpc_channel_create_call_(grpc_channel *channel,
                                     grpc_call *parent_call,
                                     uint32_t propagation_mask,
                                     grpc_completion_queue *completion_queue,
                                     const char *method, const char *host,
                                     gpr_timespec *deadline, void *reserved);

size_t grpc_slice_length_(grpc_slice *slice);

uint8_t *grpc_slice_start_(grpc_slice *slice);

size_t byte_buffer_reader_length(grpc_byte_buffer_reader *reader);

void byte_buffer_reader_copy(grpc_byte_buffer_reader *reader, char *dest);

void gpr_now_(gpr_clock_type t, gpr_timespec *out);

int32_t gpr_time_to_millis_(gpr_timespec* t);

void seconds_to_deadline(int64_t seconds, gpr_timespec *out);

void infinite_deadline(gpr_timespec *out);

grpc_metadata* metadata_alloc(size_t n);

void metadata_free(grpc_metadata* m, size_t n);

void set_metadata_key_val(char *key, char *val, size_t val_len,
                          grpc_metadata *arr, size_t i);

grpc_slice* get_metadata_key(grpc_metadata *arr, size_t i);

grpc_slice* get_metadata_val(grpc_metadata *arr, size_t i);

typedef struct grpc_haskell_batch grpc_haskell_batch;

grpc_haskell_batch* batch_create(size_t n_metadata);

void batch_destroy(grpc_haskell_batch* b);

grpc_metadata* batch_send_initial_metadata(grpc_haskell_batch* b, size_t n);

void batch_send_message(grpc_haskell_batch* b, const char *data, size_t len);

void batch_send_close_from_client(grpc_haskell_batch* b);

grpc_metadata* batch_send_status_from_server(grpc_haskell_batch* b, size_t n,
                                             grpc_status_code status,
                                             const char *details, size_t len);

void batch_recv_initial_metadata(grpc_haskell_batch* b);

void batch_recv_message(grpc_haskell_batch* b);

void batch_recv_status_on_client(grpc_haskell_batch* b);

void batch_recv_close_on_server(grpc_haskell_batch* b);

grpc_metadata_array* batch_get_recv_initial_metadata(grpc_haskell_batch* b);

grpc_byte_buffer* batch_get_recv_message(grpc_haskell_batch* b);

grpc_metadata_array* batch_get_recv_trailing_metadata(grpc_haskell_batch* b);

grpc_status_code batch_get_recv_status(grpc_haskell_batch* b);

grpc_slice* batch_get_recv_status_details(grpc_haskell_batch* b);

int batch_get_recv_cancelled(grpc_haskell_batch* b);

grpc_call_error batch_start(grpc_call* call, grpc_haskell_batch* b, void *tag);

typedef struct grpc_haskell_request_call grpc_haskell_request_call;

grpc_haskell_request_call* request_call_create(void);

void request_call_destroy(grpc_haskell_request_call* rc);

grpc_call** request_call_get_call(grpc_haskell_request_call* rc);

gpr_timespec* request_call_get_deadline(grpc_haskell_request_call* rc);

grpc_metadata_array* request_call_get_metadata(grpc_haskell_request_call* rc);

grpc_byte_buffer** request_call_get_payload(grpc_haskell_request_call* rc);

grpc_call_details* request_call_get_details(grpc_haskell_request_call* rc);

grpc_metadata* metadata_array_get_metadata(grpc_metadata_array* arr);

size_t metadata_array_get_count(grpc_metadata_array* arr);

grpc_call* grpc_channel_create_registered_call_(
  grpc_channel *channel, grpc_call *parent_call, uint32_t propagation_mask,
  grpc_completion_queue *completion_queue, void *registered_call_handle,
  gpr_timespec *deadline, void *reserved);

grpc_slice* call_details_get_method(grpc_call_details* details);

grpc_slice* call_details_get_host(grpc_call_details* details);

gpr_timespec* call_details_get_deadline(grpc_call_details* details);

void* grpc_server_register_method_(
  grpc_server* server, const char* method, const char* host,
  grpc_server_register_method_payload_handling payload_handling);

//c2hs doesn't support #const pragmas referring to #define'd strings, so we use
//this enum as a workaround. These are converted into actual GRPC #defines in
// translate_arg_key in grpc_haskell.c.
enum supported_arg_key {
  compression_algorithm_key = 0,
  compression_level_key,
  user_agent_prefix_key,
  user_agent_suffix_key,
  max_receive_message_length_key,
  max_metadata_size_key,
};

grpc_arg* create_arg_array(size_t n);

void create_string_arg(grpc_arg* args, size_t i,
                       enum supported_arg_key key, char* value);

void create_int_arg(grpc_arg* args, size_t i,
                    enum supported_arg_key key, int value);

void destroy_arg_array(grpc_arg* args, size_t n);

void grpc_auth_context_property_iterator_(
  const grpc_auth_context* ctx, grpc_auth_property_iterator* out);

grpc_server_credentials* ssl_server_credentials_create_internal(
  const char* pem_root_certs, const char* pem_key, const char* pem_cert,
  grpc_ssl_client_certificate_request_type force_client_auth);

grpc_channel_credentials* grpc_ssl_credentials_create_internal(
  const char* pem_root_certs, const char* pem_key, const char* pem_cert);

//type of the Haskell callback that we use to process auth metadata on the
//server
typedef void haskell_auth_process(void *state, grpc_auth_context *context,
                                  const grpc_metadata *md, size_t num_md,
                                  grpc_process_auth_metadata_done_cb cb,
                                  void *user_data);

//sets the given Haskell callback as the auth metadata processor of the
//credentials, which free the callback when they are destroyed.
void server_credentials_set_auth_metadata_processor(
  grpc_server_credentials* creds, haskell_auth_process* process);

//type of the Haskell callback that we use to create auth metadata on the client
typedef void haskell_get_metadata(grpc_auth_metadata_context*,
                                  grpc_credentials_plugin_metadata_cb,
                                  void*);

//creates call credentials from the given Haskell callback, which free the
//callback when they are destroyed.
grpc_call_credentials* metadata_credentials_create_from_plugin(
  haskell_get_metadata* f);

#endif //GRPC_HASKELL
