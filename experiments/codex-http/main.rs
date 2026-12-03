//! Experiment worker. HTTP implementation comes from the pinned Codex crate.
use codex_http_client::{
    ClientRouteClass, EncodedJsonBody, HttpClientBuilder, HttpClientFactory, HttpTransport,
    OutboundProxyPolicy, Request, RequestBody, RequestCompression, ReqwestTransport,
    TransportError,
};
use futures::StreamExt;
use http::{HeaderMap, HeaderValue, Method};
use serde::Deserialize;
use serde_json::{Value, json};
use sha2::{Digest, Sha256};
use std::{
    collections::HashMap,
    fs::{File, OpenOptions},
    io::Write,
    os::unix::fs::{OpenOptionsExt, PermissionsExt},
    sync::{
        Arc, Mutex,
        atomic::{AtomicU64, Ordering},
    },
    time::{Duration, SystemTime, UNIX_EPOCH},
};
use tokio::{
    io::{AsyncReadExt, AsyncWriteExt},
    net::{UnixListener, UnixStream},
};

const MAX_FRAME: usize = 128 * 1024 * 1024;
const TURN_HEADER: &str = "x-codex-turn-state";
type Failure = Box<dyn std::error::Error + Send + Sync>;

#[derive(Deserialize)]
struct Incoming {
    url: String,
    headers: Vec<(String, String)>,
    body: String,
    turn: String,
    mode: String,
    direct: bool,
    connect_timeout: f64,
    timeout: Option<f64>,
    max_response: Option<usize>,
    compress: bool,
    codex_headers: bool,
}

#[derive(Clone)]
struct Client {
    transport: ReqwestTransport,
    factory: HttpClientFactory,
}

#[derive(Default, Clone)]
struct Turn {
    token: Option<String>,
    input: Vec<String>,
    output: Vec<String>,
    complete: bool,
}

struct Worker {
    clients: Mutex<HashMap<String, Client>>,
    turns: Mutex<HashMap<String, Turn>>,
    log: Mutex<File>,
    next_id: AtomicU64,
    test_loopback: bool,
}

fn hash(bytes: impl AsRef<[u8]>) -> String {
    format!("{:x}", Sha256::digest(bytes.as_ref()))
}

fn item_hashes(value: &Value) -> Vec<String> {
    value
        .as_array()
        .map(|items| items.iter().map(|v| hash(v.to_string())).collect())
        .unwrap_or_default()
}

fn header_hash(headers: &HeaderMap, name: &str) -> Option<String> {
    headers.get(name).map(|v| hash(v.as_bytes()))
}

fn cookie_names(value: Option<&HeaderValue>) -> Vec<String> {
    value
        .and_then(|v| v.to_str().ok())
        .unwrap_or("")
        .split(';')
        .filter_map(|v| v.split_once('=').map(|(name, _)| name.trim().to_owned()))
        .collect()
}

fn log(worker: &Worker, record: &Value) {
    let mut file = worker.log.lock().unwrap();
    // A logging failure must be visible; missing evidence must not look like a clean run.
    if serde_json::to_writer(&mut *file, record).is_err()
        || file.write_all(b"\n").is_err()
        || file.flush().is_err()
    {
        eprintln!("Experiment metrics write failed");
    }
}

async fn frame(
    writer: &mut tokio::net::unix::OwnedWriteHalf,
    tag: u8,
    data: &[u8],
) -> Result<(), Failure> {
    writer.write_u8(tag).await?;
    writer.write_u32(data.len().try_into()?).await?;
    writer.write_all(data).await?;
    Ok(())
}

async fn response_headers(
    writer: &mut tokio::net::unix::OwnedWriteHalf,
    status: u16,
    headers: &HeaderMap,
) -> Result<(), Failure> {
    let values: Vec<_> = headers
        .iter()
        .filter_map(|(k, v)| v.to_str().ok().map(|v| (k.as_str(), v)))
        .collect();
    frame(
        writer,
        b'H',
        &serde_json::to_vec(&json!({"status": status, "headers": values}))?,
    )
    .await
}

impl Worker {
    fn client(&self, request: &Incoming, owner: &str, cookies: bool) -> Result<Client, Failure> {
        let key = format!(
            "{}:{}:{}:{}:{owner}",
            request.url, request.direct, request.connect_timeout, cookies
        );
        let mut clients = self.clients.lock().unwrap();
        if let Some(client) = clients.get(&key) {
            return Ok(client.clone());
        }
        let factory = HttpClientFactory::new(OutboundProxyPolicy::ReqwestDefault);
        let mut builder = HttpClientBuilder::new()
            .without_redirects()
            .without_request_logging();
        if request.connect_timeout > 0.0 {
            builder = builder.connect_timeout(Duration::from_secs_f64(request.connect_timeout));
        }
        if cookies {
            builder = builder.with_chatgpt_cloudflare_cookie_store();
        }
        // Use Codex's builders and CA handling, keeping Ende's chosen proxy policy.
        let client = if request.direct {
            builder.build_direct()?
        } else {
            builder.build_respecting_outbound_proxy_policy(
                &factory,
                &request.url,
                ClientRouteClass::Api,
            )?
        };
        let client = Client {
            transport: ReqwestTransport::from_http_client(client),
            factory,
        };
        clients.insert(key, client.clone());
        Ok(client)
    }
}

// Keep only one incomplete SSE event; do not save response text or encrypted reasoning.
#[derive(Default)]
struct UsageObserver {
    pending: Vec<u8>,
    response: Option<Value>,
    overflow: bool,
}

impl UsageObserver {
    fn push(&mut self, chunk: &[u8]) {
        self.pending.extend_from_slice(chunk);
        while let Some(end) = self.pending.iter().position(|&c| c == b'\n') {
            let line: Vec<u8> = self.pending.drain(..=end).collect();
            if let Some(data) = line.strip_prefix(b"data:") {
                if let Ok(event) = serde_json::from_slice::<Value>(data) {
                    if matches!(
                        event["type"].as_str(),
                        Some("response.completed" | "response.done")
                    ) {
                        self.response = event.get("response").cloned();
                    }
                }
            }
        }
        if self.pending.len() > 16 * 1024 * 1024 {
            self.overflow = true;
            self.pending.clear();
        }
    }
}

async fn request(
    worker: &Worker,
    incoming: Incoming,
    id: u64,
    writer: &mut tokio::net::unix::OwnedWriteHalf,
) -> Result<(), Failure> {
    if !["transport", "cookies", "turn-state", "codex"].contains(&incoming.mode.as_str()) {
        return Err("Invalid experiment mode".into());
    }
    let url = codex_http_client::validate_endpoint_url(&incoming.url, "inference")?;
    let loopback = url.scheme() == "http"
        && matches!(url.host_str(), Some("127.0.0.1" | "localhost" | "[::1]"));
    if incoming.url != "https://chatgpt.com/backend-api/codex/responses"
        && incoming.url != "https://api.openai.com/v1/responses"
        && !(worker.test_loopback && loopback)
    {
        return Err("Unexpected endpoint".into());
    }
    let body: Value = serde_json::from_str(&incoming.body)?;
    let mut headers = HeaderMap::new();
    for (name, value) in &incoming.headers {
        headers.insert(
            http::header::HeaderName::from_bytes(name.as_bytes())?,
            HeaderValue::from_str(value)?,
        );
    }
    if headers.contains_key(TURN_HEADER) {
        return Err("Turn header is experiment-owned".into());
    }
    let cookies = matches!(incoming.mode.as_str(), "cookies" | "codex");
    let turn_state = matches!(incoming.mode.as_str(), "turn-state" | "codex");
    // Access-token changes deliberately get fresh turn state. Never key only by job id.
    let owner = hash(format!(
        "{:?}:{:?}:{:?}",
        header_hash(&headers, "authorization"),
        header_hash(&headers, "chatgpt-account-id"),
        incoming.url
    ));
    let key = hash(format!(
        "{owner}:{:?}:{}:{}",
        header_hash(&headers, "session-id"),
        incoming.turn,
        incoming.mode
    ));
    let previous = worker
        .turns
        .lock()
        .unwrap()
        .get(&key)
        .cloned()
        .unwrap_or_default();
    if turn_state {
        if let Some(token) = &previous.token {
            headers.insert(TURN_HEADER, HeaderValue::from_str(token)?);
        }
    }
    if incoming.codex_headers {
        headers.insert("originator", HeaderValue::from_static("codex_cli_rs"));
        headers.insert(
            "user-agent",
            HeaderValue::from_static("codex_cli_rs/0.166.0 (Ende HTTP experiment)"),
        );
        if let Some(session) = headers.get("session-id").cloned() {
            headers.insert("x-client-request-id", session.clone());
            headers.insert("thread-id", session);
        }
    }
    let client = worker.client(&incoming, &owner, cookies)?;
    let input = item_hashes(&body["input"]);
    let preserved = previous
        .complete
        .then(|| input.starts_with(&previous.input));
    let replayed = previous.complete.then(|| {
        input
            .get(previous.input.len()..)
            .is_some_and(|suffix| preserved == Some(true) && suffix.starts_with(&previous.output))
    });
    let cookie = cookies
        .then(|| {
            client
                .factory
                .chatgpt_cookie_header(&incoming.url.parse().unwrap())
        })
        .flatten();
    let fields: serde_json::Map<String, Value> = body
        .as_object()
        .ok_or("Expected JSON object")?
        .iter()
        .filter(|(k, _)| *k != "input")
        .map(|(k, v)| (k.clone(), json!(hash(v.to_string()))))
        .collect();
    let header_fingerprints: serde_json::Map<String, Value> = headers
        .iter()
        .map(|(k, v)| (k.to_string(), json!(hash(v.as_bytes()))))
        .collect();
    let mut record = json!({"event": "started", "request": id, "mode": incoming.mode,
        "started_at": SystemTime::now().duration_since(UNIX_EPOCH)?.as_secs_f64(),
        "turn": key, "body_sha256": hash(&incoming.body), "non_input_fields": fields,
        "input_hashes": input, "previous_input_preserved": preserved,
        "previous_response_replayed": replayed, "header_fingerprints": header_fingerprints,
        "turn_state_sent": header_hash(&headers, TURN_HEADER),
        "cookie_names_sent": cookie_names(cookie.as_ref()),
        "cookie_sha256_sent": cookie.as_ref().map(|v| hash(v.as_bytes())),
        "reasoning_effort_requested": body["reasoning"]["effort"],
        "compression": incoming.compress, "codex_headers": incoming.codex_headers});
    log(worker, &record);
    let mut req = Request::new(Method::POST, incoming.url.clone());
    req.headers = headers;
    if incoming.compress {
        req.body = Some(RequestBody::EncodedJson(EncodedJsonBody::encode(&body)?));
        req.compression = RequestCompression::Zstd;
    } else {
        req.body = Some(RequestBody::Raw(incoming.body.into_bytes().into()));
    }
    req.timeout = incoming
        .timeout
        .filter(|v| *v > 0.0)
        .map(Duration::from_secs_f64);
    req.response_body_limit_bytes = incoming.max_response;
    let result = client.transport.stream(req).await;
    let mut response = match result {
        Ok(response) => response,
        Err(TransportError::Http {
            status,
            headers,
            body,
            ..
        }) => {
            let headers = headers.unwrap_or_default();
            record["event"] = json!("http_error");
            record["status"] = json!(status.as_u16());
            log(worker, &record);
            response_headers(writer, status.as_u16(), &headers).await?;
            if let Some(body) = body {
                frame(writer, b'D', body.as_bytes()).await?;
            }
            return frame(writer, b'F', b"").await;
        }
        Err(_) => return Err("Codex transport failed".into()),
    };
    let received = response
        .headers
        .get(TURN_HEADER)
        .and_then(|v| v.to_str().ok())
        .map(str::to_owned);
    if turn_state {
        let mut turns = worker.turns.lock().unwrap();
        // Match Codex's OnceLock: retain the first response token, never rotate it mid-turn.
        let turn = turns.entry(key.clone()).or_default();
        if turn.token.is_none() {
            turn.token = received.clone();
        }
    }
    record["status"] = json!(response.status.as_u16());
    record["turn_state_received"] = json!(received.as_ref().map(hash));
    record["set_cookie_names"] = json!(
        response
            .headers
            .get_all("set-cookie")
            .iter()
            .filter_map(|v| v.to_str().ok()?.split_once('=').map(|(n, _)| n.to_owned()))
            .collect::<Vec<_>>()
    );
    for name in ["x-request-id", "cf-ray"] {
        record[name] = json!(response.headers.get(name).and_then(|v| v.to_str().ok()));
    }
    response_headers(writer, response.status.as_u16(), &response.headers).await?;
    let mut observer = UsageObserver::default();
    while let Some(chunk) = response.bytes.next().await {
        let chunk = chunk.map_err(|_| "Codex response stream failed")?;
        observer.push(&chunk);
        frame(writer, b'D', &chunk).await?;
    }
    record["event"] = json!("finished");
    record["observer_overflow"] = json!(observer.overflow);
    if let Some(response) = observer.response {
        let output = item_hashes(&response["output"]);
        record["response_id"] = response["id"].clone();
        record["model"] = response["model"].clone();
        record["reasoning_effort_returned"] = response["reasoning"]["effort"].clone();
        record["usage"] = response["usage"].clone();
        record["output_hashes"] = json!(output);
        let mut turns = worker.turns.lock().unwrap();
        let turn = turns.entry(key).or_default();
        turn.input = input;
        turn.output = output;
        turn.complete = true;
    }
    log(worker, &record);
    frame(writer, b'F', b"").await
}

async fn connection(worker: Arc<Worker>, stream: UnixStream) -> Result<(), Failure> {
    let (mut reader, mut writer) = stream.into_split();
    let size = reader.read_u32().await? as usize;
    if size > MAX_FRAME {
        return Err("Request frame too large".into());
    }
    let mut data = vec![0; size];
    reader.read_exact(&mut data).await?;
    let incoming: Incoming = serde_json::from_slice(&data)?;
    let id = worker.next_id.fetch_add(1, Ordering::Relaxed);
    let mut cancelled = [0; 1];
    tokio::select! {
        result = request(&worker, incoming, id, &mut writer) => {
            if result.is_err() {
                log(&worker, &json!({"event": "transport_error", "request": id}));
                let _ = frame(&mut writer, b'E', b"").await;
            }
        }
        _ = reader.read(&mut cancelled) => {
            // Closing the adapter drops the in-flight future, including its response body.
            log(&worker, &json!({"event": "cancelled", "request": id}));
        }
    }
    Ok(())
}

#[tokio::main]
async fn main() -> Result<(), Failure> {
    let args: Vec<String> = std::env::args().collect();
    if args.len() < 3 {
        return Err("Usage: ende-codex-http SOCKET METRICS [--test-loopback]".into());
    }
    let listener = UnixListener::bind(&args[1])?;
    std::fs::set_permissions(&args[1], std::fs::Permissions::from_mode(0o600))?;
    let log_file = OpenOptions::new()
        .create_new(true)
        .write(true)
        .mode(0o600)
        .open(&args[2])?;
    let worker = Arc::new(Worker {
        clients: Mutex::new(HashMap::new()),
        turns: Mutex::new(HashMap::new()),
        log: Mutex::new(log_file),
        next_id: AtomicU64::new(1),
        test_loopback: args.get(3).is_some_and(|v| v == "--test-loopback"),
    });
    println!("ready");
    loop {
        let (stream, _) = listener.accept().await?;
        let worker = Arc::clone(&worker);
        tokio::spawn(async move {
            if connection(worker, stream).await.is_err() {
                eprintln!("Invalid bridge connection");
            }
        });
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn actual_codex_cookie_store_retains_only_infrastructure_with_scope_and_expiry() {
        let factory = HttpClientFactory::new(OutboundProxyPolicy::ReqwestDefault);
        let uri = "https://ende-http-test.chatgpt.com/backend-api/codex/responses"
            .parse()
            .unwrap();
        let mut headers = HeaderMap::new();
        headers.append(
            "set-cookie",
            HeaderValue::from_static("__oailb=route; Path=/backend-api; Secure; Max-Age=3600"),
        );
        headers.append(
            "set-cookie",
            HeaderValue::from_static("__cflb=edge; Path=/backend-api; Secure; Max-Age=3600"),
        );
        headers.append(
            "set-cookie",
            HeaderValue::from_static("account_session=private; Path=/; Secure"),
        );
        factory.store_chatgpt_response_cookies(&uri, &headers);
        let cookies = factory.chatgpt_cookie_header(&uri).unwrap();
        let mut names = cookie_names(Some(&cookies));
        names.sort();
        assert_eq!(names, ["__cflb", "__oailb"]);
        assert!(
            factory
                .chatgpt_cookie_header(&"https://ende-http-test.chatgpt.com/".parse().unwrap())
                .is_none()
        );
        assert!(
            factory
                .chatgpt_cookie_header(
                    &"https://api.openai.com/backend-api/codex/responses"
                        .parse()
                        .unwrap()
                )
                .is_none()
        );
        headers.clear();
        headers.append(
            "set-cookie",
            HeaderValue::from_static("__oailb=; Path=/backend-api; Secure; Max-Age=0"),
        );
        headers.append(
            "set-cookie",
            HeaderValue::from_static("__cflb=; Path=/backend-api; Secure; Max-Age=0"),
        );
        factory.store_chatgpt_response_cookies(&uri, &headers);
        assert!(factory.chatgpt_cookie_header(&uri).is_none());
    }

    #[test]
    fn usage_observer_preserves_numeric_zero_across_split_sse_chunks() {
        let mut observer = UsageObserver::default();
        let event = b"data: {\"type\":\"response.completed\",\"response\":{\"usage\":{\"input_tokens_details\":{\"cached_tokens\":0}}}}\r\n\r\n";
        for chunk in event.chunks(3) {
            observer.push(chunk);
        }
        assert_eq!(
            observer.response.unwrap()["usage"]["input_tokens_details"]["cached_tokens"],
            0
        );
    }
}
