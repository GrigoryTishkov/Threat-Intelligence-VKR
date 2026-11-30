"""Тонкая обёртка над pika для сервисов на R (вызывается через reticulate).

Задача подтверждается (basic_ack) только после успешной обработки; при сбое
сервиса неподтверждённая задача возвращается в очередь брокером. prefetch=1:
сервис получает задачи по одной, что согласует нагрузку с единственным GPU.
"""
import pika

_consumers = {}


def connect(host, port, vhost, user, password, heartbeat, queues):
    params = pika.ConnectionParameters(
        host=host, port=int(port), virtual_host=vhost,
        credentials=pika.PlainCredentials(user, password),
        heartbeat=int(heartbeat), blocked_connection_timeout=300)
    conn = pika.BlockingConnection(params)
    ch = conn.channel()
    ch.confirm_delivery()
    ch.basic_qos(prefetch_count=1)
    for q in queues:
        ch.queue_declare(queue=q, durable=True)
    return {"conn": conn, "ch": ch}


def publish(mq, queue, body, message_id, attempt):
    mq["ch"].basic_publish(
        exchange="", routing_key=queue, body=body.encode("utf-8"), mandatory=True,
        properties=pika.BasicProperties(
            content_type="application/json", delivery_mode=pika.DeliveryMode.Persistent,
            message_id=message_id, headers={"x-attempt": int(attempt)}))


def next_message(mq, queue, timeout):
    """Следующая задача из очереди или None по истечении timeout секунд."""
    gen = _consumers.get(queue)
    if gen is None:
        gen = mq["ch"].consume(queue, inactivity_timeout=float(timeout))
        _consumers[queue] = gen
    method, props, body = next(gen)
    if method is None:
        return None
    headers = (props.headers or {}) if props is not None else {}
    return {"tag": int(method.delivery_tag), "body": body.decode("utf-8"),
            "redelivered": bool(method.redelivered),
            "attempt": int(headers.get("x-attempt", 0))}


def ack(mq, tag):
    mq["ch"].basic_ack(delivery_tag=int(tag))


def consumers(mq, queue):
    """Число сервисов, получающих задачи из очереди."""
    return int(mq["ch"].queue_declare(queue=queue, passive=True).method.consumer_count)


def delete_queues(mq, queues):
    """Удаление очередей (тесты на общем брокере)."""
    for q in queues:
        mq["ch"].queue_delete(queue=q)


def keepalive(mq):
    """Обслуживание соединения (heartbeat) между длительными операциями."""
    mq["conn"].process_data_events(time_limit=0)


def close(mq):
    try:
        mq["ch"].cancel()
    finally:
        _consumers.clear()
        mq["conn"].close()
