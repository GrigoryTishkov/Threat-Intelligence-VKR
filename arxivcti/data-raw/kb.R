# Загрузка справочников MITRE ATT&CK (STIX 2.1) и MITRE ATLAS (YAML).
# Версии справочников попадают в условия обработки и в ключ таблиц mappings
# и techniques; при обновлении справочников зафиксируйте их версии в NEWS.md.
library(arxivcti)
cfg <- load_config()
kb_update(cfg)
kb <- load_kb(cfg)          # разбор и эмбеддинги описаний техник (кэш в kb_dir)
print(kb)
store <- open_store(cfg)
store_init(store, cfg)
store_put_techniques(store, kb)
