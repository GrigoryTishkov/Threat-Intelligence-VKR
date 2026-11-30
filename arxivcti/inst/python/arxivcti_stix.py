"""Проверка бандла STIX 2.1 официальным валидатором OASIS (вызывается через reticulate).

Валидатор проверяет бандл и каждый объект по JSON-схемам STIX 2.1 и
обязательным требованиям спецификации (MUST); рекомендации (SHOULD)
возвращаются предупреждениями.
"""
import stix2validator
from stix2validator.version import __version__


def validate(text, strict_types=True):
    opts = stix2validator.ValidationOptions(strict_types=bool(strict_types))
    res = stix2validator.validate_string(text, opts)
    results = res if isinstance(res, list) else [res]
    errors, warnings = [], []
    for r in results:
        errors += [str(e) for e in (r.errors or [])]
        warnings += [str(w) for w in (r.warnings or [])]
    return {"valid": all(bool(r.is_valid) for r in results),
            "errors": errors, "warnings": warnings, "validator": __version__}
