//! JavaScript Error adapter for structured graph failures.
#[cfg(feature = "exact-runtime-qa")]
use crate::eval::EvalError;
#[cfg(feature = "exact-runtime-qa")]
use crate::exact_graph::LoadError;
#[cfg(feature = "exact-runtime-qa")]
use crate::operations::certified::DirectionError;
use crate::structured_error::{ErrorCategory, StructuredError};
#[cfg(feature = "exact-runtime-qa")]
use crate::structured_error::{ErrorKind, ErrorStage};
use js_sys::{Array, Error, Object, Reflect};
#[cfg(feature = "exact-runtime-qa")]
use serde_json::json;
use serde_json::Value;
use wasm_bindgen::prelude::*;
use wasm_bindgen::JsCast;

fn to_js(value: &Value, freeze: bool) -> Result<JsValue, JsValue> {
    Ok(match value {
        Value::Null => JsValue::NULL,
        Value::Bool(value) => JsValue::from_bool(*value),
        Value::Number(value) => {
            let value = value.as_f64().expect("finite JSON number");
            if value.abs() > 9_007_199_254_740_991.0 {
                return Err(JsValue::from_str(
                    "wide detail numbers must use decimal strings",
                ));
            }
            JsValue::from_f64(value)
        }
        Value::String(value) => JsValue::from_str(value),
        Value::Array(values) => {
            let array = Array::new();
            for value in values {
                array.push(&to_js(value, freeze)?);
            }
            if freeze {
                Object::freeze(array.unchecked_ref::<Object>());
            }
            array.into()
        }
        Value::Object(values) => {
            let object = Object::new();
            for (key, value) in values {
                Reflect::set(&object, &JsValue::from_str(key), &to_js(value, freeze)?)?;
            }
            if freeze {
                Object::freeze(&object);
            }
            object.into()
        }
    })
}

fn define(object: &Object, name: &str, value: &JsValue, enumerable: bool) -> Result<(), JsValue> {
    let descriptor = Object::new();
    for (key, field) in [
        ("value", value.clone()),
        ("enumerable", JsValue::from_bool(enumerable)),
        ("writable", JsValue::FALSE),
        ("configurable", JsValue::FALSE),
    ] {
        Reflect::set(&descriptor, &JsValue::from_str(key), &field)?;
    }
    Object::define_property(object, &JsValue::from_str(name), &descriptor);
    Ok(())
}

pub(crate) fn error_object(error: &StructuredError) -> Result<JsValue, JsValue> {
    let js_error = Error::new(&error.message);
    js_error.set_name(match error.category() {
        ErrorCategory::Input => "GraphInputError",
        ErrorCategory::Domain => "GraphDomainError",
        ErrorCategory::Resource => "GraphResourceError",
        ErrorCategory::Directional => "GraphDirectionalError",
        ErrorCategory::Solver => "GraphSolverError",
        ErrorCategory::Internal => "GraphRuntimeError",
    });
    let object: &Object = js_error.unchecked_ref();
    let record = error.as_record();
    for (property, key) in [
        ("code", "code"),
        ("category", "category"),
        ("stage", "stage"),
        ("node", "node"),
        ("operand", "operand"),
        ("nameRef", "name"),
        ("field", "field"),
        ("row", "row"),
        ("identifier", "identifier"),
        ("details", "details"),
    ] {
        define(object, property, &to_js(&record[key], true)?, true)?;
    }
    let copy = record.clone();
    let to_json = Closure::<dyn FnMut() -> JsValue>::new(move || {
        to_js(&copy, false).unwrap_or(JsValue::NULL)
    });
    define(object, "toJSON", &to_json.into_js_value(), false)?;
    Ok(js_error.into())
}

#[cfg(feature = "exact-runtime-qa")]
#[wasm_bindgen]
pub fn qa_structured_error(
    code: &str,
    stage: &str,
    node: Option<u32>,
    operand: Option<u32>,
) -> Result<JsValue, JsValue> {
    let kind = ErrorKind::from_code(code).ok_or_else(|| JsValue::from_str("unknown QA code"))?;
    let stage =
        ErrorStage::from_name(stage).ok_or_else(|| JsValue::from_str("unknown QA stage"))?;
    let mut error = match (kind, stage, node, operand) {
        (ErrorKind::UnresolvedSide, ErrorStage::Directional, Some(node), Some(operand)) => {
            StructuredError::from_direction(DirectionError::UnresolvedSide { node, operand })
        }
        (ErrorKind::UnresolvedLimit, ErrorStage::Directional, Some(node), Some(operand)) => {
            StructuredError::from_direction(DirectionError::UnresolvedLimit { node, operand })
        }
        (ErrorKind::DivisionByZero, stage, Some(node), _) => {
            StructuredError::from_eval(stage, EvalError::DivisionByZero(node))
        }
        (ErrorKind::NonfiniteInput, stage, None, _) => StructuredError::from_eval(
            stage,
            EvalError::NonFiniteInput {
                name: "qa".into(),
                value: f64::NAN,
            },
        ),
        (ErrorKind::ResourceLimit, ErrorStage::Directional, None, _) => {
            StructuredError::shape_limit()
        }
        (ErrorKind::InvalidPhaseOut, ErrorStage::Load, Some(node), _) => {
            StructuredError::from_load(LoadError {
                kind: "invalid_phase_out",
                node: Some(node),
                name: None,
                field: Some("base"),
                status: None,
                bracket: None,
            })
            .map_err(|error| JsValue::from_str(error.0))?
        }
        _ => StructuredError::new(kind, stage, "QA structured graph failure".into()),
    };
    error.node = node;
    error.operand = operand;
    if kind == ErrorKind::InvariantFailed {
        error.set_invariant_comparison(9_007_199_254_740_993, 9_007_199_254_740_992, "<=");
    }
    if kind == ErrorKind::BracketExhausted {
        error.details.insert("endpoints".into(), json!([
            {"bits":"3fefffffffffffff","coordinate":{"n":"9999999999999999","d":"10000000000000000"},"residual":{"n":"-1","d":"2"}},
            {"bits":"3ff0000000000000","coordinate":{"n":"1","d":"1"},"residual":{"n":"1","d":"2"}},
        ]));
    }
    error_object(&error)
}
