//! Checks that the generated client carries the fixture's interface values
//! unchanged. Appended to the generated crate as a test module, so it can
//! read the private statics. `TX3_FIXTURE` names the source TII.

use super::*;
use serde_json::Value;

#[test]
fn embedded_values_match_the_interface() {
    let path = std::env::var("TX3_FIXTURE").expect("TX3_FIXTURE names the source TII");
    let tii: Value = serde_json::from_str(&std::fs::read_to_string(path).unwrap()).unwrap();

    let environment: Value = serde_json::from_str(ENVIRONMENT_SCHEMA).unwrap();
    assert_eq!(environment, tii["environment"]);
    assert_eq!(
        Value::Object(LOCAL_PROFILE.environment.clone()),
        tii["profiles"]["local"]["environment"]
    );
    assert_eq!(
        serde_json::to_value(&*COMPONENT_SCHEMAS).unwrap(),
        tii["components"]["schemas"]
    );
    assert_eq!(*TRANSFER_PARAMS_SCHEMA, tii["transactions"]["transfer"]["params"]);
}
