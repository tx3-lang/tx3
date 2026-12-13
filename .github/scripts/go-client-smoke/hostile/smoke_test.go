// Checks that the generated client carries the fixture's interface values
// unchanged. Copied into the generated package, so it can read the
// unexported profile values. TX3_FIXTURE names the source TII.
package protocol

import (
	"encoding/json"
	"os"
	"reflect"
	"testing"
)

func TestEmbeddedValuesMatchTheInterface(t *testing.T) {
	raw, err := os.ReadFile(os.Getenv("TX3_FIXTURE"))
	if err != nil {
		t.Fatal(err)
	}
	var tii struct {
		Environment interface{} `json:"environment"`
		Profiles    map[string]struct {
			Environment map[string]interface{} `json:"environment"`
		} `json:"profiles"`
	}
	if err := json.Unmarshal(raw, &tii); err != nil {
		t.Fatal(err)
	}

	var environment interface{}
	if err := json.Unmarshal([]byte(EnvironmentSchema), &environment); err != nil {
		t.Fatal(err)
	}
	if !reflect.DeepEqual(environment, tii.Environment) {
		t.Fatalf("environment schema changed:\n got %#v\nwant %#v", environment, tii.Environment)
	}
	profile := map[string]interface{}(_LOCAL_PROFILE.Environment)
	if !reflect.DeepEqual(profile, tii.Profiles["local"].Environment) {
		t.Fatalf("local profile changed:\n got %#v\nwant %#v", profile, tii.Profiles["local"].Environment)
	}
}
