<?php

/**
 * @file
 * Standalone tests of which follow-ups a created node closes.
 *
 * Runs without Drupal bootstrap: hedley_case_management.module is loaded
 * directly, and nodes are held in memory. New nodes get rising node IDs, so
 * the order nodes are created in is the order they reached the server.
 */

define('LANGUAGE_NONE', 'und');
define('NODE_PUBLISHED', 1);

require_once dirname(__DIR__) . '/hedley_case_management.module';
require_once dirname(dirname(__DIR__)) . '/hedley_reports/tests/assertions.inc';

/**
 * The in-memory stand-in for an entity query over the stored nodes.
 */
class HedleyCaseManagementFakeQuery {

  /**
   * The conditions, each a function of a node returning TRUE when it matches.
   *
   * @var array
   */
  protected $conditions = [];

  /**
   * Whether closed follow-ups are left out.
   *
   * @var bool
   */
  protected $excludeResolved = FALSE;

  /**
   * Maximal number of results; NULL when the query sets no range.
   *
   * @var int|null
   */
  protected $limit = NULL;

  /**
   * Adds a condition on the bundle; the entity type is always node.
   */
  public function entityCondition($name, $value, $operator = NULL) {
    if ($name === 'bundle') {
      $bundles = is_array($value) ? $value : [$value];
      $this->conditions[] = function ($node) use ($bundles) {
        return in_array($node->type, $bundles);
      };
    }
    return $this;
  }

  /**
   * Adds a condition on a node property.
   */
  public function propertyCondition($name, $value, $operator = '=') {
    $this->conditions[] = function ($node) use ($name, $value, $operator) {
      return compare_values($node->{$name}, $value, $operator);
    };
    return $this;
  }

  /**
   * Adds a condition on a field; a node without the field never matches.
   *
   * As in Drupal 7, this holds for every operator: the field's table is inner
   * joined, so '<>' and 'NOT IN' leave out nodes with no value as well.
   */
  public function fieldCondition($field, $column, $value, $operator = NULL) {
    $this->conditions[] = function ($node) use ($field, $column, $value, $operator) {
      if (empty($node->{$field}[LANGUAGE_NONE][0][$column])) {
        return FALSE;
      }
      $operator = $operator ?: (is_array($value) ? 'IN' : '=');
      return compare_values($node->{$field}[LANGUAGE_NONE][0][$column], $value, $operator);
    };
    return $this;
  }

  /**
   * Honours the query tag that leaves out closed follow-ups.
   *
   * A tag nobody alters does nothing in Drupal. One the module alters has to
   * be taught to this stand-in, so it fails loudly instead of being ignored.
   */
  public function addTag($tag) {
    if ($tag === 'exclude_resolved') {
      $this->excludeResolved = TRUE;
    }
    elseif (function_exists('hedley_case_management_query_' . $tag . '_alter')) {
      throw new Exception("The query stand-in does not know the tag $tag.");
    }
    return $this;
  }

  /**
   * Limits the number of results.
   */
  public function range($start, $length) {
    $this->limit = $length;
    return $this;
  }

  /**
   * Returns the matching nodes, keyed by node ID under 'node'.
   */
  public function execute() {
    $matching = [];
    foreach ($GLOBALS['nodes'] as $nid => $node) {
      if ($this->excludeResolved && !empty($node->field_date_concluded)) {
        continue;
      }
      foreach ($this->conditions as $condition) {
        if (!$condition($node)) {
          continue 2;
        }
      }
      $matching[$nid] = $node;
    }
    if (empty($matching)) {
      return [];
    }
    return ['node' => array_slice($matching, 0, $this->limit, TRUE)];
  }

}

/**
 * The in-memory stand-in for a field reached through a wrapper.
 */
class HedleyCaseManagementFakeField {

  /**
   * The node holding the field.
   *
   * @var object
   */
  protected $node;

  /**
   * The field's name.
   *
   * @var string
   */
  protected $name;

  /**
   * Holds the node and the field name.
   */
  public function __construct($node, $name) {
    $this->node = $node;
    $this->name = $name;
  }

  /**
   * Returns the referenced node's ID.
   */
  public function getIdentifier() {
    return $this->node->{$this->name}[LANGUAGE_NONE][0]['target_id'] ?? NULL;
  }

  /**
   * Returns the field's value.
   */
  public function value() {
    return $this->node->{$this->name}[LANGUAGE_NONE][0]['value'] ?? NULL;
  }

  /**
   * Sets the field's value.
   */
  public function set($value) {
    $this->node->{$this->name}[LANGUAGE_NONE][0]['value'] = $value;
  }

  /**
   * Follows the reference to a field of the referenced node.
   */
  public function __get($name) {
    return new HedleyCaseManagementFakeField($GLOBALS['nodes'][$this->getIdentifier()], $name);
  }

}

/**
 * The in-memory stand-in for an entity metadata wrapper.
 */
class HedleyCaseManagementFakeWrapper {

  /**
   * The wrapped node.
   *
   * @var object
   */
  protected $node;

  /**
   * Holds the node.
   */
  public function __construct($node) {
    $this->node = $node;
  }

  /**
   * Returns a field of the node.
   */
  public function __get($name) {
    return new HedleyCaseManagementFakeField($this->node, $name);
  }

  /**
   * Nodes are already in memory, so there is nothing to save.
   */
  public function save() {
  }

}

/**
 * Compares a stored value with a query's value.
 */
function compare_values($stored, $value, $operator) {
  switch ($operator) {
    case 'IN':
      return in_array($stored, $value);

    case '<':
      return $stored < $value;

    case '<=':
      return $stored <= $value;

    case '>':
      return $stored > $value;

    case '>=':
      return $stored >= $value;

    case '<>':
    case '!=':
      return $stored != $value;

    case 'NOT IN':
      return !in_array($stored, $value);

    case '=':
      return $stored == $value;

    default:
      throw new Exception("The query stand-in does not know the operator $operator.");
  }
}

/**
 * Stands in for the module's query factory.
 */
function hedley_general_create_entity_field_query_excluding_deleted() {
  return new HedleyCaseManagementFakeQuery();
}

/**
 * Stands in for the helper that cuts a stored date down to its day.
 */
function hedley_restful_timestamp_only_date($value) {
  return explode(' ', $value)[0];
}

/**
 * Stands in for the entity API's wrapper factory.
 */
function entity_metadata_wrapper($type, $node) {
  return new HedleyCaseManagementFakeWrapper(is_object($node) ? $node : $GLOBALS['nodes'][$node]);
}

/**
 * Stands in for the lookup of an illness's or pregnancy's encounters.
 */
function hedley_person_load_individual_participant_encounters_ids($participant) {
  $encounters = [];
  foreach ($GLOBALS['nodes'] as $nid => $node) {
    if (($node->field_individual_participant[LANGUAGE_NONE][0]['target_id'] ?? NULL) === $participant) {
      $encounters[] = $nid;
    }
  }
  return $encounters;
}

/**
 * Stores a node with the next node ID.
 *
 * @param string $type
 *   The bundle.
 * @param array $references
 *   The reference fields, field name to node ID.
 * @param array $values
 *   The value fields, field name to value.
 *
 * @return object
 *   The stored node.
 */
function store_node($type, array $references = [], array $values = []) {
  $node = new stdClass();
  $node->nid = ++$GLOBALS['last_nid'];
  $node->type = $type;
  $node->status = NODE_PUBLISHED;
  foreach ($references as $field => $target) {
    $node->{$field}[LANGUAGE_NONE][0]['target_id'] = $target;
  }
  foreach ($values as $field => $value) {
    $node->{$field}[LANGUAGE_NONE][0]['value'] = $value;
  }
  $GLOBALS['nodes'][$node->nid] = $node;
  return $node;
}

/**
 * Stores a node, and runs the module's reaction to its creation.
 */
function upload_node($type, array $references = [], array $values = []) {
  $node = store_node($type, $references, $values);
  hedley_case_management_node_insert($node);
  return $node;
}

/**
 * Whether a follow-up was closed.
 */
function is_closed($follow_up) {
  return !empty($follow_up->field_date_concluded[LANGUAGE_NONE][0]['value']);
}

/**
 * The date stored by the app for a day.
 */
function stored_date($day) {
  return $day . ' 00:00:00';
}

/**
 * Sets up a person with a participant and a first encounter of a list.
 *
 * @param array $list
 *   The list, from follow_up_lists().
 *
 * @return array
 *   Node IDs: person, participant and encounter.
 */
function set_up_patient(array $list) {
  $person = store_node('person');
  $participant = store_node('individual_participant', ['field_person' => $person->nid]);
  $encounter = store_node($list['encounter'], ['field_individual_participant' => $participant->nid], $list['encounter_values'] + ['field_scheduled_date' => stored_date('2026-01-01')]);

  if ($list['encounter'] === 'acute_illness_encounter') {
    // An illness with a single encounter has no follow-ups to close.
    store_node($list['encounter'], ['field_individual_participant' => $participant->nid], ['field_scheduled_date' => stored_date('2026-01-02')]);
  }

  return [
    'person' => $person->nid,
    'participant' => $participant->nid,
    'encounter' => $encounter->nid,
  ];
}

/**
 * Uploads a follow-up, dated on a day.
 *
 * @param string $bundle
 *   The follow-up bundle.
 * @param array $patient
 *   The patient, from set_up_patient().
 * @param string $day
 *   The follow-up's date.
 * @param string|null $diagnosis
 *   The diagnosis of an Acute Illness follow-up; NULL when none is stored.
 *
 * @return object
 *   The follow-up node.
 */
function upload_follow_up($bundle, array $patient, $day, $diagnosis = 'pneumonia') {
  $references = ['field_person' => $patient['person']];
  $values = ['field_date_measured' => stored_date($day)];
  if ($bundle === 'acute_illness_follow_up') {
    $references['field_acute_illness_encounter'] = $patient['encounter'];
    if ($diagnosis !== NULL) {
      $values['field_acute_illness_diagnosis'] = $diagnosis;
    }
  }
  $follow_up = upload_node($bundle, $references, $values);
  if ($bundle === 'acute_illness_follow_up' && $diagnosis === NULL) {
    // Once stored, Drupal loads a field with no value as an empty array.
    $follow_up->field_acute_illness_diagnosis = [];
  }
  return $follow_up;
}

/**
 * Uploads an encounter of a list, dated on a day.
 *
 * @param array $list
 *   The list, from follow_up_lists().
 * @param array $patient
 *   The patient, from set_up_patient().
 * @param string $day
 *   The encounter's date.
 *
 * @return object
 *   The encounter node.
 */
function upload_encounter(array $list, array $patient, $day) {
  return upload_node($list['encounter'], ['field_individual_participant' => $patient['participant']], $list['encounter_values'] + ['field_scheduled_date' => stored_date($day)]);
}

/**
 * Sets up a person with an illness seen once, who is also a TB participant.
 *
 * @return array
 *   Node IDs: person, participant (the illness), encounter (its first visit)
 *   and tb_participant.
 */
function set_up_illness() {
  $person = store_node('person');
  $illness = store_node('individual_participant', ['field_person' => $person->nid]);
  $encounter = store_node('acute_illness_encounter', ['field_individual_participant' => $illness->nid], ['field_scheduled_date' => stored_date('2026-01-01')]);
  $tb_participant = store_node('individual_participant', ['field_person' => $person->nid]);

  return [
    'person' => $person->nid,
    'participant' => $illness->nid,
    'encounter' => $encounter->nid,
    'tb_participant' => $tb_participant->nid,
  ];
}

/**
 * Adds a second illness, seen once, to a person from set_up_illness().
 *
 * @return array
 *   The same node IDs as set_up_illness(), for the second illness.
 */
function add_illness(array $patient) {
  $illness = store_node('individual_participant', ['field_person' => $patient['person']]);
  $encounter = store_node('acute_illness_encounter', ['field_individual_participant' => $illness->nid], ['field_scheduled_date' => stored_date('2026-01-01')]);

  return [
    'participant' => $illness->nid,
    'encounter' => $encounter->nid,
  ] + $patient;
}

/**
 * Uploads a visit, with its date exactly as given.
 *
 * @param string $type
 *   The encounter bundle.
 * @param int $participant
 *   The participant's node ID.
 * @param string $date
 *   The stored date, with or without a time.
 *
 * @return object
 *   The encounter node.
 */
function upload_visit($type, $participant, $date) {
  return upload_node($type, ['field_individual_participant' => $participant], ['field_scheduled_date' => $date]);
}

/**
 * Uploads an Acute Illness follow-up recorded at a second visit.
 *
 * The second visit is stored without running the module, so that only the
 * follow-up can close anything.
 *
 * @return object
 *   The follow-up node.
 */
function upload_follow_up_of_second_visit(array $patient, $day, $diagnosis) {
  $second_visit = store_node('acute_illness_encounter', ['field_individual_participant' => $patient['participant']], ['field_scheduled_date' => stored_date($day)]);
  return upload_follow_up('acute_illness_follow_up', ['encounter' => $second_visit->nid] + $patient, $day, $diagnosis);
}

/**
 * Updates a participant, and runs the module's reaction to the update.
 *
 * @param int $nid
 *   The participant's node ID.
 * @param string $encounter_type
 *   The participant's encounter type.
 * @param string|null $outcome
 *   The outcome to record; NULL when the update records none.
 */
function update_participant($nid, $encounter_type, $outcome) {
  $participant = $GLOBALS['nodes'][$nid];
  $participant->field_encounter_type[LANGUAGE_NONE][0]['value'] = $encounter_type;
  $participant->original = clone $participant;
  if ($outcome !== NULL) {
    $participant->field_outcome[LANGUAGE_NONE][0]['value'] = $outcome;
  }
  hedley_case_management_node_update($participant);
}

/**
 * The six Case Management lists.
 *
 * @return array
 *   Per list: the bundles of its follow-ups, and the encounter that closes
 *   them. The Immunization list has no follow-up that closes others.
 */
function follow_up_lists() {
  return [
    'Child Nutrition' => [
      'bundles' => ['follow_up', 'nutrition_follow_up', 'well_child_follow_up'],
      'encounter' => 'home_visit_encounter',
      'encounter_values' => [],
      'closing_follow_up' => TRUE,
    ],
    'Immunization' => [
      'bundles' => ['well_child_next_visit'],
      'encounter' => 'well_child_encounter',
      'encounter_values' => ['field_well_child_encounter_type' => 'pediatric-care'],
      'closing_follow_up' => FALSE,
    ],
    'Acute Illness' => [
      'bundles' => ['acute_illness_follow_up'],
      'encounter' => 'acute_illness_encounter',
      'encounter_values' => [],
      'closing_follow_up' => TRUE,
    ],
    'Antenatal' => [
      'bundles' => ['prenatal_follow_up'],
      'encounter' => 'prenatal_encounter',
      'encounter_values' => ['field_prenatal_encounter_type' => 'chw-1'],
      'closing_follow_up' => TRUE,
    ],
    'Tuberculosis' => [
      'bundles' => ['tuberculosis_follow_up'],
      'encounter' => 'tuberculosis_encounter',
      'encounter_values' => [],
      'closing_follow_up' => TRUE,
    ],
    'HIV' => [
      'bundles' => ['hiv_follow_up'],
      'encounter' => 'hiv_encounter',
      'encounter_values' => [],
      'closing_follow_up' => TRUE,
    ],
  ];
}

$GLOBALS['nodes'] = [];
$GLOBALS['last_nid'] = 0;

$passed = 0;
$failed = 0;

$newer = '2026-03-10';
$older = '2026-02-01';
$later = '2026-04-20';

$lists = follow_up_lists();
foreach ($lists as $name => $list) {
  foreach ($list['bundles'] as $bundle) {
    $label = "$name ($bundle)";

    // A closing record can be an encounter or, on most lists, a follow-up.
    $closers = [
      'encounter' => function ($patient, $day) use ($list) {
        return upload_encounter($list, $patient, $day);
      },
    ];
    if ($list['closing_follow_up']) {
      $closers['follow-up'] = function ($patient, $day) use ($bundle) {
        return upload_follow_up($bundle, $patient, $day);
      };
    }

    foreach ($closers as $kind => $upload_closer) {
      $patient = set_up_patient($list);
      $follow_up = upload_follow_up($bundle, $patient, $newer);
      $upload_closer($patient, $older);
      assert_same(is_closed($follow_up), FALSE, "$label: a late $kind dated earlier leaves the newer follow-up open", $passed, $failed);

      $patient = set_up_patient($list);
      $follow_up = upload_follow_up($bundle, $patient, $newer);
      $upload_closer($patient, $newer);
      assert_same(is_closed($follow_up), TRUE, "$label: a $kind dated the same day closes the follow-up", $passed, $failed);

      $patient = set_up_patient($list);
      $follow_up = upload_follow_up($bundle, $patient, $newer);
      $upload_closer($patient, $later);
      assert_same(is_closed($follow_up), TRUE, "$label: a $kind dated later closes the follow-up", $passed, $failed);

      $patient = set_up_patient($list);
      $upload_closer($patient, $older);
      $follow_up = upload_follow_up($bundle, $patient, $newer);
      assert_same(is_closed($follow_up), FALSE, "$label: a follow-up reaching the server after the $kind stays open", $passed, $failed);

      $patient = set_up_patient($list);
      $upload_closer($patient, $newer);
      $follow_up = upload_follow_up($bundle, $patient, $older);
      assert_same(is_closed($follow_up), FALSE, "$label: a follow-up dated earlier, reaching the server after the $kind, stays open", $passed, $failed);

      // The late record and its own follow-up arrive after the newer one.
      $patient = set_up_patient($list);
      $newer_follow_up = upload_follow_up($bundle, $patient, $newer);
      $upload_closer($patient, $older);
      $late_follow_up = upload_follow_up($bundle, $patient, $older);
      $upload_closer($patient, $later);
      assert_same(is_closed($newer_follow_up), TRUE, "$label: a later $kind closes the newer follow-up", $passed, $failed);
      assert_same(is_closed($late_follow_up), TRUE, "$label: a later $kind closes the follow-up of the late upload", $passed, $failed);
    }
  }
}

// Devices upload encounters with a date and no time.
$list = $lists['Immunization'];
$patient = set_up_patient($list);
$follow_up = upload_follow_up('well_child_next_visit', $patient, $newer);
upload_node($list['encounter'], ['field_individual_participant' => $patient['participant']], $list['encounter_values'] + ['field_scheduled_date' => $older]);
assert_same(is_closed($follow_up), FALSE, 'A late encounter uploaded with no time leaves the newer follow-up open', $passed, $failed);
upload_node($list['encounter'], ['field_individual_participant' => $patient['participant']], $list['encounter_values'] + ['field_scheduled_date' => $newer]);
assert_same(is_closed($follow_up), TRUE, 'An encounter uploaded with no time, dated the same day, closes the follow-up', $passed, $failed);

// Another person's follow-up is never closed.
$list = $lists['Immunization'];
$patient = set_up_patient($list);
$other = set_up_patient($list);
$follow_up = upload_follow_up('well_child_next_visit', $other, $newer);
upload_encounter($list, $patient, $later);
assert_same(is_closed($follow_up), FALSE, "Another person's follow-up stays open", $passed, $failed);

// Acute Illness: only the same illness's follow-ups close.
$list = $lists['Acute Illness'];
$patient = set_up_patient($list);
$other_illness = store_node('individual_participant', ['field_person' => $patient['person']]);
$other_encounter = store_node('acute_illness_encounter', ['field_individual_participant' => $other_illness->nid], ['field_scheduled_date' => stored_date('2026-01-01')]);
$follow_up = upload_follow_up('acute_illness_follow_up', ['encounter' => $other_encounter->nid] + $patient, $newer);
upload_encounter($list, $patient, $later);
assert_same(is_closed($follow_up), FALSE, 'A later encounter of another illness leaves the follow-up open', $passed, $failed);

// An Acute Illness follow-up of suspected Tuberculosis is on the TB list.
$tb_list = $lists['Tuberculosis'];
$tb_cases = [
  [$older, FALSE, 'dated earlier leaves it open'],
  [$later, TRUE, 'dated later closes it'],
];
foreach ($tb_cases as [$day, $closed, $outcome]) {
  $patient = set_up_patient($tb_list);
  $illness = set_up_patient($list);
  $follow_up = upload_node('acute_illness_follow_up', [
    'field_person' => $patient['person'],
    'field_acute_illness_encounter' => $illness['encounter'],
  ], [
    'field_date_measured' => stored_date($newer),
    'field_acute_illness_diagnosis' => 'tuberculosis-suspect',
  ]);
  upload_encounter($tb_list, $patient, $day);
  assert_same(is_closed($follow_up), $closed, "A Tuberculosis encounter $outcome: suspected Tuberculosis follow-up", $passed, $failed);
}

// Encounters that close nothing.
$list = $lists['Antenatal'];
$patient = set_up_patient($list);
$follow_up = upload_follow_up('prenatal_follow_up', $patient, $newer);
upload_node('prenatal_encounter', ['field_individual_participant' => $patient['participant']], [
  'field_prenatal_encounter_type' => 'nurse',
  'field_scheduled_date' => stored_date($later),
]);
assert_same(is_closed($follow_up), FALSE, 'A nurse antenatal encounter closes nothing', $passed, $failed);

$list = $lists['Immunization'];
$patient = set_up_patient($list);
$follow_up = upload_follow_up('well_child_next_visit', $patient, $newer);
upload_node('well_child_encounter', ['field_individual_participant' => $patient['participant']], [
  'field_well_child_encounter_type' => 'newborn-exam',
  'field_scheduled_date' => stored_date($later),
]);
assert_same(is_closed($follow_up), FALSE, 'A newborn exam closes nothing', $passed, $failed);

// A follow-up already closed stays closed, with its closing date.
$patient = set_up_patient($list);
$follow_up = upload_follow_up('well_child_next_visit', $patient, $newer);
$follow_up->field_date_concluded[LANGUAGE_NONE][0]['value'] = 'closed earlier';
upload_encounter($list, $patient, $older);
upload_encounter($list, $patient, $later);
assert_same($follow_up->field_date_concluded[LANGUAGE_NONE][0]['value'], 'closed earlier', 'A follow-up already closed stays closed, with its closing date', $passed, $failed);

// Recording an outcome closes all follow-ups, whatever their dates.
$outcomes = [
  'acute-illness' => ['Acute Illness', 'acute_illness_follow_up'],
  'antenatal' => ['Antenatal', 'prenatal_follow_up'],
  'tuberculosis' => ['Tuberculosis', 'tuberculosis_follow_up'],
  'hiv' => ['HIV', 'hiv_follow_up'],
];
foreach ($outcomes as $encounter_type => [$name, $bundle]) {
  $list = $lists[$name];
  $patient = set_up_patient($list);
  $follow_up = upload_follow_up($bundle, $patient, '2027-01-01');

  update_participant($patient['participant'], $encounter_type, 'concluded');

  assert_same(is_closed($follow_up), TRUE, "$name: recording an outcome closes the follow-up, whatever its date", $passed, $failed);
}

// Suspected Tuberculosis: the entry is an Acute Illness follow-up, but it is
// listed in the Tuberculosis pane, and waits there for a Tuberculosis visit.
$ai_follow_up = 'acute_illness_follow_up';
$suspect = 'tuberculosis-suspect';
$other_diagnoses = [
  'covid19',
  'covid19-severe',
  'covid19-pneumonia',
  'covid19-low-risk',
  'malaria-complicated',
  'malaria-uncomplicated',
  'malaria-uncomplicated-pregnant',
  'gi-complicated',
  'gi-uncomplicated',
  'ri-complicated',
  'ri-uncomplicated',
  'cough-and-cold',
  'fever-of-unknown-origin',
  'undetermined',
  'none',
  NULL,
];

// The dates of a visit relative to the follow-up's. Devices upload a date with
// no time, and the server may hold one with a time.
$visit_dates = [
  'dated earlier' => stored_date($older),
  'dated the same day' => stored_date($newer),
  'dated the same day, with no time' => $newer,
  'dated later' => stored_date($later),
];

foreach ($visit_dates as $dated => $date) {
  $patient = set_up_illness();
  $follow_up = upload_follow_up($ai_follow_up, $patient, $newer, $suspect);
  upload_visit('acute_illness_encounter', $patient['participant'], $date);
  assert_same(is_closed($follow_up), FALSE, "A second visit for the same illness, $dated, leaves the suspected Tuberculosis entry open", $passed, $failed);

  $patient = set_up_illness();
  $follow_up = upload_follow_up($ai_follow_up, $patient, $newer, $suspect);
  upload_visit('tuberculosis_encounter', $patient['tb_participant'], $date);
  assert_same(is_closed($follow_up), $dated !== 'dated earlier', "A Tuberculosis visit on or after the follow-up date closes the suspected Tuberculosis entry: $dated", $passed, $failed);
}

// The whole course: visits for the illness do not close the entry, however many
// there are, and the Tuberculosis visit still does.
$patient = set_up_illness();
$follow_up = upload_follow_up($ai_follow_up, $patient, $older, $suspect);
upload_visit('acute_illness_encounter', $patient['participant'], stored_date('2026-02-10'));
upload_visit('acute_illness_encounter', $patient['participant'], stored_date($newer));
assert_same(is_closed($follow_up), FALSE, 'A third visit for the same illness leaves the suspected Tuberculosis entry open', $passed, $failed);
upload_visit('tuberculosis_encounter', $patient['tb_participant'], stored_date($later));
assert_same(is_closed($follow_up), TRUE, 'A Tuberculosis visit closes the suspected Tuberculosis entry after further visits for the illness', $passed, $failed);

// Tuberculosis suspected only at the second visit.
$patient = set_up_illness();
$follow_up = upload_follow_up_of_second_visit($patient, $older, $suspect);
upload_visit('acute_illness_encounter', $patient['participant'], stored_date($newer));
assert_same(is_closed($follow_up), FALSE, 'A third visit for the same illness leaves the entry open when Tuberculosis was suspected at the second', $passed, $failed);

foreach ($other_diagnoses as $diagnosis) {
  $diagnosed = $diagnosis === NULL ? 'with no diagnosis stored' : "with diagnosis $diagnosis";

  $patient = set_up_illness();
  $follow_up = upload_follow_up($ai_follow_up, $patient, $newer, $suspect);
  upload_follow_up_of_second_visit($patient, $later, $diagnosis);
  assert_same(is_closed($follow_up), FALSE, "An ordinary Acute Illness follow-up recorded for the same illness, $diagnosed, leaves the suspected Tuberculosis entry open", $passed, $failed);

  $patient = set_up_illness();
  $follow_up = upload_follow_up($ai_follow_up, $patient, $newer, $diagnosis);
  upload_visit('acute_illness_encounter', $patient['participant'], stored_date($older));
  assert_same(is_closed($follow_up), FALSE, "An Acute Illness follow-up $diagnosed stays open at a second visit dated earlier", $passed, $failed);
  upload_visit('acute_illness_encounter', $patient['participant'], stored_date($newer));
  assert_same(is_closed($follow_up), TRUE, "An Acute Illness follow-up $diagnosed is closed by a visit for the same illness", $passed, $failed);

  $patient = set_up_illness();
  $follow_up = upload_follow_up($ai_follow_up, $patient, $newer, $diagnosis);
  upload_follow_up_of_second_visit($patient, $later, 'ri-uncomplicated');
  assert_same(is_closed($follow_up), TRUE, "An Acute Illness follow-up $diagnosed is closed by a newer ordinary follow-up for the same illness", $passed, $failed);

  $patient = set_up_illness();
  $follow_up = upload_follow_up($ai_follow_up, $patient, $newer, $diagnosis);
  update_participant($patient['participant'], 'acute-illness', 'illness-resolved');
  assert_same(is_closed($follow_up), TRUE, "An Acute Illness follow-up $diagnosed is closed by an outcome for the illness", $passed, $failed);

  // These are not on the Tuberculosis list.
  $patient = set_up_illness();
  $follow_up = upload_follow_up($ai_follow_up, $patient, $newer, $diagnosis);
  upload_visit('tuberculosis_encounter', $patient['tb_participant'], stored_date($later));
  upload_follow_up_of_second_visit($patient, $later, $suspect);
  assert_same(is_closed($follow_up), FALSE, "An Acute Illness follow-up $diagnosed stays open at a Tuberculosis visit and a suspected Tuberculosis follow-up", $passed, $failed);
}

// One illness with entries of every kind: the visit tells them apart.
$patient = set_up_illness();
$suspected = upload_follow_up($ai_follow_up, $patient, $older, $suspect);
$ordinary = upload_follow_up_of_second_visit($patient, $older, 'ri-uncomplicated');
$undiagnosed = upload_follow_up_of_second_visit($patient, $older, NULL);
// Uploading one follow-up may close another; have all three open at the visit.
foreach ([$suspected, $ordinary, $undiagnosed] as $follow_up) {
  unset($follow_up->field_date_concluded);
}
upload_visit('acute_illness_encounter', $patient['participant'], stored_date($newer));
assert_same([
  is_closed($suspected),
  is_closed($ordinary),
  is_closed($undiagnosed),
], [FALSE, TRUE, TRUE], 'A visit closes the ordinary and the undiagnosed follow-ups of an illness, and leaves its suspected Tuberculosis entry open', $passed, $failed);

// A newer suspected Tuberculosis follow-up, at the same illness or another.
$suspect_again = [
  'for the same illness' => function (array $patient, $day) use ($suspect) {
    return upload_follow_up_of_second_visit($patient, $day, $suspect);
  },
  'for another illness' => function (array $patient, $day) use ($suspect, $ai_follow_up) {
    return upload_follow_up($ai_follow_up, add_illness($patient), $day, $suspect);
  },
];
foreach ($suspect_again as $illness => $upload_suspect) {
  foreach ([$newer, $later] as $day) {
    $patient = set_up_illness();
    $follow_up = upload_follow_up($ai_follow_up, $patient, $newer, $suspect);
    $newest = $upload_suspect($patient, $day);
    assert_same(is_closed($follow_up), TRUE, "A newer suspected Tuberculosis follow-up $illness, dated $day, closes the older one of $newer", $passed, $failed);
    assert_same(is_closed($newest), FALSE, "The newer suspected Tuberculosis follow-up $illness, dated $day, is itself open", $passed, $failed);
  }

  $patient = set_up_illness();
  $follow_up = upload_follow_up($ai_follow_up, $patient, $newer, $suspect);
  $upload_suspect($patient, $older);
  assert_same(is_closed($follow_up), FALSE, "A late suspected Tuberculosis follow-up $illness, dated earlier, leaves the newer one open", $passed, $failed);
}

$patient = set_up_illness();
$follow_up = upload_follow_up($ai_follow_up, $patient, $newer, $suspect);
upload_follow_up('tuberculosis_follow_up', $patient, $later);
assert_same(is_closed($follow_up), TRUE, 'A later follow-up of a Tuberculosis visit closes the suspected Tuberculosis entry', $passed, $failed);

// Nothing that happens to another patient closes the entry.
$patient = set_up_illness();
$follow_up = upload_follow_up($ai_follow_up, $patient, $newer, $suspect);
$other = set_up_illness();
upload_visit('tuberculosis_encounter', $other['tb_participant'], stored_date($later));
upload_follow_up($ai_follow_up, $other, $later, $suspect);
update_participant($other['participant'], 'acute-illness', 'illness-resolved');
assert_same(is_closed($follow_up), FALSE, "Another patient's Tuberculosis visit, suspected Tuberculosis follow-up and outcome leave the entry open", $passed, $failed);

// Outcomes, with one visit for the illness and with two.
foreach ([FALSE, TRUE] as $second_visit) {
  $visits = $second_visit ? 'after a second visit' : 'after a single visit';
  $cases = [
    'Recording an outcome for the illness closes the suspected Tuberculosis entry' => [
      'participant',
      'acute-illness',
      'illness-resolved',
      TRUE,
    ],
    'Updating the illness with no outcome leaves the suspected Tuberculosis entry open' => [
      'participant',
      'acute-illness',
      NULL,
      FALSE,
    ],
    'Recording a Tuberculosis outcome closes the suspected Tuberculosis entry' => [
      'tb_participant',
      'tuberculosis',
      'not-dignosed',
      TRUE,
    ],
  ];
  foreach ($cases as $label => [$concluded, $type, $outcome, $closed]) {
    $patient = set_up_illness();
    // Dated ahead: an outcome closes the entry whatever its date.
    $follow_up = upload_follow_up($ai_follow_up, $patient, '2027-01-01', $suspect);
    if ($second_visit) {
      upload_visit('acute_illness_encounter', $patient['participant'], stored_date('2027-01-02'));
    }
    update_participant($patient[$concluded], $type, $outcome);
    assert_same(is_closed($follow_up), $closed, "$label, $visits", $passed, $failed);
  }
}

$patient = set_up_illness();
$follow_up = upload_follow_up($ai_follow_up, $patient, $newer, $suspect);
$other_illness = add_illness($patient);
update_participant($other_illness['participant'], 'acute-illness', 'illness-resolved');
assert_same(is_closed($follow_up), FALSE, 'Recording an outcome for another illness of the patient leaves the suspected Tuberculosis entry open', $passed, $failed);

// Entries already closed stay closed, with their closing date.
foreach ([$suspect, 'ri-uncomplicated', NULL] as $diagnosis) {
  $patient = set_up_illness();
  $follow_up = upload_follow_up($ai_follow_up, $patient, $older, $diagnosis);
  $follow_up->field_date_concluded[LANGUAGE_NONE][0]['value'] = 'closed earlier';
  upload_visit('acute_illness_encounter', $patient['participant'], stored_date($newer));
  upload_follow_up_of_second_visit($patient, $newer, 'ri-uncomplicated');
  upload_follow_up_of_second_visit($patient, $newer, $suspect);
  upload_visit('tuberculosis_encounter', $patient['tb_participant'], stored_date($later));
  update_participant($patient['participant'], 'acute-illness', 'illness-resolved');
  assert_same($follow_up->field_date_concluded[LANGUAGE_NONE][0]['value'], 'closed earlier', 'Entries that are already closed stay closed, with their closing date: ' . ($diagnosis ?? 'no diagnosis stored'), $passed, $failed);
}

report_results('Follow-up resolution', $passed, $failed);
