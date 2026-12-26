<?php

use SuiteCRM\Test\SuitePHPUnitFrameworkTestCase;

require_once __DIR__ . '/../../../../../modules/Calendar/controller.php';

class CalendarControllerTest extends SuitePHPUnitFrameworkTestCase
{
    /** @var array */
    private $request;

    /** @var array */
    private $post;

    /** @var SugarBean[] */
    private $created = [];

    protected function setUp(): void
    {
        parent::setUp();

        global $current_user;
        $current_user = BeanFactory::getBean('Users', '1');

        $this->request = $_REQUEST;
        $this->post = $_POST;
    }

    protected function tearDown(): void
    {
        $_REQUEST = $this->request;
        $_POST = $this->post;

        foreach ($this->created as $bean) {
            $this->db->query("DELETE FROM meetings WHERE id = '{$bean->id}' OR repeat_parent_id = '{$bean->id}'");
        }

        parent::tearDown();
    }

    public function testRemoveAllRecurrencesReturnsTheDeletedOccurrences(): void
    {
        $parent = $this->createMeeting('2027-02-02 10:00:00');
        $children = [
            $this->createMeeting('2027-02-09 10:00:00', $parent->id)->id,
            $this->createMeeting('2027-02-16 10:00:00', $parent->id)->id,
        ];

        $jsonData = $this->runAction('action_remove', [
            'current_module' => 'Meetings',
            'record' => $parent->id,
            'remove_all_recurrences' => 'true',
        ]);

        self::assertSame('yes', $jsonData['access']);
        self::assertEqualsCanonicalizing($children, $jsonData['repeat_deleted']);
    }

    public function testRemoveOfASingleMeetingReturnsNoDeletedOccurrences(): void
    {
        $meeting = $this->createMeeting('2027-02-02 10:00:00');

        $jsonData = $this->runAction('action_remove', [
            'current_module' => 'Meetings',
            'record' => $meeting->id,
        ]);

        self::assertSame(['access' => 'yes'], $jsonData);
    }

    public function testEditAllRecurrencesReturnsTheReplacedOccurrences(): void
    {
        global $timedate;

        $parent = $this->createMeeting('2027-02-02 10:00:00');
        $children = [
            $this->createMeeting('2027-02-09 10:00:00', $parent->id)->id,
            $this->createMeeting('2027-02-16 10:00:00', $parent->id)->id,
        ];

        $jsonData = $this->runAction('action_saveactivity', [
            'module' => 'Calendar',
            'current_module' => 'Meetings',
            'record' => $parent->id,
            'name' => $parent->name,
            'date_start' => $timedate->to_display_date_time('2027-02-02 14:00:00'),
            'date_end' => $timedate->to_display_date_time('2027-02-02 15:00:00'),
            'duration_hours' => '1',
            'duration_minutes' => '0',
            'edit_all_recurrences' => 'true',
            'repeat_type' => 'Weekly',
            'repeat_interval' => '1',
            'repeat_count' => '3',
            'repeat_until' => '',
            'repeat_dow' => '2',
        ]);

        self::assertSame($parent->id, $jsonData['record']);
        self::assertEqualsCanonicalizing($children, $jsonData['repeat_deleted']);
        self::assertCount(2, $jsonData['repeat']);
        self::assertEmpty(array_intersect($children, array_column($jsonData['repeat'], 'id')));
    }

    private function createMeeting(string $dateStart, string $repeatParentId = ''): SugarBean
    {
        $meeting = BeanFactory::newBean('Meetings');
        $meeting->name = 'Weekly sync';
        $meeting->status = 'Planned';
        $meeting->date_start = $dateStart;
        $meeting->duration_hours = 1;
        $meeting->duration_minutes = 0;
        $meeting->repeat_parent_id = $repeatParentId;
        $meeting->save();

        $this->created[] = $meeting;

        return $meeting;
    }

    private function runAction(string $action, array $request): array
    {
        $_REQUEST = $request;
        $_POST = $request;

        $controller = new CalendarController();
        (new ReflectionMethod($controller, $action))->invoke($controller);

        return $controller->view_object_map['jsonData'];
    }
}
