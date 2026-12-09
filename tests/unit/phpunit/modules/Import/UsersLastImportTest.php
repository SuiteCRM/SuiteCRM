<?php

use SuiteCRM\Test\SuitePHPUnitFrameworkTestCase;

require_once dirname(__DIR__, 5) . '/modules/Import/UsersLastImport.php';

class UsersLastImportTest extends SuitePHPUnitFrameworkTestCase
{
    private $fixtureDb;
    private $createdTables = [];
    private $previousBeanFile;

    protected function setUp(): void
    {
        parent::setUp();
        $this->fixtureDb = $GLOBALS['db'];
        if ($this->fixtureDb->dbType !== 'mysql') {
            self::markTestSkipped('This regression fixture uses MySQL temporary tables.');
        }

        $this->previousBeanFile = $GLOBALS['beanFiles']['ImportUndoFeedFixture'] ?? null;
        $GLOBALS['beanFiles']['ImportUndoFeedFixture'] = __FILE__;

        // All tables are connection-local and removed after each test.
        $definitions = [
            'undo_import_feed_fixture' => 'id varchar(36) primary key',
            'sugarfeed' => 'id varchar(36) primary key, related_id varchar(36), related_module varchar(100), deleted tinyint default 0',
            'email_addr_bean_rel' => 'bean_id varchar(36), bean_module varchar(100), email_address_id varchar(36)',
            'email_addresses' => 'id varchar(36) primary key',
        ];
        foreach ($definitions as $table => $definition) {
            self::assertNotFalse($this->fixtureDb->query("CREATE TEMPORARY TABLE $table ($definition)"));
            $this->createdTables[] = $table;
        }

        $this->fixtureDb->query("INSERT INTO undo_import_feed_fixture (id) VALUES ('imported-record-1')");
        $this->fixtureDb->query("INSERT INTO sugarfeed (id, related_id, related_module, deleted) VALUES
            ('created-import', 'imported-record-1', 'Leads', 0),
            ('updated-import', 'imported-record-1', 'Leads', 0),
            ('other-lead', 'other-record', 'Leads', 0),
            ('same-id-contact', 'imported-record-1', 'Contacts', 0),
            ('already-hidden', 'imported-record-1', 'Leads', 1),
            ('user-post', '', 'SugarFeed', 0)");
    }

    protected function tearDown(): void
    {
        foreach (array_reverse($this->createdTables) as $table) {
            $this->fixtureDb->query("DROP TEMPORARY TABLE IF EXISTS $table");
        }
        $this->createdTables = [];
        if ($this->previousBeanFile === null) {
            unset($GLOBALS['beanFiles']['ImportUndoFeedFixture']);
        } else {
            $GLOBALS['beanFiles']['ImportUndoFeedFixture'] = $this->previousBeanFile;
        }
        parent::tearDown();
    }

    public function testUndoHidesOnlyActivityRelatedToTheImportedRecord(): void
    {
        $this->deleteImportedRecord($this->fixtureDb);

        self::assertSame(0, $this->countRows('undo_import_feed_fixture'));
        self::assertSame(0, $this->countRows('sugarfeed', "related_id = 'imported-record-1' AND related_module = 'Leads' AND deleted = 0"));
        self::assertSame(0, $this->deletedValue('other-lead'));
        self::assertSame(0, $this->deletedValue('same-id-contact'));
        self::assertSame(0, $this->deletedValue('user-post'));
        self::assertSame(1, $this->deletedValue('already-hidden'));
    }

    public function testUndoWithNoRelatedActivityPreservesOtherActivity(): void
    {
        $this->fixtureDb->query("DELETE FROM sugarfeed WHERE related_id = 'imported-record-1' AND related_module = 'Leads'");
        $this->deleteImportedRecord($this->fixtureDb);

        self::assertSame(0, $this->countRows('undo_import_feed_fixture'));
        self::assertSame(3, $this->countRows('sugarfeed', 'deleted = 0'));
    }

    public function testFailedRecordDeletionDoesNotHideActivity(): void
    {
        $failedDb = new class {
            public function query($sql)
            {
                return false;
            }
        };

        self::assertFalse($this->deleteImportedRecord($failedDb));
        self::assertSame(1, $this->countRows('undo_import_feed_fixture'));
        self::assertSame(2, $this->countRows('sugarfeed', "related_id = 'imported-record-1' AND related_module = 'Leads' AND deleted = 0"));
    }

    private function deleteImportedRecord($db)
    {
        $subject = (new ReflectionClass(UsersLastImport::class))->newInstanceWithoutConstructor();
        $subject->db = $db;
        $method = new ReflectionMethod(UsersLastImport::class, '_deleteRecord');
        $method->setAccessible(true);

        return $method->invoke($subject, 'imported-record-1', 'ImportUndoFeedFixture');
    }

    private function countRows($table, $where = '1 = 1'): int
    {
        $row = $this->fixtureDb->fetchByAssoc($this->fixtureDb->query("SELECT COUNT(*) AS n FROM $table WHERE $where"));

        return (int) $row['n'];
    }

    private function deletedValue($id): int
    {
        $row = $this->fixtureDb->fetchByAssoc($this->fixtureDb->query("SELECT deleted FROM sugarfeed WHERE id = '$id'"));

        return (int) $row['deleted'];
    }
}

class ImportUndoFeedFixture extends SugarBean
{
    public $module_dir = 'Leads';
    public $table_name = 'undo_import_feed_fixture';

    public function __construct()
    {
    }

    public function mark_relationships_deleted($id)
    {
    }

    public function hasCustomFields()
    {
        return false;
    }
}
