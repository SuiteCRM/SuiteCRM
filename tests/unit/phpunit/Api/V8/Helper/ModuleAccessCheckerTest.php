<?php
/**
 * SuiteCRM is a customer relationship management program developed by SuiteCRM Ltd.
 * Copyright (C) 2026 SuiteCRM Ltd.
 *
 * This program is free software; you can redistribute it and/or modify it under
 * the terms of the GNU Affero General Public License version 3 as published by the
 * Free Software Foundation with the addition of the following permission added
 * to Section 15 as permitted in Section 7(a): FOR ANY PART OF THE COVERED WORK
 * IN WHICH THE COPYRIGHT IS OWNED BY SUITECRM, SUITECRM DISCLAIMS THE
 * WARRANTY OF NON INFRINGEMENT OF THIRD PARTY RIGHTS.
 *
 * This program is distributed in the hope that it will be useful, but WITHOUT
 * ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
 * FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more
 * details.
 *
 * You should have received a copy of the GNU Affero General Public License
 * along with this program.  If not, see <http://www.gnu.org/licenses/>.
 *
 * In accordance with Section 7(b) of the GNU Affero General Public License
 * version 3, these Appropriate Legal Notices must retain the display of the
 * "Supercharged by SuiteCRM" logo. If the display of the logos is not reasonably
 * feasible for technical reasons, the Appropriate Legal Notices must display
 * the words "Supercharged by SuiteCRM".
 */

use Api\V8\BeanDecorator\BeanManager;
use Api\V8\Helper\ModuleAccessChecker;
use PHPUnit\Framework\Attributes\DataProvider;
use SuiteCRM\Exception\NotAllowedException;
use SuiteCRM\Test\SuitePHPUnitFrameworkTestCase;

class ModuleAccessCheckerTest extends SuitePHPUnitFrameworkTestCase
{
    private const PARENT_MODULES = ['AOS_Quotes', 'AOS_Invoices', 'AOS_Contracts'];

    private const FIXED_PARENT_MODULES = ['Documents', 'Campaigns'];

    /** @var ModuleAccessChecker */
    private $checker;

    /** @var User */
    private $user;

    /** @var SugarBean[] */
    private $created = [];

    protected function setUp(): void
    {
        parent::setUp();

        global $current_user;

        require_once 'modules/ACLActions/actiondefs.php';
        $this->checker = new ModuleAccessChecker(new BeanManager($this->db, []));

        $current_user = BeanFactory::newBean('Users');
        $current_user->id = create_guid();
        $current_user->is_admin = 0;
        $this->user = $current_user;

        ACLAction::getUserActions($this->user->id, true);
        $this->grant(
            array_merge(self::PARENT_MODULES, self::FIXED_PARENT_MODULES),
            ['access' => ACL_ALLOW_ENABLED, 'list' => ACL_ALLOW_ALL, 'view' => ACL_ALLOW_ALL]
        );
    }

    public static function childrenOfAFixedParent(): array
    {
        return [
            'document revisions' => ['DocumentRevisions', 'Documents', 'document_id'],
            'campaign trackers' => ['CampaignTrackers', 'Campaigns', 'campaign_id'],
        ];
    }

    protected function tearDown(): void
    {
        foreach ($this->created as $bean) {
            $id = $this->db->quoted($bean->id);
            $this->db->query('DELETE FROM ' . $bean->table_name . ' WHERE id = ' . $id);
            $this->db->query('DELETE FROM aod_indexevent WHERE record_id = ' . $id);
        }
        unset($_SESSION['ACL'][$this->user->id]);

        parent::tearDown();
    }

    public function testLineItemModuleIsOpenToUsersWhoCanAccessAParentModule(): void
    {
        $this->checker->checkAccess('AOS_Products_Quotes');

        $this->addToAssertionCount(1);
    }

    public function testLineItemModuleIsClosedWhenNoParentModuleIsAccessible(): void
    {
        $this->grantParentModules(['access' => ACL_ALLOW_DISABLED]);

        $this->expectException(NotAllowedException::class);
        $this->checker->checkAccess('AOS_Products_Quotes');
    }

    public function testLineItemIsReadableOnlyThroughAParentRecordTheUserCanView(): void
    {
        $this->grantParentModules(['list' => ACL_ALLOW_OWNER, 'view' => ACL_ALLOW_OWNER]);
        $own = $this->lineItemOf($this->quoteAssignedTo($this->user->id));
        $other = $this->lineItemOf($this->quoteAssignedTo('1'));

        self::assertTrue($this->checker->canReadThroughParent($own));
        self::assertFalse($this->checker->canReadThroughParent($other));
    }

    public function testLineItemWithoutAParentRecordIsNotReadable(): void
    {
        $orphan = $this->save('AOS_Products_Quotes', ['parent_type' => 'AOS_Quotes', 'parent_id' => create_guid()]);

        self::assertFalse($this->checker->canReadThroughParent($orphan));
    }

    public function testLineItemListIsLimitedToParentRecordsTheUserCanList(): void
    {
        $this->grantParentModules(['list' => ACL_ALLOW_OWNER, 'view' => ACL_ALLOW_OWNER]);
        $own = $this->lineItemOf($this->quoteAssignedTo($this->user->id));
        $other = $this->lineItemOf($this->quoteAssignedTo('1'));

        self::assertSame([$own->id], $this->listedAmong('AOS_Products_Quotes', [$own->id, $other->id]));
    }

    public function testParentModuleListSetToNoneHidesItsLineItemsAlthoughTheModuleStaysOpen(): void
    {
        $this->grantParentModules(['list' => ACL_ALLOW_NONE, 'view' => ACL_ALLOW_NONE]);
        $item = $this->lineItemOf($this->quoteAssignedTo($this->user->id));

        $this->checker->checkAccess('AOS_Products_Quotes');

        self::assertSame([], $this->listedAmong('AOS_Products_Quotes', [$item->id]));
        self::assertFalse($this->checker->canReadThroughParent($item));
    }

    public function testLineItemsStayReadOnlyForNonAdmins(): void
    {
        $item = $this->lineItemOf($this->quoteAssignedTo($this->user->id));

        self::assertTrue($this->checker->isReadOnly($item));
    }

    public function testAdminsAreNotRestrictedThroughAParent(): void
    {
        $orphan = $this->save('AOS_Products_Quotes', ['parent_type' => 'AOS_Quotes', 'parent_id' => create_guid()]);
        $this->user->is_admin = 1;

        self::assertTrue($this->checker->canReadThroughParent($orphan));
        self::assertFalse($this->checker->isReadOnly($orphan));
        self::assertSame('', $this->checker->listWhereThroughParent($orphan));
    }

    public function testModulesWithTheirOwnAclAreNotRestrictedThroughAParent(): void
    {
        $account = BeanFactory::newBean('Accounts');

        self::assertTrue($this->checker->canReadThroughParent($account));
        self::assertFalse($this->checker->isReadOnly($account));
        self::assertSame('', $this->checker->listWhereThroughParent($account));
    }

    #[DataProvider('childrenOfAFixedParent')]
    public function testChildModuleIsOpenToUsersWhoCanAccessItsParentModule(string $child, string $parent, string $field): void
    {
        $this->checker->checkAccess($child);

        $this->addToAssertionCount(1);
    }

    #[DataProvider('childrenOfAFixedParent')]
    public function testChildModuleIsClosedWhenItsParentModuleIsNotAccessible(string $child, string $parent, string $field): void
    {
        $this->grant([$parent], ['access' => ACL_ALLOW_DISABLED]);

        $this->expectException(NotAllowedException::class);
        $this->checker->checkAccess($child);
    }

    #[DataProvider('childrenOfAFixedParent')]
    public function testChildIsReadableOnlyThroughAParentRecordTheUserCanView(string $child, string $parent, string $field): void
    {
        $this->grant([$parent], ['list' => ACL_ALLOW_OWNER, 'view' => ACL_ALLOW_OWNER]);
        $own = $this->save($child, [$field => $this->recordAssignedTo($parent, $this->user->id)->id]);
        $other = $this->save($child, [$field => $this->recordAssignedTo($parent, '1')->id]);

        self::assertTrue($this->checker->canReadThroughParent($own));
        self::assertFalse($this->checker->canReadThroughParent($other));
    }

    #[DataProvider('childrenOfAFixedParent')]
    public function testChildListIsLimitedToParentRecordsTheUserCanList(string $child, string $parent, string $field): void
    {
        $this->grant([$parent], ['list' => ACL_ALLOW_OWNER, 'view' => ACL_ALLOW_OWNER]);
        $own = $this->save($child, [$field => $this->recordAssignedTo($parent, $this->user->id)->id]);
        $other = $this->save($child, [$field => $this->recordAssignedTo($parent, '1')->id]);

        self::assertSame([$own->id], $this->listedAmong($child, [$own->id, $other->id]));
    }

    #[DataProvider('childrenOfAFixedParent')]
    public function testChildWithoutAParentRecordIsNotReadable(string $child, string $parent, string $field): void
    {
        $orphan = $this->save($child, [$field => create_guid()]);

        self::assertFalse($this->checker->canReadThroughParent($orphan));
    }

    #[DataProvider('childrenOfAFixedParent')]
    public function testChildStaysReadOnlyForNonAdmins(string $child, string $parent, string $field): void
    {
        self::assertTrue($this->checker->isReadOnly(BeanFactory::newBean($child)));
    }

    public function testModuleWithoutAclThatIsNotListedStaysClosed(): void
    {
        $this->expectException(NotAllowedException::class);
        $this->checker->checkAccess('AOR_Fields');
    }

    public function testCampaignLogStaysClosedAsItsRowsNameEachRecipient(): void
    {
        $this->expectException(NotAllowedException::class);
        $this->checker->checkAccess('CampaignLog');
    }

    public function testCurrenciesAreOpenToEveryApiUser(): void
    {
        $this->checker->checkAccess('Currencies');

        $this->addToAssertionCount(1);
    }

    public function testCurrenciesStayReadOnlyForNonAdmins(): void
    {
        self::assertTrue($this->checker->isReadOnly(BeanFactory::newBean('Currencies')));
    }

    public function testAdminsCanWriteCurrencies(): void
    {
        $this->user->is_admin = 1;

        self::assertFalse($this->checker->isReadOnly(BeanFactory::newBean('Currencies')));
    }

    public function testOtherAdminOnlyModulesStayClosedToNonAdmins(): void
    {
        $this->expectException(NotAllowedException::class);
        $this->checker->checkAccess('Schedulers');
    }

    public function testEveryListedChildModuleWithoutATypeFieldHasExactlyOneParentModule(): void
    {
        foreach ($this->parentDefinitions() as $child => $definition) {
            if (!isset($definition['type_field'])) {
                self::assertCount(1, $definition['modules'], $child);
            }
        }
    }

    public function testEveryListedParentModuleHasItsOwnAcl(): void
    {
        foreach ($this->parentDefinitions() as $child => $definition) {
            foreach ($definition['modules'] as $parentModule) {
                self::assertTrue(BeanFactory::newBean($parentModule)->bean_implements('ACL'), "$child -> $parentModule");
            }
        }
    }

    public function testEveryListedChildModuleHasNoAclOfItsOwn(): void
    {
        foreach (array_keys($this->parentDefinitions()) as $child) {
            self::assertFalse(BeanFactory::newBean($child)->bean_implements('ACL'), $child);
        }
    }

    public function testEveryListedParentFieldExistsOnItsChildModule(): void
    {
        foreach ($this->parentDefinitions() as $child => $definition) {
            $fields = BeanFactory::newBean($child)->field_defs;
            foreach (['type_field', 'id_field'] as $key) {
                if (isset($definition[$key])) {
                    self::assertArrayHasKey($definition[$key], $fields, "$child.$key");
                }
            }
        }
    }

    private function parentDefinitions(): array
    {
        $definitions = (new ReflectionClassConstant(ParentAccessResolver::class, 'PARENTS'))->getValue();
        self::assertNotEmpty($definitions);

        return $definitions;
    }

    private function grantParentModules(array $levels): void
    {
        $this->grant(self::PARENT_MODULES, $levels);
    }

    private function grant(array $modules, array $levels): void
    {
        foreach ($modules as $module) {
            foreach ($levels as $action => $level) {
                $_SESSION['ACL'][$this->user->id][$module]['module'][$action]['aclaccess'] = $level;
            }
        }
    }

    private function quoteAssignedTo(string $userId): SugarBean
    {
        return $this->recordAssignedTo('AOS_Quotes', $userId);
    }

    private function recordAssignedTo(string $module, string $userId): SugarBean
    {
        return $this->save($module, ['assigned_user_id' => $userId]);
    }

    private function lineItemOf(SugarBean $parent): SugarBean
    {
        return $this->save('AOS_Products_Quotes', ['parent_type' => $parent->module_dir, 'parent_id' => $parent->id]);
    }

    private function save(string $module, array $fields): SugarBean
    {
        $bean = BeanFactory::newBean($module);
        $bean->name = 'ModuleAccessCheckerTest';
        foreach ($fields as $field => $value) {
            $bean->$field = $value;
        }
        $bean->save();
        $this->created[] = $bean;

        return $bean;
    }

    private function listedAmong(string $module, array $ids): array
    {
        $bean = BeanFactory::newBean($module);
        $where = $this->checker->listWhereThroughParent($bean);
        $in = implode(',', array_map([$this->db, 'quoted'], $ids));
        $result = $this->db->query("SELECT id FROM {$bean->table_name} WHERE id IN ($in) AND $where");

        $listed = [];
        while ($row = $this->db->fetchByAssoc($result)) {
            $listed[] = $row['id'];
        }

        return $listed;
    }
}
