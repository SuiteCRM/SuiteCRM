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

use SuiteCRM\Test\SuitePHPUnitFrameworkTestCase;

if (!defined('sugarEntry') || !sugarEntry) {
    die('Not A Valid Entry Point');
}

require_once 'modules/ACL/ACLController.php';
require_once 'service/core/SoapHelperWebService.php';

class ACLControllerTest extends SuitePHPUnitFrameworkTestCase
{
    public function privilegeGrantingLinks(): array
    {
        return [
            'Users roles' => ['Users', 'aclroles'],
            'Users groups' => ['Users', 'SecurityGroups'],
            'Employees alias roles' => ['Employees', 'aclroles'],
            'Employees alias groups' => ['Employees', 'SecurityGroups'],
            'Groups alias roles' => ['Groups', 'aclroles'],
            'Groups alias groups' => ['Groups', 'SecurityGroups'],
            'SecurityGroups users' => ['SecurityGroups', 'users'],
            'SecurityGroups roles' => ['SecurityGroups', 'aclroles'],
            'ACLRoles any link' => ['ACLRoles', 'users'],
            'ACLActions any link' => ['ACLActions', 'roles'],
        ];
    }

    /**
     * @dataProvider privilegeGrantingLinks
     */
    public function testALinkIsPrivilegeGrantingByItsRelationshipNotByTheModuleName(string $module, string $link): void
    {
        self::assertTrue(ACLController::isPrivilegeGrantingRelationship($module, $link));
    }

    public function testOrdinaryLinksAndUnknownNamesAreNotPrivilegeGranting(): void
    {
        self::assertFalse(ACLController::isPrivilegeGrantingRelationship('Accounts', 'contacts'));
        self::assertFalse(ACLController::isPrivilegeGrantingRelationship('Employees', 'email_addresses'));
        self::assertFalse(ACLController::isPrivilegeGrantingRelationship('Employees', 'no_such_link'));
        self::assertFalse(ACLController::isPrivilegeGrantingRelationship('NoSuchModule', 'aclroles'));
    }

    public function testUserAliasesPairedWithSecurityGroupsArePrivilegeGrantingForTheV1Route(): void
    {
        self::assertTrue(ACLController::isPrivilegeGrantingModulePair('Employees', 'SecurityGroups'));
        self::assertTrue(ACLController::isPrivilegeGrantingModulePair('SecurityGroups', 'Groups'));
        self::assertFalse(ACLController::isPrivilegeGrantingModulePair('Accounts', 'Contacts'));
    }

    public function testNonAdminCannotGrantARoleOrJoinAGroupThroughTheEmployeesAlias(): void
    {
        global $current_user;
        $current_user = BeanFactory::newBean('Users');
        $current_user->id = create_guid();
        $current_user->is_admin = 0;

        $userId = create_guid();
        $roleId = create_guid();
        $groupId = create_guid();
        $helper = new SoapHelperWebServices();

        try {
            self::assertFalse($helper->new_handle_set_relationship('Employees', $userId, 'aclroles', [$roleId], [], false));
            self::assertFalse($helper->new_handle_set_relationship('Employees', $userId, 'SecurityGroups', [$groupId], [], false));

            $quotedUser = $this->db->quoted($userId);
            self::assertSame(0, (int)$this->db->getOne("SELECT COUNT(*) FROM acl_roles_users WHERE user_id = $quotedUser"));
            self::assertSame(0, (int)$this->db->getOne("SELECT COUNT(*) FROM securitygroups_users WHERE user_id = $quotedUser"));
        } finally {
            $quotedUser = $this->db->quoted($userId);
            $this->db->query("DELETE FROM acl_roles_users WHERE user_id = $quotedUser");
            $this->db->query("DELETE FROM securitygroups_users WHERE user_id = $quotedUser");
        }
    }
}
