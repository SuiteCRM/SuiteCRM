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

namespace Api\V8\Helper;

use ACLAction;
use Api\V8\BeanDecorator\BeanManager;
use BeanFactory;
use SugarBean;
use SuiteCRM\Exception\NotAllowedException;

/**
 * Class ModuleAccessChecker
 * @package Api\V8\Helper
 */
#[\AllowDynamicProperties]
class ModuleAccessChecker
{
    private const READABLE_BY_ALL = ['Currencies'];

    /**
     * @var BeanManager
     */
    private $beanManager;

    /**
     * @var \ParentAccessResolver
     */
    private $parentAccess;

    /**
     * @param BeanManager $beanManager
     */
    public function __construct(BeanManager $beanManager)
    {
        $this->beanManager = $beanManager;
        require_once 'data/ParentAccessResolver.php';
        $this->parentAccess = new \ParentAccessResolver();
    }

    /**
     * @param string $module
     * @throws NotAllowedException
     */
    public function checkAccess(string $module): void
    {
        global $current_user, $adminOnlyList;

        $module = $this->beanManager->resolveModuleName($module);

        // ahead of the ACL check, which rejects Employees as it has no ACL actions; ModuleService
        // enforces the self/admin rules for both
        if ($module === 'Users' || $module === 'Employees') {
            return;
        }

        // ahead of $adminOnlyList, which also lists Currencies to keep its admin screens admin-only
        if (in_array($module, self::READABLE_BY_ALL, true)) {
            return;
        }

        if (!empty($adminOnlyList[$module])) {
            if (!$current_user->isAdmin()) {
                throw new NotAllowedException('The API user does not have access to this module.');
            }

            return;
        }

        if ($current_user->isAdmin()) {
            return;
        }

        $bean = BeanFactory::newBean($module);
        if ($bean instanceof SugarBean && $this->parentAccess->getParentModules($bean)) {
            if (!$this->parentAccess->getAccessibleParentModules($bean, $current_user)) {
                throw new NotAllowedException('The API user does not have access to this module.');
            }

            return;
        }

        if (ACLAction::getUserAccessLevel($current_user->id, $module, 'access') < ACL_ALLOW_ENABLED) {
            throw new NotAllowedException('The API user does not have access to this module.');
        }
    }

    /**
     * @param SugarBean $bean
     * @return bool
     */
    public function canReadThroughParent(SugarBean $bean): bool
    {
        return !$this->parentAccess->getParentModules($bean) || $this->parentAccess->aclAccess($bean, 'view');
    }

    /**
     * @param SugarBean $bean
     * @return bool
     */
    public function isReadOnly(SugarBean $bean): bool
    {
        global $current_user;

        if ($current_user->isAdmin()) {
            return false;
        }

        return in_array($bean->module_name, self::READABLE_BY_ALL, true)
            || $this->parentAccess->getParentModules($bean);
    }

    /**
     * @param SugarBean $bean
     * @return string
     */
    public function listWhereThroughParent(SugarBean $bean): string
    {
        global $current_user;

        if (!$this->parentAccess->getParentModules($bean)) {
            return '';
        }

        return $this->parentAccess->accessWhere($bean, 'list', $current_user);
    }
}
