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

class ParentAccessResolver
{
    /** @var array<string, string[]> */
    private static $parentCache = [];

    /**
     * @param SugarBean $bean
     * @return string[]
     */
    public function getParentModules(SugarBean $bean): array
    {
        if ($bean->bean_implements('ACL')) {
            return [];
        }

        $module = $bean->module_name;
        if (!array_key_exists($module, self::$parentCache)) {
            self::$parentCache[$module] = $this->findParentModules($bean);
        }

        return self::$parentCache[$module];
    }

    /**
     * @param SugarBean $bean
     * @param User $user
     * @param string|null $view
     * @return string[]
     */
    public function getAccessibleParentModules(SugarBean $bean, User $user, ?string $view = null): array
    {
        return array_values(array_filter(
            $this->getParentModules($bean),
            static function (string $module) use ($user, $view): bool {
                if ($user->isAdmin()) {
                    return true;
                }

                if (ACLAction::getUserAccessLevel($user->id, $module, 'access') < ACL_ALLOW_ENABLED) {
                    return false;
                }

                if ($view === null) {
                    return true;
                }

                $parent = BeanFactory::newBean($module);

                return $parent instanceof SugarBean && $parent->ACLAccess($view);
            }
        ));
    }

    /**
     * @param SugarBean $bean
     * @param string $view
     * @return bool
     */
    public function aclAccess(SugarBean $bean, string $view): bool
    {
        global $current_user;

        if ($current_user->isAdmin()) {
            return true;
        }

        $parent = $this->getParentRecord($bean);

        return $parent !== null && $parent->ACLAccess($view);
    }

    /**
     * @param SugarBean $bean
     * @param string $view
     * @param User $user
     * @return string
     */
    public function accessWhere(SugarBean $bean, string $view, User $user): string
    {
        if ($user->isAdmin()) {
            return '';
        }

        $db = DBManagerFactory::getInstance();
        $table = $bean->table_name;
        $clauses = [];

        foreach ($this->getAccessibleParentModules($bean, $user, $view) as $parentModule) {
            $parent = BeanFactory::newBean($parentModule);
            if (!$parent instanceof SugarBean) {
                continue;
            }

            $parentWhere = $parent->buildAccessWhere($view, $user);
            $subquery = 'SELECT id FROM ' . $parent->table_name . ' WHERE ' . $parent->table_name . '.deleted = 0'
                . ($parentWhere !== '' ? ' AND (' . $parentWhere . ')' : '');

            $clauses[] = '(' . $table . '.parent_type = ' . $db->quoted($parentModule)
                . ' AND ' . $table . '.parent_id IN (' . $subquery . '))';
        }

        return $clauses ? '(' . implode(' OR ', $clauses) . ')' : '1=0';
    }

    /**
     * @param SugarBean $bean
     * @return SugarBean|null
     */
    private function getParentRecord(SugarBean $bean): ?SugarBean
    {
        if (empty($bean->parent_type) || empty($bean->parent_id)) {
            return null;
        }

        if (!in_array($bean->parent_type, $this->getParentModules($bean), true)) {
            return null;
        }

        $parent = BeanFactory::getBean($bean->parent_type, $bean->parent_id);

        return ($parent instanceof SugarBean && empty($parent->deleted)) ? $parent : null;
    }

    /**
     * @param SugarBean $bean
     * @return string[]
     */
    private function findParentModules(SugarBean $bean): array
    {
        $parentIdField = $this->getParentIdField($bean);
        if ($parentIdField === null) {
            return [];
        }

        $parents = [];
        $definitions = SugarRelationshipFactory::getInstance()
            ->getRelationshipDefsByRhsModule($bean->module_name);

        foreach ($definitions as $definition) {
            if (($definition['rhs_key'] ?? null) !== $parentIdField || empty($definition['lhs_module'])) {
                continue;
            }

            $parent = BeanFactory::newBean($definition['lhs_module']);
            if ($parent instanceof SugarBean && $parent->bean_implements('ACL')) {
                $parents[] = $definition['lhs_module'];
            }
        }

        return array_values(array_unique($parents));
    }

    /**
     * @param SugarBean $bean
     * @return string|null
     */
    private function getParentIdField(SugarBean $bean): ?string
    {
        foreach ((array) $bean->getFieldDefinitions() as $fieldDef) {
            if (($fieldDef['type'] ?? null) === 'parent' && !empty($fieldDef['id_name'])) {
                return $fieldDef['id_name'];
            }
        }

        return null;
    }
}
