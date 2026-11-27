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
    private const PARENTS = [
        'AOS_Products_Quotes' => [
            'type_field' => 'parent_type',
            'id_field' => 'parent_id',
            'modules' => ['AOS_Quotes', 'AOS_Invoices', 'AOS_Contracts'],
        ],
        'AOS_Line_Item_Groups' => [
            'type_field' => 'parent_type',
            'id_field' => 'parent_id',
            'modules' => ['AOS_Quotes', 'AOS_Invoices', 'AOS_Contracts'],
        ],
        'DocumentRevisions' => [
            'id_field' => 'document_id',
            'modules' => ['Documents'],
        ],
        'CampaignTrackers' => [
            'id_field' => 'campaign_id',
            'modules' => ['Campaigns'],
        ],
    ];

    /**
     * @param SugarBean $bean
     * @return string[]
     */
    public function getParentModules(SugarBean $bean): array
    {
        return $this->getParentDefinition($bean)['modules'] ?? [];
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
        $definition = $this->getParentDefinition($bean);
        $clauses = [];

        foreach ($this->getAccessibleParentModules($bean, $user, $view) as $parentModule) {
            $parent = BeanFactory::newBean($parentModule);
            if (!$parent instanceof SugarBean) {
                continue;
            }

            $parentWhere = $parent->buildAccessWhere($view, $user);
            $subquery = 'SELECT id FROM ' . $parent->table_name . ' WHERE ' . $parent->table_name . '.deleted = 0'
                . ($parentWhere !== '' ? ' AND (' . $parentWhere . ')' : '');

            $clause = $table . '.' . $definition['id_field'] . ' IN (' . $subquery . ')';
            if (isset($definition['type_field'])) {
                $clause = $table . '.' . $definition['type_field'] . ' = ' . $db->quoted($parentModule) . ' AND ' . $clause;
            }

            $clauses[] = '(' . $clause . ')';
        }

        return $clauses ? '(' . implode(' OR ', $clauses) . ')' : '1=0';
    }

    /**
     * @param SugarBean $bean
     * @return array|null
     */
    private function getParentDefinition(SugarBean $bean): ?array
    {
        if ($bean->bean_implements('ACL')) {
            return null;
        }

        return self::PARENTS[$bean->module_name] ?? null;
    }

    /**
     * @param SugarBean $bean
     * @return SugarBean|null
     */
    private function getParentRecord(SugarBean $bean): ?SugarBean
    {
        $definition = $this->getParentDefinition($bean);
        if ($definition === null) {
            return null;
        }

        $module = isset($definition['type_field'])
            ? ($bean->{$definition['type_field']} ?? '')
            : $definition['modules'][0];
        $id = $bean->{$definition['id_field']} ?? '';
        if (empty($module) || empty($id) || !in_array($module, $definition['modules'], true)) {
            return null;
        }

        $parent = BeanFactory::getBean($module, $id);

        return ($parent instanceof SugarBean && empty($parent->deleted)) ? $parent : null;
    }
}
