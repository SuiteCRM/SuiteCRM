<?php
namespace Api\V8\JsonApi\Repository;

#[\AllowDynamicProperties]
class Filter
{
    // operators so far
    public const OP_EQ = '=';
    public const OP_NEQ = '<>';
    public const OP_GT = '>';
    public const OP_GTE = '>=';
    public const OP_LT = '<';
    public const OP_LTE = '<=';
    public const OP_LIKE = 'LIKE';

    public const OP_AND = 'AND';
    public const OP_OR = 'OR';

    /**
     * @var \DBManager
     */
    private $db;

    /**
     * @param \DBManager $db
     */
    public function __construct(\DBManager $db)
    {
        $this->db = $db;
    }

    /**
     * @param \SugarBean $bean
     * @param array $params
     *
     * @return string
     * @throws \InvalidArgumentException When field is not found or is not an array.
     */
    public function parseWhere(\SugarBean $bean, array $params)
    {
        $operator = self::OP_AND;
        if (isset($params['operator'])) {
            $this->checkOperator($params['operator']);
            $operator = strtoupper($params['operator']);
            unset($params['operator']);
        }

        $deleted = false;
        if (isset($params['deleted'])) {
            if (isset($params['deleted']['eq'])) {
                $deleted = ($params['deleted']['eq'] == 1);
            }

            unset($params['deleted']);
        }

        $result = $bean->create_new_list_query(
            '',
            '',
            [],
            [],
            0,
            '',
            false,
            null,
            false,
            false,
            []
        );

        $requiredRelateTableAliases = [];
        
        if (isset($result['requiredRelateTableAliases'])) {
            $requiredRelateTableAliases = $result['requiredRelateTableAliases'];
        }

        $where = [];
        foreach ($params as $field => $expr) {
            if (empty($bean->field_defs[$field])) {
                throw new \InvalidArgumentException(sprintf(
                    'Filter field %s in %s module is not found',
                    $field,
                    $bean->getObjectName()
                ));
            }

            $isSensitive = isTrue($bean->field_defs[$field]['sensitive'] ?? false);

            if ($isSensitive) {
                throw new \InvalidArgumentException(sprintf(
                    'Filter field %s in %s module is not found',
                    $field,
                    $bean->getObjectName()
                ));
            }

            if (!is_array($expr)) {
                throw new \InvalidArgumentException(sprintf('Filter field %s must be an array', $field));
            }

            $isCustom = isset($bean->field_defs[$field]['source']) && ($bean->field_defs[$field]['source'] == 'custom_fields');
            $tableName = $isCustom ? $bean->get_custom_table_name() : $bean->getTableName();

            foreach ($expr as $op => $value) {
                $this->checkOperator($op);

                if ($bean->field_defs[$field]['type'] === 'relate'
                    && ($bean->field_defs[$field]['source'] ?? '') === 'non-db') {
                    if (isset($bean->field_defs[$field]['link'])
                        || isset($bean->field_defs[$field]['ext2'])
                        || isset($bean->field_defs[$field]['custom_module'])) {
                        $where[] = sprintf(
                            '%s %s %s',
                            $field,
                            constant(sprintf('%s::OP_%s', self::class, strtoupper($op))),
                            $this->db->quoted($value)
                        );
                        continue;
                    }

                    $fieldOfRelatedBean = $bean->field_defs[$field]['rname'];
                    $relateTable = $bean->field_defs[$field]['table'];

                    $aliases = array_keys($requiredRelateTableAliases, $relateTable, true);
                    $aliases = !empty($aliases) ? $aliases : [$relateTable];

                    foreach ($aliases as $alias) {
                        $where[] = sprintf(
                            '%s.%s %s %s',
                            $alias,
                            $fieldOfRelatedBean,
                            constant(sprintf('%s::OP_%s', self::class, strtoupper($op))),
                            $this->db->quoted($value)
                        );
                    }
                    continue;
                }

                $where[] = sprintf(
                    '%s.%s %s %s',
                    $tableName,
                    $field,
                    constant(sprintf('%s::OP_%s', self::class, strtoupper($op))),
                    $this->db->quoted($value)
                );
            }
        }

        if (empty($where)) {
            return sprintf(
                "%s.deleted = '%d'",
                $bean->getTableName(),
                $deleted
            );
        }

        return sprintf(
            "(%s) AND %s.deleted = '%d'",
            implode(sprintf(' %s ', $operator), $where),
            $bean->getTableName(),
            $deleted
        );
    }

    /**
     * Only return deleted records if they were explicitly requested
     * @deprecated
     * @param array $params
     * @return array
     */
    protected function addDeletedParameter(array $params)
    {
        if (!array_key_exists('deleted', $params)) {
            $params['deleted'] = [
                'eq' => 0
            ];
        }

        return $params;
    }

    /**
     * @param string $op
     *
     * @throws \InvalidArgumentException When the given operator is invalid.
     */
    private function checkOperator($op)
    {
        $operator = sprintf('%s::OP_%s', self::class, strtoupper($op));
        if (!defined($operator)) {
            throw new \InvalidArgumentException(
                sprintf('Filter operator %s is invalid', $op)
            );
        }
    }
}
